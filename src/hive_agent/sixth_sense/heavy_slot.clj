;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.heavy-slot
  "The heavy-run slot fence, natively: what ~/.local/bin/hive-heavy does
   (fleet an earlier design decision), as a verb (`swarm ss heavy`).

     slots    floor(cores / 4), at least 1; 4 when the core count is
              unknown. CPU binds first: 6 slots at CPUQuota 400% gave load
              95 on 22 cores. Override: :slots, HIVE_HEAVY_SLOTS.
     scope    every run is `systemd-run --user --scope -p MemoryMax=<mem>
              -p MemorySwapMax=0 -p CPUWeight=20 -p CPUQuota=400% <cmd>`,
              mem 4G unless the run names one (HIVE_HEAVY_MEM in the script).
     weight   CPUWeight 20 (:cpu-weight, HIVE_HEAVY_CPU_WEIGHT; 1 to 10000,
              else refused) against the 100 of the server's own scope: when
              the processor is short the server goes first. A user slice
              without the cpu controller runs without it and the answer
              carries :cpu-weight-note.
     gate     no run STARTS while MemAvailable < min-gb (8): the latest
              host-pressure snapshot (hive-agent.sixth-sense.host-pressure
              /current), else one direct /proc reading.
     waiting  a run waiting for the gate or a slot is :queued in
              hive-agent.loop.heavy-wait, so the stall watchdog reports the
              ling queued-on-slot instead of tripping blocked after 300 s.

   The slot locks are THE SAME files the shell script takes,
   /tmp/hive-heavy.<i>.lock, held with flock(2) (through flock(1): a JVM
   FileChannel lock is fcntl and would not exclude the script), so script
   and verb share one fence while the fleet migrates.

   expand   systemd-run 254+ expands $VAR and $$ in the command it is given;
            `run!` with :no-expand? passes --expand-environment=no so the
            command reaches bash byte for byte. Whether the local systemd-run
            knows the option is hive-agent.sixth-sense.scope-probe's
            bus-free version check, cached for the process and asked by the
            `ss heavy` verb; when it does not,
            the run is as before and the answer carries `expand-note`.

   Pure      `slot-count`, `gate`, `scope-argv`, `lock-path`, `status-of`,
             `heavy-note`.
   Ports     ISlotLock (try-acquire! / release!), IProcessLauncher (launch!);
             `flock-slot-lock` and `process-launcher` are the adapters, tests
             pass stubs. `run!` takes clock and sleep as plain fns."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-agent.loop.heavy-wait :as heavy-wait]
            [hive-agent.sixth-sense.host-pressure :as host-pressure]
            [hive-dsl.result :as r]
            [hive-system.process.tree :as tree]
            [hive-agent.swarm.run-facts :as run-facts])
  (:import [java.util.concurrent TimeUnit]))

(def default-slots 4)
(def default-mem "4G")
(def default-min-gb 8.0)
(def default-cpu-quota "400%")
(def default-cpu-weight 20)
(def lock-dir "/tmp")
(def poll-ms 5000)
(def mem-poll-ms 15000)

;; =============================================================================
;; Pure
;; =============================================================================

(defn slot-count
  "floor(cores / 4), at least 1; `default-slots` when `cores` is not a
   positive integer. An explicit positive `override` wins. Pure."
  ([cores] (slot-count cores nil))
  ([cores override]
   (cond (and (integer? override) (pos? override)) (long override)
         (and (integer? cores) (pos? cores))       (max 1 (quot (long cores) 4))
         :else                                     default-slots)))

(defn lock-path
  "The lock file of slot `i`, the one the shell script takes. Pure."
  ([i] (lock-path lock-dir i))
  ([dir i] (str dir "/hive-heavy." i ".lock")))

(defn gate
  "nil when a run may start on a host whose `snapshot` (a host-pressure
   snapshot or reading, nil = unknown) has at least `min-gb` MemAvailable;
   else {:reason :mem-low :mem-available-gb :min-gb}. An unknown host does
   not hold runs back. Pure."
  [snapshot min-gb]
  (let [gb (:mem-available-gb snapshot)]
    (when (and (number? gb) (< gb min-gb))
      {:reason :mem-low :mem-available-gb gb :min-gb min-gb})))

(def cpu-weight-note
  "The note a run carries when its scope got no CPUWeight, because this host
   cannot apply one: an id keyword and one line."
  {:id   :cpu-weight-unsupported
   :line "no cpu controller for user scopes on this host, so the command ran without CPUWeight"})

(defn cpu-controller-listed?
  "Whether the text of a cgroup.controllers file lists the cpu controller;
   false when `text` is nil (no such file: cgroup v1, an old systemd). Pure."
  [text]
  (boolean (some #{"cpu"} (str/split (str/trim (str text)) #"\s+"))))

(defn cpu-weight?
  "True when `v` is a CPUWeight systemd takes: an integer from 1 to 10000. Pure."
  [v]
  (and (integer? v) (<= 1 v 10000)))

(defn cpu-weight-refusal
  "One line saying why `v` is refused as a CPUWeight. Pure."
  [v]
  (str "CPUWeight must be an integer from 1 to 10000, got " (pr-str v)))

(defn- checked-cpu-weight
  "`v` when it is a CPUWeight, else throws. Pure."
  [v]
  (if (cpu-weight? v)
    v
    (throw (ex-info (cpu-weight-refusal v) {:reason :heavy/invalid-cpu-weight :cpu-weight v}))))

(defn scope-argv
  "The argv that runs `cmd` (a vector of strings) in a systemd memory scope.
   `:cpu-quota` present and nil omits the CPU quota (an absent key keeps
   `default-cpu-quota`), and `:cpu-weight` works the same way over
   `default-cpu-weight`, throwing on one outside 1 to 10000; `:unit` names
   the scope unit; `:no-expand?` passes --expand-environment=no, so systemd-run (254+) hands `cmd` over verbatim
   instead of expanding $VAR and $$ in it first. Pure."
  [cmd {:keys [mem unit no-expand?] :or {mem default-mem} :as opts}]
  (let [cpu-quota  (get opts :cpu-quota default-cpu-quota)
        cpu-weight (some-> (get opts :cpu-weight default-cpu-weight) checked-cpu-weight)]
    (-> ["systemd-run" "--user" "--scope" "--quiet"]
        (cond-> no-expand? (conj "--expand-environment=no"))
        (cond-> unit (conj (str "--unit=" unit)))
        (into ["-p" (str "MemoryMax=" mem) "-p" "MemorySwapMax=0"])
        (cond-> cpu-weight (into ["-p" (str "CPUWeight=" cpu-weight)]))
        (cond-> cpu-quota (into ["-p" (str "CPUQuota=" cpu-quota)]))
        (into cmd))))

(def expand-note
  "The note an `ss heavy` answer carries when the local systemd-run does not
   know --expand-environment=no: an id keyword and one line."
  {:id   :expand-environment-unsupported
   :line (str "this systemd-run is not known to support --expand-environment=no (systemd 254+),"
              " so it may expand dollar-variables and the double dollar in cmd before bash runs it")})

(def Note [:map [:id :keyword] [:line :string]])

(defn heavy-note
  "`expand-note` when the run went without --expand-environment=no
   (`no-expand?` false), else nil. Pure."
  [no-expand?]
  (when-not no-expand? expand-note))

(m/=> heavy-note [:=> [:cat :any] [:maybe Note]])

(defn status-of
  "The fence's status from the slot count, the per-slot `held?` answers, the
   gate verdict and the heavy-wait registry. Pure."
  [slots held gate-verdict registry]
  {:slots   slots
   :held    (vec (keep-indexed (fn [i h] (when h i)) held))
   :free    (- slots (count (filter identity held)))
   :gate    (or gate-verdict {:reason :ok})
   :waiting (vec (sort-by :agent (vals registry)))})

;; =============================================================================
;; Pure: the run as values (request -> verdicts -> answer)
;; =============================================================================

(def RunRequest
  "A heavy run, every default filled in: the command, the fence's size, the
   scope's memory, the gate's floor, launch options, the waits and the
   agent the wait is recorded for."
  [:map
   [:cmd [:sequential :string]]
   [:slots :int]
   [:mem :string]
   [:cpu-weight [:maybe :int]]
   [:min-gb number?]
   [:cwd [:maybe :string]]
   [:timeout-ms [:maybe :int]]
   [:queue-timeout-ms [:maybe :int]]
   [:agent [:maybe :string]]
   [:no-expand? :boolean]
   [:poll-ms :int]
   [:mem-poll-ms :int]])

(def Outcome
  "What a launcher answers for a run that ended: its exit (-1 when killed
   at the deadline), its output tail, whether the deadline killed it."
  [:map [:exit :int] [:output {:optional true} :string] [:timed-out? {:optional true} :boolean]])

(def RunKind
  "How a launched run ended."
  [:enum :exited-zero :exited-non-zero :timed-out])

(def Answer
  "`run!`'s answer: a launched run (the outcome with :ok :slot :slots
   :waited-ms) or the queue-timeout refusal."
  [:or
   [:map [:ok :boolean] [:exit :int] [:slot :int] [:slots :int] [:waited-ms :int]]
   [:map [:ok [:= false]] [:reason [:= :queue-timeout]] [:waited-ms :int] [:slots :int]]])

(def Wait
  "One wait of the loop: the heavy-wait state and facts to record, and how
   long to sleep before the next attempt."
  [:map [:state [:= :queued]] [:info :map] [:sleep-ms :int]])

(defn run-request
  "The RunRequest of `cmd` and the `run!` options `opts`: an absent or nil
   :slots :mem :cpu-weight :min-gb :poll-ms :mem-poll-ms takes the namespace
   default, :no-expand? is read as a boolean. Throws on a :cpu-weight outside
   1 to 10000. Pure."
  [cmd {:keys [slots mem cpu-weight min-gb cwd timeout-ms queue-timeout-ms agent no-expand?] :as opts}]
  {:cmd              cmd
   :slots            (or slots default-slots)
   :mem              (or mem default-mem)
   :cpu-weight       (checked-cpu-weight (or cpu-weight default-cpu-weight))
   :min-gb           (or min-gb default-min-gb)
   :cwd              cwd
   :timeout-ms       timeout-ms
   :queue-timeout-ms queue-timeout-ms
   :agent            agent
   :no-expand?       (boolean no-expand?)
   :poll-ms          (or (:poll-ms opts) poll-ms)
   :mem-poll-ms      (or (:mem-poll-ms opts) mem-poll-ms)})

(defn queue-expired?
  "True when the run has waited strictly longer than its :queue-timeout-ms;
   never without one. Pure."
  [{:keys [queue-timeout-ms]} waited-ms]
  (boolean (and queue-timeout-ms (> waited-ms queue-timeout-ms))))

(defn wait-of
  "The Wait for a run the gate holds (`held`, the gate verdict) or, when
   `held` is nil, for one that found every slot taken. Pure."
  [{:keys [poll-ms mem-poll-ms]} held]
  (if held
    {:state :queued :info held :sleep-ms mem-poll-ms}
    {:state :queued :info {:reason :no-slot} :sleep-ms poll-ms}))

(defn wait-info
  "The facts heavy-wait records for `info`: `info` with the fence's :slots
   and the command as one line. Pure."
  [{:keys [slots cmd]} info]
  (assoc info :slots slots :cmd (str/join " " cmd)))

(defn run-argv
  "The scope argv the request's command runs under. Pure."
  [{:keys [cmd mem cpu-weight no-expand?]}]
  (scope-argv cmd (cond-> {:mem mem :cpu-weight cpu-weight} no-expand? (assoc :no-expand? true))))

(defn launch-opts
  "The launcher options of the request. Pure."
  [{:keys [cwd timeout-ms]}]
  {:cwd cwd :timeout-ms timeout-ms})

(defn run-kind
  "How `outcome` ended: the deadline first, then the exit code. The one
   place a launched run is judged. Pure."
  [{:keys [exit timed-out?]}]
  (cond timed-out?   :timed-out
        (zero? exit) :exited-zero
        :else        :exited-non-zero))

(defn ran-answer
  "The answer for `outcome`, launched in slot `slot` after `waited-ms`:
   the outcome as the launcher gave it, with :ok (it exited zero before its
   deadline) :slot :slots :waited-ms. Pure."
  [{:keys [slots]} slot waited-ms outcome]
  (assoc outcome :ok (= :exited-zero (run-kind outcome)) :slot slot :slots slots :waited-ms waited-ms))

(defn queue-timeout-answer
  "The refusal of a run that waited past its queue timeout. Pure."
  [{:keys [slots]} waited-ms]
  {:ok false :reason :queue-timeout :waited-ms waited-ms :slots slots})

(m/=> run-request [:=> [:cat [:sequential :string] :map] RunRequest])
(m/=> queue-expired? [:=> [:cat RunRequest :int] :boolean])
(m/=> wait-of [:=> [:cat RunRequest [:maybe :map]] Wait])
(m/=> wait-info [:=> [:cat RunRequest :map] :map])
(m/=> run-argv [:=> [:cat RunRequest] [:vector :string]])
(m/=> launch-opts [:=> [:cat RunRequest] [:map [:cwd [:maybe :string]] [:timeout-ms [:maybe :int]]]])
(m/=> run-kind [:=> [:cat Outcome] RunKind])
(m/=> ran-answer [:=> [:cat RunRequest :int :int Outcome] Answer])
(m/=> queue-timeout-answer [:=> [:cat RunRequest :int] Answer])

;; =============================================================================
;; Ports
;; =============================================================================

(defprotocol ISlotLock
  (try-acquire! [this i] "A handle for slot `i` when it was free and is now held, else nil.")
  (release! [this handle] "Let go of the slot `handle` holds."))

(defprotocol IProcessLauncher
  (launch! [this argv opts]
    "Run `argv` (opts :cwd :timeout-ms) to its end -> {:exit n :output s
     :timed-out? bool}."))

;; --- flock adapter ---

(defn- destroy-tree!
  "SIGKILL `p` and every process it spawned, descendants first:
   hive-system.process.tree/destroy-tree! with force? true."
  [^Process p]
  (tree/destroy-tree! p true))

(defrecord FlockSlotLock [dir]
  ISlotLock
  (try-acquire! [_ i]
    ;; flock -n holds the lock for as long as its child runs; the child says
    ;; so on stdout, so a line read means held and EOF means taken elsewhere.
    (let [p (.start (doto (ProcessBuilder. ^java.util.List
                                           ["flock" "-n" "-E" "75" (lock-path dir i)
                                            "sh" "-c" "echo held; exec sleep 2147483647"])
                      (.redirectErrorStream true)))
          line (try (.readLine (java.io.BufferedReader.
                                (java.io.InputStreamReader. (.getInputStream p))))
                    (catch Throwable _ nil))]
      (if (= "held" line)
        p
        (do (destroy-tree! p) nil))))
  (release! [_ handle]
    (when (instance? Process handle) (destroy-tree! handle))))

(defn flock-slot-lock
  "Slot locks on <dir>/hive-heavy.<i>.lock through flock(1)."
  ([] (flock-slot-lock lock-dir))
  ([dir] (->FlockSlotLock dir)))

;; --- process adapter ---

(def max-output-chars 16000)

(defn- tail [^String s n]
  (if (> (count s) n) (str "...[" (- (count s) n) " chars cut]\n" (subs s (- (count s) n))) s))

(defrecord ProcessLauncher []
  IProcessLauncher
  (launch! [_ argv {:keys [cwd timeout-ms]}]
    (let [pb (doto (ProcessBuilder. ^java.util.List (vec argv))
               (.redirectErrorStream true)
               (.redirectInput (java.lang.ProcessBuilder$Redirect/from (java.io.File. "/dev/null"))))
          _  (when cwd (.directory pb (java.io.File. ^String cwd)))
          p  (.start pb)
          out (future (slurp (.getInputStream p)))]
      (try
        (let [done? (.waitFor p (long (or timeout-ms Long/MAX_VALUE)) TimeUnit/MILLISECONDS)]
          (when-not done? (destroy-tree! p))
          {:exit       (if done? (.exitValue p) -1)
           :timed-out? (not done?)
           :output     (tail (str (deref out 2000 "")) max-output-chars)})
        (finally (when (.isAlive p) (destroy-tree! p) (future-cancel out)))))))

(defn process-launcher [] (->ProcessLauncher))

;; =============================================================================
;; Host readings
;; =============================================================================

(defn host-snapshot
  "The fresh host-pressure snapshot, else one direct /proc reading, else nil."
  []
  (or (host-pressure/current)
      (host-pressure/probe-reading (host-pressure/proc-probe))))

(defn cpu-controller?
  "Whether this user's systemd manager has the cpu controller, so a scope's
   CPUWeight counts: its cgroup.controllers file, false when it cannot be
   read. Never throws."
  []
  (cpu-controller-listed?
   (try (let [uid (java.nio.file.Files/getAttribute
                   (java.nio.file.Path/of "/proc/self" (make-array String 0))
                   "unix:uid" (make-array java.nio.file.LinkOption 0))]
          (slurp (str "/sys/fs/cgroup/user.slice/user-" uid ".slice/user@" uid
                      ".service/cgroup.controllers")))
        (catch Exception _ nil))))

(defn host-cores [] (.availableProcessors (Runtime/getRuntime)))

(defn- env-long [k] (some-> (System/getenv k) str/trim parse-long))
(defn- env-double [k] (some-> (System/getenv k) str/trim parse-double))

(defn- env-cpu-weight
  "HIVE_HEAVY_CPU_WEIGHT as a number, as its text when it is not one (the run
   then refuses it), nil when unset."
  []
  (when-let [s (some-> (System/getenv "HIVE_HEAVY_CPU_WEIGHT") str/trim not-empty)]
    (or (parse-long s) s)))

(defn configured
  "{:slots :mem :min-gb} from the env the shell script reads, else defaults."
  []
  {:slots  (slot-count (host-cores) (env-long "HIVE_HEAVY_SLOTS"))
   :mem    (or (not-empty (System/getenv "HIVE_HEAVY_MEM")) default-mem)
   :min-gb (or (env-double "HIVE_HEAVY_MIN_AVAIL_GB") default-min-gb)})

;; =============================================================================
;; The fence
;; =============================================================================

(defn- acquire-any!
  "[i handle] for the first free slot of `slots`, else nil."
  [lock slots]
  (some (fn [i] (when-let [h (try-acquire! lock i)] [i h])) (range slots)))

(defn- run-ports
  "The effects `run!` uses: the given ones, else the flock lock, the process
   launcher, the host snapshot, the user manager's cpu controller, the wall
   clock and Thread/sleep."
  [{:keys [lock launcher snapshot-fn cpu-controller-fn now-ms sleep-ms]}]
  {:lock        (or lock (flock-slot-lock))
   :launcher    (or launcher (process-launcher))
   :snapshot-fn (or snapshot-fn host-snapshot)
   :cpu-controller-fn (or cpu-controller-fn cpu-controller?)
   :now-ms      (or now-ms #(System/currentTimeMillis))
   :sleep-ms    (or sleep-ms #(Thread/sleep (long %)))})

(defn- wait-recorder
  "How one run tells heavy-wait about itself, under a key of its own, so the
   end of one of an agent's parallel runs leaves the others recorded:
   :record! (fn [state info]) marks it with `wait-info`, :clear! (0-arity)
   takes it off. Each reports the wait the agent is left in, when there is
   one. Both are no-ops without an agent."
  [{:keys [agent] :as req}]
  (let [run     (Object.)
        run-id  (run-facts/run-for-agent agent)
        report! #(when-let [entry (get (heavy-wait/registry) agent)]
                   (heavy-wait/report! agent entry))]
    {:record! (fn [state info]
                (when agent
                  (heavy-wait/mark! agent run state (cond-> (wait-info req info)
                                                      run-id (assoc :run-id run-id)))
                  (report!)))
     :clear!  (fn []
                (when agent
                  (heavy-wait/clear! agent run)
                  (report!)))}))

(defn- launch-in-slot!
  "Launch the request in the held slot [i handle], recording it :running,
   and let the slot go whatever happens. -> (ok outcome), or
   (err :heavy/launch-failed {:throwable t}) when the launch threw. The one
   place a run's exception is caught."
  [{:keys [lock launcher]} record! req [i h]]
  (try
    (record! :running {:slot i})
    (r/ok (launch! launcher (run-argv req) (launch-opts req)))
    (catch Throwable t (r/err :heavy/launch-failed {:throwable t}))
    (finally (release! lock h))))

(defn- outcome!
  "The outcome of a launch Result; a :heavy/launch-failed rethrows the
   launch's own throwable, which the `ss heavy` verb's guard answers."
  [result]
  (if (r/err? result) (throw (:throwable result)) (:ok result)))

(defn run!
  "Run `cmd` (vector of strings) in a slot of the fence, waiting while the
   host gate holds it back and while every slot is taken; `agent` (may be
   nil) is :queued in hive-agent.loop.heavy-wait while it waits and
   :running while it runs, and cleared at the end. An agent may have several
   runs at once; each is recorded on its own.
   Options: :lock :launcher :slots :mem :min-gb :cwd :timeout-ms
   :cpu-weight (1 to 10000, else it throws before anything runs; default
   HIVE_HEAVY_CPU_WEIGHT, else 20) :cpu-controller-fn (0-arg; false runs
   without the weight and adds :cpu-weight-note to a launched run's answer)
   :queue-timeout-ms (give up waiting, default none) :snapshot-fn :now-ms
   :sleep-ms :poll-ms :mem-poll-ms :no-expand? (pass --expand-environment=no;
   only when the local systemd-run knows it).
   -> {:ok bool :exit :output :slot :slots :waited-ms :timed-out?} or
      {:ok false :reason :queue-timeout :waited-ms :slots}. A launch that
   throws rethrows after the slot is let go and the wait cleared."
  [cmd opts]
  (let [{:keys [lock snapshot-fn now-ms cpu-controller-fn] :as ports} (run-ports opts)
        weighed? (cpu-controller-fn)
        req     (cond-> (run-request cmd (update opts :cpu-weight #(or % (env-cpu-weight))))
                  (not weighed?) (assoc :cpu-weight nil))
        {:keys [record! clear!]} (wait-recorder req)
        start   (now-ms)]
    (try
      (loop []
        (let [waited (- (now-ms) start)]
          (if (queue-expired? req waited)
            (queue-timeout-answer req waited)
            (let [held (gate (snapshot-fn) (:min-gb req))
                  slot (when-not held (acquire-any! lock (:slots req)))]
              (if slot
                (cond-> (ran-answer req (first slot) waited (outcome! (launch-in-slot! ports record! req slot)))
                  (not weighed?) (assoc :cpu-weight-note cpu-weight-note))
                (let [{:keys [state info sleep-ms] :as _wait} (wait-of req held)]
                  (record! state info)
                  ((:sleep-ms ports) sleep-ms)
                  (recur)))))))
      (finally (clear!)))))

(m/=> run! [:=> [:cat [:sequential :string] :map] Answer])

(defn status
  "The fence now: slots, which are held (probed with a try-lock that is let
   go at once), the gate, and every run that waits or runs."
  ([] (status {}))
  ([{:keys [lock slots min-gb snapshot-fn]
     :or {snapshot-fn host-snapshot}}]
   (let [lock   (or lock (flock-slot-lock))
         slots  (or slots (:slots (configured)))
         held   (mapv (fn [i] (if-let [h (try-acquire! lock i)] (do (release! lock h) false) true))
                      (range slots))]
     (status-of slots held (gate (snapshot-fn) (or min-gb default-min-gb)) (heavy-wait/runs)))))
