(ns hive-agent.tools.shell-scope
  "A ling's shell children each get their own memory-limited systemd scope.

   A ling runs in-process, so every command its bash tool starts is a child
   of the server JVM, inside the server's cgroup scope, with no memory limit
   of its own. A test binary that grew to 24 GB was killed by the kernel
   INSIDE the server's scope, and systemd-oomd then took the server and every
   in-process ling with it.

   Here each command runs as `systemd-run --user --scope --quiet --unit=<u>
   -p MemoryMax=<limit> -p MemorySwapMax=0 -p CPUWeight=<weight> bash -c
   <command>`: the argv
   `swarm ss heavy` builds (hive-agent.sixth-sense.heavy-slot/scope-argv),
   without its CPU quota. systemd-run --scope execs the command in place, so
   the pid, stdin, stdout, cwd, environment and exit code are the command's
   own. The kernel then kills the child at its own limit, not the server.

   Config (config.edn [:services :agent :shell-scope]):
     :enabled?    false turns scoping off (default on)
     :memory-max  the scope's MemoryMax (default `default-memory-max`)
     :cpu-weight  the scope's CPUWeight, 1 to 10000 (default 20, heavy-slot's;
                  the server's own scope has 100, so it goes first when the
                  processor is short). Another value runs nothing and answers
                  :shell-scope/invalid-cpu-weight. A user slice without the
                  cpu controller runs without it, with a :note on :scope.
   A command that needs more goes through `swarm ss heavy` with mem=.

   Capability is decided BEFORE a command runs, never from its output: one
   `systemd-run --user --scope --quiet --expand-environment=no -- true` probe
   (exit code only, `probe-timeout-ms`), cached in a capability holder; a yes
   is re-asked after `yes-ttl-ms`, a no after `no-ttl-ms`. The probe and its
   cache live in hive-agent.sixth-sense.scope-probe, shared with `swarm ss
   heavy`; the names here delegate to it. Probe no: the command runs plain,
   {:scope {:scoped? false :reason :shell-scope/unavailable}}. Probe yes: the
   command runs scoped exactly ONCE; the user's command is never re-run.
   A launch that throws (the systemd-run exec itself failed) answers
   :reason :shell-scope/launch-failed and forgets the cached capability.
   systemd-run also exits 1, without running the command, when the user bus
   went away after a cached yes; ordinary commands exit 1 too. So a scoped
   exit 1 forgets the capability and probes once (one cheap probe per failing
   command): a no now marks THIS answer :scope {:scoped? true :reason
   :shell-scope/launch-failed} with `launch-failed-hint`, and the next command
   runs plain; a yes leaves the exit 1 as the command's own. systemd is asked
   how a scope ended (`scope-result!`) only after exit 137 (SIGKILL); an
   oom-kill answers :reason :shell/memory-limit with the limit and a hint.

   Pure      `memory-max`, `plain-argv`, `unscoped-reason`, `shell-argv`,
             `cached-answer`, `may-be-kill?`, `memory-kill?`, `shell-answer`,
             `scope-launch-suspect?`, `launch-failed-answer`.
   Holder    `capability-holder`, `scope-capable?`, `forget-capability!`;
             `default-capability` probes with `systemd-probe`.
   Effects   `execute` over injected ports (`default-ports` for the host),
             `read-config`, `linux?`, `new-unit`, `scope-result!`."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-agent.sixth-sense.heavy-slot :as heavy-slot]
            [hive-agent.sixth-sense.scope-probe :as scope-probe])
  (:import [java.io IOException]
           [java.util UUID]
           [java.util.concurrent TimeUnit]))

(def default-memory-max
  "MemoryMax of a ling shell child's scope when config names none. Twice
   heavy-slot's per-run default (4G) and equal to its 8G MemAvailable gate:
   an unfenced command may use what the fence keeps free, no more."
  "8G")

(def config-path
  "Where the shell-scope config lives in config.edn."
  [:services :agent :shell-scope])

(def unit-prefix "hive-ling-sh-")

(def probe-argv
  "The capability probe (hive-agent.sixth-sense.scope-probe/probe-argv)."
  scope-probe/probe-argv)

(def probe-timeout-ms
  "How long the probe may take before it counts as no (scope-probe's)."
  scope-probe/probe-timeout-ms)

(def yes-ttl-ms
  "A cached yes is re-probed after this long (scope-probe's)."
  scope-probe/yes-ttl-ms)

(def no-ttl-ms
  "A cached no is re-probed after this long (scope-probe's)."
  scope-probe/no-ttl-ms)

(def sigkill-exit
  "The exit status of a process killed by SIGKILL (128 + 9), the only status
   after which systemd is asked whether the kernel's OOM killer sent it."
  137)

(def ss-heavy-hint
  "Run a command that needs more memory through `swarm ss heavy` with mem=<size>.")

;; =============================================================================
;; Schemas
;; =============================================================================

(def Config
  [:maybe [:map
           [:enabled? {:optional true} [:maybe :boolean]]
           [:memory-max {:optional true} [:maybe :string]]
           [:cpu-weight {:optional true} :any]]])

(def Facts
  [:map
   [:linux? :boolean]
   [:scope-capable? {:optional true} [:maybe :boolean]]
   [:cpu-controller? {:optional true} [:maybe :boolean]]
   [:unit {:optional true} [:maybe :string]]])

(def Scope
  [:map
   [:scoped? :boolean]
   [:reason {:optional true} :keyword]
   [:unit {:optional true} :string]
   [:memory-max {:optional true} :string]
   [:note {:optional true} heavy-slot/Note]])

(def Plan [:map [:argv [:vector :string]] [:scope Scope]])

(def RunFacts
  [:map
   [:stdout {:optional true} [:maybe :string]]
   [:exit-code {:optional true} [:maybe :int]]
   [:scope {:optional true} [:maybe Scope]]
   [:scope-result {:optional true} [:maybe :string]]])

(def Cache scope-probe/Cache)

(def Holder scope-probe/Holder)

(def Ports
  [:map
   [:config Config]
   [:linux? :boolean]
   [:cpu-controller? {:optional true} [:maybe :boolean]]
   [:unit {:optional true} [:maybe :string]]
   [:capability fn?]
   [:forget! fn?]
   [:launch fn?]
   [:scope-result fn?]])

;; =============================================================================
;; Pure
;; =============================================================================

(defn memory-max
  "The scope's MemoryMax from `config`, else `default-memory-max`. Pure."
  [config]
  (or (some-> (:memory-max config) str str/trim not-empty) default-memory-max))

(defn cpu-weight
  "The scope's CPUWeight from `config`, else heavy-slot's default. Pure."
  [config]
  (if-some [w (:cpu-weight config)] w heavy-slot/default-cpu-weight))

(defn plain-argv
  "The argv that runs `command` unscoped, as the bash tool always has. Pure."
  [command]
  ["bash" "-c" (str command)])

(defn unscoped-reason
  "nil when a command may run scoped, else the keyword saying why not. Pure."
  [config facts]
  (cond (false? (:enabled? config))        :shell-scope/disabled
        (not (:linux? facts))              :shell-scope/not-linux
        (not (true? (:scope-capable? facts))) :shell-scope/unavailable
        :else                              nil))

(defn shell-argv
  "Which argv runs `command`, from the shell-scope `config` and the host
   `facts` ({:linux? :scope-capable? <the probe's answer> :unit <scope unit
   name> :cpu-controller? <false: no CPUWeight, and :scope says so in
   :note>}): {:argv [...] :scope {:scoped? ...}}. Pure."
  [command config facts]
  (if-let [reason (unscoped-reason config facts)]
    {:argv (plain-argv command) :scope {:scoped? false :reason reason}}
    (let [mem  (memory-max config)
          unit (some-> (:unit facts) not-empty)
          weighed? (not (false? (:cpu-controller? facts)))]
      {:argv  (heavy-slot/scope-argv (plain-argv command)
                                     (cond-> {:mem mem :cpu-quota nil :no-expand? true
                                              :cpu-weight (when weighed? (cpu-weight config))}
                                       unit (assoc :unit unit)))
       :scope (cond-> {:scoped? true :memory-max mem}
                unit (assoc :unit unit)
                (not weighed?) (assoc :note heavy-slot/cpu-weight-note))})))

(defn invalid-weight-answer
  "The answer when the configured CPUWeight `w` is refused: nothing ran. Pure."
  [w]
  {:stdout    ""
   :exit-code -1
   :reason    :shell-scope/invalid-cpu-weight
   :scope     {:scoped? false :reason :shell-scope/invalid-cpu-weight}
   :error     (str ":shell-scope/invalid-cpu-weight " (heavy-slot/cpu-weight-refusal w)
                   " at " (pr-str (conj config-path :cpu-weight))
                   " of config.edn; the command did not run.")})

(defn cached-answer
  "The cached capability when it is still fresh at `now-ms` (a yes for
   `yes-ttl-ms`, a no for `no-ttl-ms`), else nil. Pure; scope-probe's."
  [cache now-ms]
  (scope-probe/cached-answer cache now-ms))

(defn may-be-kill?
  "True when `exit-code` can be a SIGKILL, the one status worth asking systemd
   about. Pure."
  [exit-code]
  (= sigkill-exit exit-code))

(defn memory-kill?
  "True when the run was SIGKILLed and its scope's Result is oom-kill. Pure."
  [exit-code scope-result]
  (boolean (and (may-be-kill? exit-code) (= "oom-kill" scope-result))))

(defn shell-answer
  "The bash tool's answer from a run's facts: the run map with its :scope,
   and, when the kernel killed it for memory, :reason :shell/memory-limit,
   :memory-max, :hint and an :error saying so. Pure."
  [{:keys [stdout exit-code scope scope-result] :as run}]
  (let [base (cond-> (dissoc run :scope-result) scope (assoc :scope scope))]
    (if (and (:scoped? scope) (memory-kill? exit-code scope-result))
      (let [mem (:memory-max scope)]
        (assoc base
               :reason :shell/memory-limit
               :memory-max mem
               :hint ss-heavy-hint
               :error (str ":shell/memory-limit the kernel killed the command for exceeding"
                           " MemoryMax=" mem " of its own scope (exit " exit-code
                           "; the server was not touched). " ss-heavy-hint
                           (when-not (str/blank? stdout) (str "\nOutput:\n" stdout)))))
      base)))

(def scope-launch-failure-exit
  "systemd-run's exit status when it could not start the scope (the command
   then never ran). Ordinary commands exit 1 too, so this only makes a run
   SUSPECT; a fresh probe tells the two apart."
  1)

(def launch-failed-hint
  "The command did not run (its systemd scope could not be started); it may be repeated.")

(defn scope-launch-suspect?
  "True when a scoped run's `exit-code` may be systemd-run failing to start
   the scope rather than the command's own exit. Pure."
  [exit-code]
  (= scope-launch-failure-exit exit-code))

(defn launch-failed-answer
  "The answer for a scoped `run` that exited 1 while a fresh probe says no
   scope can be made: the command did not run. Pure."
  [run scope]
  (assoc run
         :scope  (assoc scope :reason :shell-scope/launch-failed)
         :reason :shell-scope/launch-failed
         :hint   launch-failed-hint
         :error  (str ":shell-scope/launch-failed " launch-failed-hint
                      (when-not (str/blank? (:stdout run)) (str "\nOutput:\n" (:stdout run))))))

(m/=> scope-launch-suspect? [:=> [:cat [:maybe :int]] :boolean])
(m/=> launch-failed-answer [:=> [:cat RunFacts Scope] :map])

(m/=> memory-max [:=> [:cat Config] :string])
(m/=> cpu-weight [:=> [:cat Config] :any])
(m/=> invalid-weight-answer [:=> [:cat :any] :map])
(m/=> plain-argv [:=> [:cat :any] [:vector :string]])
(m/=> unscoped-reason [:=> [:cat Config Facts] [:maybe :keyword]])
(m/=> shell-argv [:=> [:cat :any Config Facts] Plan])
(m/=> cached-answer [:=> [:cat Cache :int] [:maybe :boolean]])
(m/=> may-be-kill? [:=> [:cat [:maybe :int]] :boolean])
(m/=> memory-kill? [:=> [:cat [:maybe :int] [:maybe :string]] :boolean])
(m/=> shell-answer [:=> [:cat RunFacts] :map])

;; =============================================================================
;; Capability holder
;; =============================================================================

(defn capability-holder
  "A cache of the answer of `probe` (0-arg, truthy = a scope can be made),
   timed by `clock` (0-arg, epoch ms). scope-probe's."
  [probe clock]
  (scope-probe/capability-holder probe clock))

(defn scope-capable?
  "The holder's capability: the cached answer while fresh, else one probe
   (a throw counts as no), cached. Concurrent callers share one probe.
   scope-probe's."
  [holder]
  (scope-probe/scope-capable? holder))

(defn forget-capability!
  "Drop the cached answer: the next command probes again. scope-probe's."
  [holder]
  (scope-probe/forget-capability! holder))

(m/=> capability-holder [:=> [:cat fn? fn?] Holder])
(m/=> scope-capable? [:=> [:cat Holder] :boolean])
(m/=> forget-capability! [:=> [:cat Holder] :nil])

;; =============================================================================
;; Effects
;; =============================================================================

(defn systemd-probe
  "Run `probe-argv`: true when it exits 0 within `probe-timeout-ms`. Reads
   no output. Never throws. scope-probe's."
  []
  (scope-probe/systemd-probe))

(def default-capability
  "The process capability holder: scope-probe's one cache, shared with
   `swarm ss heavy`."
  scope-probe/default-capability)

(defn read-config
  "The shell-scope map from config.edn, nil when absent. Never throws."
  []
  (try (let [v ((requiring-resolve 'hive-agent.config/config-edn-value) config-path)]
         (when (map? v) v))
       (catch Throwable _ nil)))

(defn linux?
  "True on a Linux host."
  []
  (str/starts-with? (str/lower-case (System/getProperty "os.name" "")) "linux"))

(defn new-unit
  "A fresh, unique scope unit name."
  []
  (str unit-prefix (UUID/randomUUID)))

(defn- run-quiet [argv]
  (let [p (.start (doto (ProcessBuilder. ^java.util.List argv) (.redirectErrorStream true)))
        out (future (slurp (.getInputStream p)))]
    (if (.waitFor p 5 TimeUnit/SECONDS)
      (str/trim (deref out 1000 ""))
      (do (.destroyForcibly p) nil))))

(defn scope-result!
  "The ended scope `unit`'s Result (\"oom-kill\", \"success\", ...), then clears
   a failed scope so it does not linger. nil when systemctl cannot say.
   Never throws."
  [unit]
  (try (let [u (str unit ".scope")
             r (some-> (run-quiet ["systemctl" "--user" "show" "-p" "Result" "--value" u]) not-empty)]
         (when (and r (not= "success" r))
           (run-quiet ["systemctl" "--user" "reset-failed" u]))
         r)
       (catch Throwable _ nil)))

(defn default-ports
  "The host's ports for `execute`, around `launch` (argv -> run map
   {:stdout :exit-code :error?})."
  [launch]
  {:config       (read-config)
   :linux?       (linux?)
   :cpu-controller? (heavy-slot/cpu-controller?)
   :unit         (new-unit)
   :capability   #(scope-capable? scope-probe/default-capability)
   :forget!      #(forget-capability! scope-probe/default-capability)
   :launch       launch
   :scope-result scope-result!})

(defn- launch-failed-run
  "The run outcome of a scoped launch that threw before the command ran: it is
   never re-run, and the next command probes for a scope again."
  [^IOException e scope]
  {:stdout    ""
   :exit-code -1
   :reason    :shell-scope/launch-failed
   :scope     (assoc scope :reason :shell-scope/launch-failed)
   :error     (str ":shell-scope/launch-failed the scoped launch failed before the"
                   " command ran (" (ex-message e) "); not re-run. The next"
                   " command probes for a scope again.")})

(defn- scoped-answer
  "The run `run` of a scoped launch, as the tool's answer. A suspect exit code
   forgets the scope capability and probes again: a no marks the answer
   launch-failed, a yes leaves the exit 1 as the command's own. A run that may
   have been OOM-killed carries the scope's Result. `probe!` answers whether a
   scope can be made now, `forget!` drops the cached capability."
  [run scope {:keys [capability forget! scope-result]}]
  (let [forget-and-probe (fn [] (forget!) (capability))]
    (cond
      (instance? IOException run)
      (do (forget!) (launch-failed-run run scope))

      (and (not (:error run)) (scope-launch-suspect? (:exit-code run)))
      (if (forget-and-probe)
        (shell-answer (assoc run :scope scope))
        (launch-failed-answer run scope))

      (and (:unit scope) (not (:error run)) (may-be-kill? (:exit-code run)))
      (shell-answer (assoc run :scope scope :scope-result (scope-result (:unit scope))))

      :else (shell-answer (assoc run :scope scope)))))

(defn execute
  "Run `command` once through `ports`: decide the argv (probing only when
   scoping is enabled on Linux), launch it, and answer the run with its
   :scope. The command is never re-run. A scoped launch that throws answers
   :shell-scope/launch-failed and forgets the capability. A scoped run that
   exits 1 also forgets it and probes once (systemd-run exits 1, unrun, when
   the user bus went away after a cached yes): a no now marks this answer
   :shell-scope/launch-failed with `launch-failed-hint`; a yes leaves the exit
   1 as the command's own. A configured CPUWeight outside 1 to 10000 runs
   nothing and answers :shell-scope/invalid-cpu-weight. A plain launch that
   throws throws, as the bash tool always has."
  [command {:keys [config linux? unit capability launch] :as ports}]
  (let [probe? (and linux? (not (false? (:enabled? config))))
        facts  (cond-> {:linux? (boolean linux?) :unit unit :cpu-controller? (:cpu-controller? ports)}
                 probe? (assoc :scope-capable? (boolean (capability))))
        weight (cpu-weight config)]
    (if (and (nil? (unscoped-reason config facts)) (not (heavy-slot/cpu-weight? weight)))
      (invalid-weight-answer weight)
      (let [{:keys [argv scope]} (shell-argv command config facts)]
        (if-not (:scoped? scope)
          (shell-answer (assoc (launch argv) :scope scope))
          (scoped-answer (try (launch argv) (catch IOException e e)) scope ports))))))

(m/=> systemd-probe [:=> [:cat] :boolean])
(m/=> read-config [:=> [:cat] Config])
(m/=> linux? [:=> [:cat] :boolean])
(m/=> new-unit [:=> [:cat] :string])
(m/=> scope-result! [:=> [:cat :string] [:maybe :string]])
(m/=> default-ports [:=> [:cat fn?] Ports])
(m/=> execute [:=> [:cat :any Ports] :map])
