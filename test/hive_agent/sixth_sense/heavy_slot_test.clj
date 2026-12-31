(ns hive-agent.sixth-sense.heavy-slot-test
  "The heavy-run slot fence against STUB ports: a recording ISlotLock, a
   recording IProcessLauncher, a stub clock, sleep and host snapshot. No
   flock, no thread, no with-redefs. One harmless echo runs through the
   heavy systemd-run argv on this host, as the shell-scope tests do, when
   the shared probe says a user scope can be made."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.heavy-wait :as hw]
            [clojure.string]
            [hive-agent.sixth-sense.heavy-slot :as hs]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.scope-probe :as probe]
            [hive-agent.sixth-sense.pulse :as pulse]
            [hive-agent.swarm.run-facts :as run-facts]
            [hive-agent.tools.caller :as caller]))

;; =============================================================================
;; Stubs
;; =============================================================================

(defn- stub-lock
  "Slots in `taken` (a set atom) are held elsewhere; acquire/release recorded."
  [taken log]
  (reify hs/ISlotLock
    (try-acquire! [_ i]
      (when-not (contains? @taken i)
        (swap! taken conj i) (swap! log conj [:acquire i]) i))
    (release! [_ i] (swap! taken disj i) (swap! log conj [:release i]))))

(defn- stub-launcher [calls result]
  (reify hs/IProcessLauncher
    (launch! [_ argv opts] (swap! calls conj [argv opts]) result)))

(defn- clock [] (let [t (atom 0)] {:now-ms #(deref t) :sleep-ms #(swap! t + %) :t t}))

;; =============================================================================
;; Pure
;; =============================================================================

(deftest slot-count-is-a-quarter-of-the-cores
  (is (= 5 (hs/slot-count 22)))
  (is (= 4 (hs/slot-count 16)))
  (is (= 1 (hs/slot-count 2)) "never zero")
  (is (= 4 (hs/slot-count nil)) "unknown cores: the default")
  (is (= 4 (hs/slot-count 0)))
  (is (= 7 (hs/slot-count 22 7)) "an explicit override wins")
  (is (= 5 (hs/slot-count 22 0)) "a non-positive override is ignored"))

(defspec slot-count-never-exceeds-a-quarter-and-is-positive 100
  (prop/for-all [c (gen/choose 1 512)]
    (let [s (hs/slot-count c)]
      (and (pos? s) (<= s (max 1 (quot c 4)))))))

(deftest lock-paths-are-the-script's
  (is (= "/tmp/hive-heavy.0.lock" (hs/lock-path 0)))
  (is (= "/x/hive-heavy.3.lock" (hs/lock-path "/x" 3))))

(deftest gate-holds-runs-only-on-a-known-low-host
  (is (nil? (hs/gate {:mem-available-gb 9.5} 8.0)))
  (is (= {:reason :mem-low :mem-available-gb 7.9 :min-gb 8.0} (hs/gate {:mem-available-gb 7.9} 8.0)))
  (is (nil? (hs/gate nil 8.0)) "an unknown host does not hold runs back"))

(deftest scope-argv-wraps-in-a-memory-scope
  (is (= ["systemd-run" "--user" "--scope" "--quiet" "-p" "MemoryMax=6G" "-p" "MemorySwapMax=0"
          "-p" "CPUWeight=20" "-p" "CPUQuota=400%" "clojure" "-M:test"]
         (hs/scope-argv ["clojure" "-M:test"] {:mem "6G"})))
  (is (some #{"MemoryMax=4G"} (hs/scope-argv ["x"] {}))))

(defn- weights [argv] (filterv #(clojure.string/starts-with? % "CPUWeight") argv))

(deftest the-scope-argv-carries-a-cpu-weight
  (is (= ["CPUWeight=20"] (weights (hs/scope-argv ["x"] {}))) "the default")
  (is (= ["CPUWeight=55"] (weights (hs/scope-argv ["x"] {:cpu-weight 55}))) "the option changes it")
  (is (= [] (weights (hs/scope-argv ["x"] {:cpu-weight nil}))) "nil drops it")
  (doseq [w [1 10000]]
    (is (= [(str "CPUWeight=" w)] (weights (hs/scope-argv ["x"] {:cpu-weight w})))))
  (doseq [w [0 -1 10001 "20" 2.5]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"1 to 10000" (hs/scope-argv ["x"] {:cpu-weight w}))
        (pr-str w))))

(deftest the-cpu-controller-is-read-from-the-user-managers-controllers
  (is (true? (hs/cpu-controller-listed? "cpu memory pids\n")))
  (is (false? (hs/cpu-controller-listed? "cpuset memory pids\n")) "cpuset is not cpu")
  (is (false? (hs/cpu-controller-listed? "")))
  (is (false? (hs/cpu-controller-listed? nil)) "unreadable (cgroup v1, an old systemd): no controller"))

(defn- weighted-run
  "`hs/run!` over free stub slots -> [launches answer]."
  [opts]
  (let [calls (atom []) {:keys [now-ms sleep-ms]} (clock)
        r (hs/run! ["x"] (merge {:lock (stub-lock (atom #{}) (atom []))
                                 :launcher (stub-launcher calls {:exit 0 :output "" :timed-out? false})
                                 :slots 1 :snapshot-fn (constantly nil) :now-ms now-ms :sleep-ms sleep-ms
                                 :cpu-controller-fn (constantly true)}
                                opts))]
    [@calls r]))

(deftest a-heavy-run-carries-the-cpu-weight-or-a-note
  (let [[[[argv]] r] (weighted-run {:cpu-weight 30})]
    (is (= ["CPUWeight=30"] (weights argv)))
    (is (not (contains? r :cpu-weight-note))))
  (testing "a user slice without the cpu controller runs as before, with a note"
    (let [[[[argv]] r] (weighted-run {:cpu-controller-fn (constantly false)})]
      (is (= ["systemd-run" "--user" "--scope" "--quiet" "-p" "MemoryMax=4G" "-p" "MemorySwapMax=0"
              "-p" "CPUQuota=400%" "x"] argv))
      (is (:ok r))
      (is (= hs/cpu-weight-note (:cpu-weight-note r)))))
  (testing "a weight out of range is refused before anything runs"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"1 to 10000" (weighted-run {:cpu-weight 0})))))

;; =============================================================================
;; run! over stub ports
;; =============================================================================

(deftest a-free-slot-runs-at-once-and-is-released
  (let [taken (atom #{0}) log (atom []) calls (atom [])
        {:keys [now-ms sleep-ms]} (clock)
        r (hs/run! ["make" "test"] {:lock (stub-lock taken log)
                                    :launcher (stub-launcher calls {:exit 0 :output "ok" :timed-out? false})
                                    :slots 4 :snapshot-fn (constantly {:mem-available-gb 20.0})
                                    :cpu-controller-fn (constantly true)
                                    :now-ms now-ms :sleep-ms sleep-ms :cwd "/w"})]
    (is (= {:ok true :exit 0 :output "ok" :timed-out? false :slot 1 :slots 4 :waited-ms 0} r))
    (is (= [[:acquire 1] [:release 1]] @log) "slot 0 was held elsewhere; slot 1 taken and let go")
    (is (= "/w" (:cwd (second (first @calls)))))
    (is (= ["make" "test"] (take-last 2 (ffirst @calls))))))

(deftest a-run-waits-for-memory-then-for-a-slot-and-is-queued-meanwhile
  (let [agent "ling-heavy-1"
        taken (atom #{0 1}) log (atom []) calls (atom [])
        {:keys [now-ms t]} (clock)
        snaps (atom [{:mem-available-gb 5.0} {:mem-available-gb 12.0} {:mem-available-gb 12.0}])
        seen  (atom [])
        sleep (fn [ms]
                (swap! seen conj (select-keys (get (hw/registry) agent) [:state :reason]))
                (swap! t + ms)
                ;; a slot frees after the first slot poll
                (when (= 2 (count @seen)) (swap! taken disj 1)))
        r (hs/run! ["go" "test"] {:lock (stub-lock taken log)
                                  :launcher (stub-launcher calls {:exit 3 :output "FAIL" :timed-out? false})
                                  :slots 2 :min-gb 8.0 :agent agent
                                  :snapshot-fn #(let [s (first @snaps)] (swap! snaps (fn [v] (if (next v) (rest v) v))) s)
                                  :now-ms now-ms :sleep-ms sleep :poll-ms 5 :mem-poll-ms 15})]
    (is (= [{:state :queued :reason :mem-low} {:state :queued :reason :no-slot}] @seen))
    (is (= {:ok false :exit 3 :slot 1 :slots 2 :waited-ms 20}
           (select-keys r [:ok :exit :slot :slots :waited-ms])))
    (is (nil? (get (hw/registry) agent)) "the wait is cleared when the run ends")))

(deftest a-queue-timeout-gives-up-without-launching
  (let [calls (atom []) {:keys [now-ms sleep-ms]} (clock)
        r (hs/run! ["x"] {:lock (stub-lock (atom #{0}) (atom []))
                          :launcher (stub-launcher calls {:exit 0})
                          :slots 1 :queue-timeout-ms 12 :poll-ms 5 :agent "ling-q"
                          :snapshot-fn (constantly nil) :now-ms now-ms :sleep-ms sleep-ms})]
    (is (= :queue-timeout (:reason r)))
    (is (false? (:ok r)))
    (is (empty? @calls))
    (is (nil? (get (hw/registry) "ling-q")))))

(deftest of-two-parallel-runs-the-one-that-ends-first-does-not-hide-the-other
  (let [agent   "ling-parallel"
        started (java.util.concurrent.CountDownLatch. 2)
        gates   {"short" (promise) "long" (promise)}
        lock    (stub-lock (atom #{}) (atom []))
        run     (fn [cmd]
                  (future
                    (hs/run! [cmd] {:lock lock :slots 4 :agent agent :snapshot-fn (constantly nil)
                                    :launcher (reify hs/IProcessLauncher
                                                (launch! [_ _ _]
                                                  (.countDown started)
                                                  (deref (gates cmd) 5000 nil)
                                                  {:exit 0 :output "" :timed-out? false}))})))
        short   (run "short")
        long    (run "long")]
    (is (.await started 5 java.util.concurrent.TimeUnit/SECONDS))
    (deliver (gates "short") :go)
    (is (:ok (deref short 5000 nil)))
    (is (= :running (:state (hw/waiting agent {:dir "/nonexistent"})))
        "the ling still reads heavy-running while its second run is in a slot")
    (is (= ["long"] (keep #(when (= agent (:agent %)) (:cmd %))
                          (:waiting (hs/status {:lock lock :slots 1 :snapshot-fn (constantly nil)})))))
    (deliver (gates "long") :go)
    (is (:ok (deref long 5000 nil)))
    (is (nil? (hw/waiting agent {:dir "/nonexistent"})) "and nothing once both ended")))

(deftest status-reports-held-slots-gate-and-waiters
  (let [taken (atom #{2}) log (atom [])
        s (hs/status {:lock (stub-lock taken log) :slots 3 :min-gb 8.0
                      :snapshot-fn (constantly {:mem-available-gb 3.0})})]
    (is (= [2] (:held s)))
    (is (= 2 (:free s)))
    (is (= :mem-low (get-in s [:gate :reason])))
    (is (= #{2} @taken) "probing leaves every slot as it found it")))

;; =============================================================================
;; heavy-wait: marker files written by the shell client
;; =============================================================================

(deftest markers-parse-and-only-live-pids-count
  (is (= {:agent "ling-a" :pid 42 :state :running} (hw/parse-marker "ling-a.42" "running\n")))
  (is (= :queued (:state (hw/parse-marker "coordinator:abc.7" "queued"))))
  (is (nil? (hw/parse-marker "nopid" "queued")))
  (let [dir (doto (io/file (System/getProperty "java.io.tmpdir") (str "hw-" (System/nanoTime))) .mkdirs)]
    (try
      (spit (io/file dir "ling-b.100") "queued")
      (spit (io/file dir "ling-c.200") "running")
      (is (= {:agent "ling-b" :state :queued :pid 100 :source :script}
             (hw/waiting "ling-b" {:dir (str dir) :alive? #{100}})))
      (is (nil? (hw/waiting "ling-c" {:dir (str dir) :alive? #{100}})) "a dead pid is no wait")
      (is (nil? (hw/waiting "ling-b" {:dir (str dir "-absent") :alive? (constantly true)})))
      (finally (doseq [f (.listFiles dir)] (.delete f)) (.delete dir)))))

(deftest the-in-process-entry-wins-over-a-marker
  (is (= :tool (:source (hw/entry-for {"a" {:agent "a" :state :running :source :tool}}
                                      [{:agent "a" :pid 1 :state :queued}] (constantly true) "a")))))

;; =============================================================================
;; The pulse reads a heavy wait as its own state
;; =============================================================================

(deftest a-heavy-note-beats-queued-on-slot-then-heavy-running
  (let [p (pulse/beat pulse/empty-pulse "ling-h" {:event-type :queued-on-slot :message "x"} nil 10)
        q (pulse/beat p "ling-h" {:event-type :heavy-running :message "y"} nil 20)]
    (is (= :queued-on-slot (get-in p ["ling-h" :beat/state])))
    (is (= :heavy-running (get-in q ["ling-h" :beat/state])))
    (is (= "queued-on-slot" (get (first (pulse/view p {} 10)) "state")))))

;; =============================================================================
;; The verb, over a stub port
;; =============================================================================

(defn- body [r] (json/read-str (:text r)))

(deftest ss-heavy-without-cmd-answers-status-and-with-cmd-runs
  (let [ran  (atom nil)
        port {:heavy-status (fn [_] {:slots 5 :held [1] :free 4 :gate {:reason :ok} :waiting []})
              :heavy-no-expand? (constantly true)
              :heavy-run    (fn [argv opts] (reset! ran [argv opts]) {:ok true :exit 0 :output "done" :slot 0 :slots 5})}]
    (is (= {"slots" 5 "held" [1] "free" 4 "gate" {"reason" "ok"} "waiting" []}
           (body (tool/handle-ss port {:command "ss heavy"}))))
    (let [r (tool/handle-ss port {:command "heavy" :cmd "clojure -M:test" :mem "6G"
                                  :run_timeout_s "60" :_caller_id "ling-v"})]
      (is (not (:isError r)))
      (is (= "done" (get (body r) "output")))
      (is (= ["bash" "-c" "clojure -M:test"] (first @ran)))
      (is (= {:mem "6G" :timeout-ms 60000 :agent "ling-v"}
             (select-keys (second @ran) [:mem :timeout-ms :agent]))))
    (is (:isError (tool/handle-ss (assoc port :heavy-run (fn [_ _] {:ok false :exit 1}))
                                  {:command "heavy" :cmd ["false"]}))
        "a failing run is an MCP error")))

(deftest heavy-cmd-reads-argv-and-shell-strings
  (is (= ["a" "b"] (tool/heavy-cmd ["a" "b"])))
  (is (= ["a" "b"] (tool/heavy-cmd "[\"a\",\"b\"]")))
  (is (= ["bash" "-c" "echo hi"] (tool/heavy-cmd "echo hi")))
  (is (nil? (tool/heavy-cmd " ")))
  (is (nil? (tool/heavy-cmd nil))))

;; =============================================================================
;; systemd-run must not expand the command
;; =============================================================================

(def ^:private dollar-cmd
  "A heavy command with a dollar-variable, a double dollar and a single-quoted
   dollar-one: each one systemd-run 254+ would rewrite without the flag."
  "x=inner; echo \"[$x] $HOME pid=$$\"; echo a b | awk '{print $1}'")

(defn- heavy-through-the-verb
  "Run `ss heavy cmd=dollar-cmd` through handle-ss with the real `hs/run!`
   over stub lock and launcher; the probe's answer is `supported?`.
   -> [launched-argv answer-body]."
  [supported?]
  (let [calls (atom []) {:keys [now-ms sleep-ms]} (clock)
        port  {:heavy-no-expand? (constantly supported?)
               :heavy-run (fn [argv opts]
                            (hs/run! argv (assoc opts
                                                 :lock (stub-lock (atom #{}) (atom []))
                                                 :launcher (stub-launcher calls {:exit 0 :output "ok" :timed-out? false})
                                                 :snapshot-fn (constantly {:mem-available-gb 20.0})
                                                 :cpu-controller-fn (constantly true)
                                                 :now-ms now-ms :sleep-ms sleep-ms :agent nil)))}
        r     (tool/handle-ss port {:command "ss heavy" :cmd dollar-cmd :mem "6G"})]
    [(ffirst @calls) (body r)]))

(deftest a-heavy-run-is-its-callers-whatever-the-arguments-say
  (let [agent* (atom nil)
        port   {:heavy-no-expand? (constantly true)
                :heavy-run (fn [_ opts] (reset! agent* (:agent opts)) {:ok true :exit 0})}
        call!  (fn [params] (tool/handle-ss port (merge {:command "ss heavy" :cmd "true"} params)) @agent*)]
    (is (= "me" (binding [caller/*ling-id* "me"] (call! {:agent_id "victim" :_caller_id "forged"}))))
    (is (= "coordinator:1" (call! {:agent_id "victim" :_caller_id "coordinator:1"})))
    (is (nil? (call! {:agent_id "victim"})) "nobody verified: nobody's clock")))

(deftest a-queued-run-names-the-ling-run-it-was-called-from
  (let [agent (str "ling-run-id-" (random-uuid)) seen* (atom []) taken (atom #{0})]
    (run-facts/register-run! agent "r7")
    (try
      (hs/run! ["x"] {:lock (stub-lock taken (atom [])) :slots 1 :agent agent
                      :launcher (stub-launcher (atom []) {:exit 0 :output "" :timed-out? false})
                      :snapshot-fn (constantly nil) :now-ms (constantly 0)
                      :sleep-ms (fn [_]
                                  (swap! seen* conj (hw/queued? (hw/fence-wait agent "r7"))
                                         (hw/fence-wait agent "r6"))
                                  (reset! taken #{}))})
      (is (= [true nil] @seen*))
      (finally (run-facts/release-run! "r7")))))

(deftest a-heavy-command-reaches-bash-byte-for-byte
  (let [[argv answer] (heavy-through-the-verb true)
        flag (.indexOf ^java.util.List argv "--expand-environment=no")
        bash (.indexOf ^java.util.List argv "bash")]
    (is (= ["bash" "-c" dollar-cmd] (take-last 3 argv)) "the command text is unchanged")
    (is (= (seq (.getBytes ^String dollar-cmd "UTF-8")) (seq (.getBytes ^String (last argv) "UTF-8")))
        "byte for byte")
    (is (<= 0 flag) (pr-str argv))
    (is (< flag bash) "the flag comes before the command")
    (is (= "systemd-run" (first argv)))
    (is (some #{"MemoryMax=6G"} argv) "the memory limit is as before")
    (is (some #{"CPUQuota=400%"} argv) "the CPU quota is as before")
    (is (not (contains? answer "note")) "no note when the option is known")
    (is (= "ok" (get answer "output")))))

(deftest an-old-systemd-run-runs-as-before-with-a-note
  (let [[argv answer] (heavy-through-the-verb false)]
    (is (not-any? #{"--expand-environment=no"} argv))
    (is (= (hs/scope-argv ["bash" "-c" dollar-cmd] {:mem "6G"}) argv) "today's argv, unchanged")
    (is (= {"id" "expand-environment-unsupported" "line" (:line hs/expand-note)}
           (get answer "note")))
    (is (string? (:line hs/expand-note)))
    (is (not (clojure.string/includes? (:line hs/expand-note) "\n")) "one line")))

(deftest a-queue-timeout-carries-no-note
  (let [port {:heavy-no-expand? (constantly false)
              :heavy-run (fn [_ _] {:ok false :reason :queue-timeout :waited-ms 5 :slots 1})}
        a    (body (tool/handle-ss port {:command "ss heavy" :cmd "true"}))]
    (is (= "queue-timeout" (get a "reason")))
    (is (not (contains? a "note")) "nothing ran, so nothing was expanded")))

(deftest the-note-is-data
  (is (nil? (hs/heavy-note true)))
  (is (= hs/expand-note (hs/heavy-note false)))
  (is (keyword? (:id (hs/heavy-note false)))))

(deftest run-passes-the-flag-only-when-asked
  (let [run (fn [opts]
              (let [calls (atom []) {:keys [now-ms sleep-ms]} (clock)]
                (hs/run! ["bash" "-c" dollar-cmd]
                         (merge {:lock (stub-lock (atom #{}) (atom []))
                                 :launcher (stub-launcher calls {:exit 0 :output "" :timed-out? false})
                                 :slots 1 :snapshot-fn (constantly nil)
                                 :cpu-controller-fn (constantly true)
                                 :now-ms now-ms :sleep-ms sleep-ms}
                                opts))
                (ffirst @calls)))]
    (is (= (hs/scope-argv ["bash" "-c" dollar-cmd] {:mem "4G" :no-expand? true})
           (run {:no-expand? true})))
    (is (= (hs/scope-argv ["bash" "-c" dollar-cmd] {:mem "4G"})
           (run {})))))

(deftest the-heavy-argv-really-runs-unexpanded-on-this-host
  (testing "a harmless echo through the heavy argv and the real launcher; only
            when the shared probe says this host's systemd-run knows the flag"
    (if-not (and (probe/expand-option-known? probe/default-expand-option)
                 (probe/scope-capable? probe/default-capability))
      (let [argv (hs/scope-argv ["bash" "-c" "true"] {:mem "256M"})]
        (println "heavy argv real run skipped: no systemd user scope with --expand-environment=no here")
        (is (not-any? #{"--expand-environment=no"} argv)
            "skipped (counted): this host has no systemd-run 254+ with a user scope; the unflagged argv carries no flag"))
      (let [argv (hs/scope-argv ["bash" "-c" "x=inner; echo \"[$x]\"; echo \"pid=$$\"; echo a b | awk '{print $1}'"]
                                {:mem "256M" :no-expand? true})
            r    (hs/launch! (hs/process-launcher) argv {:timeout-ms 30000})]
        (is (= 0 (:exit r)) (pr-str r))
        (is (clojure.string/includes? (:output r) "[inner]") (pr-str r))
        (is (re-find #"pid=\d+" (:output r)) (pr-str r))
        (is (re-find #"(?m)^a$" (:output r)) (pr-str r))))))
