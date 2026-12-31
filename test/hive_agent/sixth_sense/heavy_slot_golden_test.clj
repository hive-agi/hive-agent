(ns hive-agent.sixth-sense.heavy-slot-golden-test
  "Golden lock on `heavy-slot/run!` and the `ss heavy` verb: whole answers
   as data, the argv and launch options, the heavy-wait registry entries a
   run records, and what a launch that throws leaves behind. Stubs are
   passed in as arguments, no with-redefs; the two adapters (flock slot
   lock, process launcher) are run against the same contract as the stubs,
   with small sh commands only. The one systemd scope run (a memory kill
   at 32M) is gated on the shared scope probe, like the suite's real run."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.heavy-wait :as hw]
            [hive-agent.sixth-sense.heavy-slot :as hs]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.scope-probe :as probe]))

(defn- stub-lock
  "ISlotLock over a set atom of slots held elsewhere; the handle is the slot
   index; every acquire and release is logged."
  [taken log]
  (reify hs/ISlotLock
    (try-acquire! [_ i]
      (when-not (contains? @taken i)
        (swap! taken conj i) (swap! log conj [:acquire i]) i))
    (release! [_ i] (swap! taken disj i) (swap! log conj [:release i]))))

(defn- stub-launcher
  "IProcessLauncher that records [argv opts] and answers `result`, or calls
   `result` with the argv and opts when it is a fn."
  [calls result]
  (reify hs/IProcessLauncher
    (launch! [_ argv opts]
      (swap! calls conj [argv opts])
      (if (fn? result) (result argv opts) result))))

(defn- clock
  "A stub clock: now-ms reads `t`, sleep-ms advances it and logs the sleep."
  []
  (let [t (atom 0) slept (atom [])]
    {:now-ms #(deref t) :sleep-ms (fn [ms] (swap! slept conj ms) (swap! t + ms)) :t t :slept slept}))

(defn- seq-fn
  "A 0-arg fn answering the values of `xs` in turn, then the last forever."
  [xs]
  (let [s (atom xs)]
    (fn [] (let [v (first @s)] (swap! s #(if (next %) (rest %) %)) v))))

(defn- body [r] (json/read-str (:text r)))

(def ^:private argv-6g
  ["systemd-run" "--user" "--scope" "--quiet" "-p" "MemoryMax=6G" "-p" "MemorySwapMax=0"
   "-p" "CPUWeight=20" "-p" "CPUQuota=400%"])

(defn- run-with
  "`hs/run!` over a stub lock (slots in `taken` held elsewhere), a stub
   launcher answering `result`, a stub clock and `snaps` as the successive
   host snapshots. -> {:r answer :log lock-log :calls launches :slept sleeps}."
  [cmd {:keys [taken result snaps] :or {taken #{} snaps [nil]} :as opts}]
  (let [taken (atom taken) log (atom []) calls (atom [])
        {:keys [now-ms sleep-ms slept]} (clock)
        r (hs/run! cmd (merge {:lock (stub-lock taken log)
                               :launcher (stub-launcher calls result)
                               :snapshot-fn (seq-fn snaps)
                               :cpu-controller-fn (constantly true)
                               :now-ms now-ms :sleep-ms sleep-ms}
                              (dissoc opts :taken :result :snaps)))]
    {:r r :log @log :calls @calls :slept @slept}))

(deftest golden-admitted-and-ran
  (testing "a free slot: the whole answer, the argv, the launch opts, one acquire and one release"
    (is (= {:r     {:ok true :exit 0 :output "ok" :timed-out? false :slot 0 :slots 2 :waited-ms 0}
            :log   [[:acquire 0] [:release 0]]
            :calls [[(conj argv-6g "make" "test") {:cwd "/w" :timeout-ms 60000}]]
            :slept []}
           (run-with ["make" "test"] {:slots 2 :mem "6G" :cwd "/w" :timeout-ms 60000
                                      :result {:exit 0 :output "ok" :timed-out? false}})))))

(deftest golden-defaults-when-options-are-absent
  (testing "no :mem is 4G, no :cwd and no :timeout-ms reach the launcher as nil,
            no :slots is 4 slots, no :min-gb is 8.0"
    (let [{:keys [r calls]} (run-with ["x"] {:taken #{0 1 2} :snaps [{:mem-available-gb 8.0}]
                                             :result {:exit 0 :output "" :timed-out? false}})]
      (is (= {:ok true :exit 0 :output "" :timed-out? false :slot 3 :slots 4 :waited-ms 0} r))
      (is (= [[["systemd-run" "--user" "--scope" "--quiet" "-p" "MemoryMax=4G" "-p" "MemorySwapMax=0"
                "-p" "CPUWeight=20" "-p" "CPUQuota=400%" "x"]
               {:cwd nil :timeout-ms nil}]]
             calls))))
  (testing "the default polls: 15000 ms while the gate holds, 5000 ms while no slot is free"
    (let [taken (atom #{0 1 2 3}) {:keys [now-ms sleep-ms slept]} (clock)
          snaps (seq-fn [{:mem-available-gb 7.99} nil])
          sleep (fn [ms] (sleep-ms ms) (when (= 2 (count @slept)) (reset! taken #{})))
          r (hs/run! ["x"] {:lock (stub-lock taken (atom [])) :snapshot-fn snaps
                            :cpu-controller-fn (constantly true)
                            :launcher (stub-launcher (atom []) {:exit 0 :output "" :timed-out? false})
                            :now-ms now-ms :sleep-ms sleep})]
      (is (= [15000 5000] @slept))
      (is (= {:ok true :exit 0 :output "" :timed-out? false :slot 0 :slots 4 :waited-ms 20000} r)))))

(deftest golden-non-zero-exit
  (is (= {:ok false :exit 3 :output "FAIL" :timed-out? false :slot 0 :slots 1 :waited-ms 0}
         (:r (run-with ["x"] {:slots 1 :result {:exit 3 :output "FAIL" :timed-out? false}})))))

(deftest golden-timeout
  (testing "the launcher's timeout answer passes through, with :ok false"
    (is (= {:ok false :exit -1 :output "partial" :timed-out? true :slot 0 :slots 1 :waited-ms 0}
           (:r (run-with ["x"] {:slots 1 :result {:exit -1 :output "partial" :timed-out? true}})))))
  (testing "a timed-out run is not ok even when its exit reads 0"
    (is (false? (:ok (:r (run-with ["x"] {:slots 1 :result {:exit 0 :output "" :timed-out? true}})))))))

(deftest golden-killed-for-memory-is-a-plain-non-zero-exit
  (testing "a scope OOM kill reaches run! as exit 137 (128 + SIGKILL); no own shape, no own key"
    (is (= {:ok false :exit 137 :output "" :timed-out? false :slot 0 :slots 1 :waited-ms 0}
           (:r (run-with ["x"] {:slots 1 :result {:exit 137 :output "" :timed-out? false}}))))))

(deftest golden-queue-timeout-refusal
  (testing "every slot held: waits in poll steps, then the refusal, nothing launched or released"
    (is (= {:r     {:ok false :reason :queue-timeout :waited-ms 15 :slots 1}
            :log   []
            :calls []
            :slept [5 5 5]}
           (run-with ["x"] {:taken #{0} :slots 1 :queue-timeout-ms 12 :poll-ms 5 :result {:exit 0}}))))
  (testing "the bound is strict: a wait of exactly queue-timeout-ms keeps waiting"
    (is (= {:ok false :reason :queue-timeout :waited-ms 15 :slots 1}
           (:r (run-with ["x"] {:taken #{0} :slots 1 :queue-timeout-ms 10 :poll-ms 5 :result {:exit 0}})))))
  (testing "a queue timeout of 0 still admits a run that finds a slot at once"
    (is (true? (:ok (:r (run-with ["x"] {:slots 1 :queue-timeout-ms 0
                                         :result {:exit 0 :output "" :timed-out? false}}))))))
  (testing "the gate holding the run also counts against the queue timeout"
    (is (= {:r     {:ok false :reason :queue-timeout :waited-ms 30 :slots 1}
            :log   []
            :calls []
            :slept [15 15]}
           (run-with ["x"] {:slots 1 :queue-timeout-ms 20 :mem-poll-ms 15 :min-gb 8.0
                            :snaps [{:mem-available-gb 1.0}] :result {:exit 0}})))))

(defn- registry-view
  "The heavy-wait entry of `agent` without its wall-clock :since."
  [agent]
  (some-> (get (hw/registry) agent) (dissoc :since)))

(deftest golden-what-a-run-records-in-heavy-wait
  (let [agent "ling-golden-rec" reports (atom []) seen (atom [])
        taken (atom #{0}) {:keys [now-ms sleep-ms]} (clock)
        sleep (fn [ms] (swap! seen conj (registry-view agent)) (sleep-ms ms)
                (when (= 2 (count @seen)) (reset! taken #{})))
        launcher (stub-launcher (atom []) (fn [_ _] (swap! seen conj (registry-view agent))
                                            {:exit 0 :output "" :timed-out? false}))]
    (hw/set-reporter! (fn [a e] (swap! reports conj [a (some-> e (dissoc :since))])))
    (try
      (let [r (hs/run! ["go" "test"] {:lock (stub-lock taken (atom [])) :launcher launcher
                                      :slots 1 :min-gb 8.0 :agent agent
                                      :cpu-controller-fn (constantly true)
                                      :snapshot-fn (seq-fn [{:mem-available-gb 5.0} nil])
                                      :now-ms now-ms :sleep-ms sleep :poll-ms 5 :mem-poll-ms 15})
            queued-mem {:reason :mem-low :mem-available-gb 5.0 :min-gb 8.0 :slots 1 :cmd "go test"
                        :agent agent :state :queued :source :tool}
            queued-slot {:reason :no-slot :mem-available-gb 5.0 :min-gb 8.0 :slots 1 :cmd "go test"
                         :agent agent :state :queued :source :tool}
            running {:slot 0 :mem-available-gb 5.0 :min-gb 8.0 :slots 1 :cmd "go test"
                     :agent agent :state :running :source :tool}]
        (testing "queued with the gate's facts, queued for a slot, running with the slot;
                  facts of an earlier mem-low wait stay on later entries"
          (is (= [queued-mem queued-slot running] @seen)))
        (testing "each mark is reported with the entry it left"
          (is (= [[agent queued-mem] [agent queued-slot] [agent running]] @reports)))
        (testing "cleared at the end"
          (is (nil? (get (hw/registry) agent))))
        (is (= {:ok true :exit 0 :output "" :timed-out? false :slot 0 :slots 1 :waited-ms 20} r)))
      (finally (hw/set-reporter! nil)))))

(deftest golden-no-agent-records-nothing
  (let [before (hw/registry) reports (atom [])]
    (hw/set-reporter! (fn [a e] (swap! reports conj [a e])))
    (try
      (run-with ["x"] {:taken #{0} :slots 1 :queue-timeout-ms 4 :poll-ms 5 :result {:exit 0}})
      (is (= before (hw/registry)))
      (is (= [] @reports))
      (finally (hw/set-reporter! nil)))))

(deftest golden-a-launch-that-throws
  (testing "the throw reaches the caller; the slot is released and the wait cleared first"
    (let [agent "ling-golden-throw" taken (atom #{}) log (atom []) {:keys [now-ms sleep-ms]} (clock)
          thrown (try (hs/run! ["x"] {:lock (stub-lock taken log) :slots 1 :agent agent
                                      :launcher (stub-launcher (atom []) (fn [_ _] (throw (ex-info "boom" {:k 1}))))
                                      :snapshot-fn (constantly nil) :now-ms now-ms :sleep-ms sleep-ms})
                      nil
                      (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)]))]
      (is (= ["boom" {:k 1}] thrown))
      (is (= [[:acquire 0] [:release 0]] @log))
      (is (= #{} @taken))
      (is (nil? (get (hw/registry) agent))))))

(defn- verb
  "`ss heavy` through `tool/handle-ss` with the real `hs/run!` over a stub
   lock (`taken` held elsewhere) and a stub launcher answering `result`.
   -> {:answer the MCP answer :body its JSON :calls launches :opts run! opts}."
  [params {:keys [taken result no-expand?] :or {taken #{} no-expand? true}}]
  (let [calls (atom []) seen (atom nil) {:keys [now-ms sleep-ms]} (clock)
        port {:heavy-no-expand? (constantly no-expand?)
              :heavy-run (fn [argv opts]
                           (reset! seen opts)
                           (hs/run! argv (assoc opts
                                                :lock (stub-lock (atom taken) (atom []))
                                                :launcher (stub-launcher calls result)
                                                :cpu-controller-fn (constantly true)
                                                :snapshot-fn (constantly nil)
                                                :now-ms now-ms :sleep-ms sleep-ms :poll-ms 1000)))}
        answer (tool/handle-ss port params)]
    {:answer answer :body (body answer) :calls @calls :opts @seen}))

(deftest golden-verb-admitted-and-ran
  (let [{:keys [answer body calls opts]}
        (verb {:command "ss heavy" :cmd "make test" :mem " 6G " :cwd "/w" :run_timeout_s "60"
               :queue_timeout_s 0 :agent_id "ling-explicit" :_caller_id "ling-caller"}
              {:result {:exit 0 :output "ok" :timed-out? false}})]
    (testing "the answer is MCP text, keywords named, no note when the flag is known"
      (is (= {:type "text"} (select-keys answer [:type])))
      (is (not (contains? answer :isError)))
      (is (= {"ok" true "exit" 0 "output" "ok" "timed-out?" false "slot" 0
              "slots" (:slots (hs/configured)) "waited-ms" 0}
             body)))
    (testing "what the verb hands run!: mem trimmed, seconds as ms, a non-positive queue timeout dropped,
              agent_id over the caller id, the flag from the probe, slots and min-gb from the env"
      (is (= {:slots (:slots (hs/configured)) :min-gb (:min-gb (hs/configured)) :mem "6G" :cwd "/w"
              :timeout-ms 60000 :queue-timeout-ms nil :agent "ling-caller" :no-expand? true}
             opts)))
    (testing "the argv"
      (is (= [[["systemd-run" "--user" "--scope" "--quiet" "--expand-environment=no" "-p" "MemoryMax=6G"
                "-p" "MemorySwapMax=0" "-p" "CPUWeight=20" "-p" "CPUQuota=400%" "bash" "-c" "make test"]
               {:cwd "/w" :timeout-ms 60000}]]
             calls)))))

(deftest golden-verb-defaults
  (let [{:keys [opts]} (verb {:command "heavy" :cmd ["a" "b"] :_caller_id " ling-c "}
                             {:result {:exit 0 :output "" :timed-out? false}})]
    (is (= {:slots (:slots (hs/configured)) :min-gb (:min-gb (hs/configured)) :mem (:mem (hs/configured))
            :cwd nil :timeout-ms nil :queue-timeout-ms nil :agent "ling-c" :no-expand? true}
           opts)))
  (testing "string keys are read as keywords"
    (let [{:keys [opts]} (verb {"command" "ss heavy" "cmd" "x" "mem" "1G" "run_timeout_s" 2}
                               {:result {:exit 0 :output "" :timed-out? false}})]
      (is (= {:mem "1G" :timeout-ms 2000} (select-keys opts [:mem :timeout-ms]))))))

(deftest golden-verb-failure-answers
  (testing "a non-zero exit is an MCP error carrying the whole run answer"
    (let [{:keys [answer body]} (verb {:command "ss heavy" :cmd "false"}
                                      {:result {:exit 1 :output "no" :timed-out? false}})]
      (is (true? (:isError answer)))
      (is (= {"ok" false "exit" 1 "output" "no" "timed-out?" false "slot" 0
              "slots" (:slots (hs/configured)) "waited-ms" 0}
             body))))
  (testing "a timeout is an MCP error"
    (let [{:keys [answer body]} (verb {:command "ss heavy" :cmd "sleep 9"}
                                      {:result {:exit -1 :output "" :timed-out? true}})]
      (is (true? (:isError answer)))
      (is (= {"ok" false "exit" -1 "timed-out?" true} (select-keys body ["ok" "exit" "timed-out?"])))))
  (testing "a queue timeout is an MCP error with the reason named"
    (let [taken (set (range (:slots (hs/configured))))
          {:keys [answer body calls]} (verb {:command "ss heavy" :cmd "x" :queue_timeout_s 1}
                                            {:taken taken :result {:exit 0}})]
      (is (true? (:isError answer)))
      (is (= {"ok" false "reason" "queue-timeout" "waited-ms" 2000 "slots" (:slots (hs/configured))} body))
      (is (= [] calls))))
  (testing "an old systemd-run: the run goes without the flag and the answer carries the note, ok or not"
    (let [{:keys [body calls]} (verb {:command "ss heavy" :cmd "x" :mem "2G"}
                                     {:no-expand? false :result {:exit 0 :output "" :timed-out? false}})]
      (is (= {"id" "expand-environment-unsupported" "line" (:line hs/expand-note)} (get body "note")))
      (is (= (hs/scope-argv ["bash" "-c" "x"] {:mem "2G"}) (ffirst calls))))
    (let [{:keys [answer body]} (verb {:command "ss heavy" :cmd "x"}
                                      {:no-expand? false :result {:exit 2 :output "" :timed-out? false}})]
      (is (true? (:isError answer)))
      (is (= "expand-environment-unsupported" (get-in body ["note" "id"])))))
  (testing "a launch that throws (systemd-run missing: ProcessBuilder.start throws IOException)
            is answered by the verb's guard as an MCP error with the message"
    (let [{:keys [answer body]} (verb {:command "ss heavy" :cmd "x"}
                                      {:result (fn [_ _] (throw (java.io.IOException.
                                                                 "Cannot run program \"systemd-run\": error=2, No such file or directory")))})]
      (is (true? (:isError answer)))
      (is (= {"error" "Cannot run program \"systemd-run\": error=2, No such file or directory"} body)))))

(deftest golden-verb-status-without-cmd
  (let [seen (atom nil)
        port {:heavy-status (fn [opts] (reset! seen opts)
                              {:slots 2 :held [0] :free 1 :gate {:reason :mem-low :mem-available-gb 1.0 :min-gb 8.0}
                               :waiting [{:agent "a" :state :queued}]})}
        answer (tool/handle-ss port {:command "ss heavy" :cmd "  "})]
    (is (= {:slots (:slots (hs/configured)) :min-gb (:min-gb (hs/configured))} @seen))
    (is (not (contains? answer :isError)))
    (is (= {"slots" 2 "held" [0] "free" 1 "gate" {"reason" "mem-low" "mem-available-gb" 1.0 "min-gb" 8.0}
            "waiting" [{"agent" "a" "state" "queued"}]}
           (body answer)))))

(defn- launch [argv opts] (hs/launch! (hs/process-launcher) argv opts))

(defn- proc-state
  "The state letter of `pid` from /proc/<pid>/stat (R S D Z X ...), nil when
   there is no such entry (gone, or no procfs on this host)."
  [pid]
  (try
    (let [s (String. (java.nio.file.Files/readAllBytes
                      (java.nio.file.Path/of (str "/proc/" pid "/stat") (make-array String 0))))]
      ;; the command name sits in parentheses and may hold spaces: read after the last ')'
      (first (str/split (str/triml (subs s (inc (str/last-index-of s ")")))) #"\s+")))
    (catch java.io.IOException _ nil)))

(defn- still-running?
  "True while `pid` names a process that has not terminated. A zombie (state
   Z or X) has terminated: it only waits for its parent to reap it, and a
   container whose init never reaps keeps a killed orphan a zombie for good,
   while ProcessHandle.isAlive still answers true for it."
  [pid]
  (and (hw/pid-alive? pid) (not (#{"Z" "X"} (proc-state pid)))))

(defn- stops-running-within?
  "Polls `pid` until it no longer runs; false when it still runs after `ms`."
  [pid ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (cond (not (still-running? pid)) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 50) (recur))))))

(deftest golden-process-launcher-contract
  (testing "exit code and output, stderr merged into stdout, stdin is /dev/null, cwd honoured"
    (is (= {:exit 3 :timed-out? false :output "out\nerr\n/\n0\n"}
           (launch ["sh" "-c" "echo out; echo err >&2; pwd; wc -c; exit 3"] {:cwd "/" :timeout-ms 10000}))))
  (testing "no timeout waits to the end"
    (is (= {:exit 0 :timed-out? false :output ""} (launch ["true"] {}))))
  (testing "output past max-output-chars keeps its tail and says how much was cut"
    (let [n (+ hs/max-output-chars 5)
          {:keys [output exit]} (launch ["sh" "-c" (str "head -c " n " /dev/zero | tr '\\0' a")] {:timeout-ms 10000})]
      (is (= 0 exit))
      (is (= (str "...[5 chars cut]\n" (apply str (repeat hs/max-output-chars "a"))) output))))
  (testing "a timeout answers exit -1, timed-out?, and kills the child tree"
    (let [pidfile (str (System/getProperty "java.io.tmpdir") "/hs-golden-" (System/nanoTime))
          r (launch ["sh" "-c" (str "sleep 30 & echo $! > " pidfile "; echo started; wait")] {:timeout-ms 700})
          pid (parse-long (str/trim (slurp pidfile)))]
      (io/delete-file pidfile true)
      (is (= {:exit -1 :timed-out? true} (select-keys r [:exit :timed-out?])))
      (is (str/includes? (:output r) "started"))
      (is (stops-running-within? pid 5000)
          "the grandchild is gone too (gone, or a killed zombie no init reaps)")))
  (testing "a program that does not exist throws IOException out of launch!"
    (is (thrown? java.io.IOException (launch ["/nonexistent/systemd-run-golden"] {})))))

(deftest golden-flock-slot-lock-contract
  (let [dir (str (doto (io/file (System/getProperty "java.io.tmpdir") (str "hs-lock-" (System/nanoTime))) .mkdirs))
        a (hs/flock-slot-lock dir) b (hs/flock-slot-lock dir)]
    (try
      (let [h (hs/try-acquire! a 0)]
        (is (instance? Process h) "a held slot's handle is the flock process")
        (is (nil? (hs/try-acquire! b 0)) "a second holder is refused")
        (let [h1 (hs/try-acquire! b 1)]
          (is (some? h1) "another slot is free")
          (hs/release! b h1))
        (hs/release! a h)
        (Thread/sleep 200)
        (let [h2 (hs/try-acquire! b 0)]
          (is (some? h2) "released slots can be taken again")
          (hs/release! b h2))
        (is (nil? (hs/release! a :not-a-process)) "release of a foreign handle is a no-op"))
      (finally (doseq [f (.listFiles (io/file dir))] (.delete ^java.io.File f)) (.delete (io/file dir))))))

(deftest golden-a-memory-hog-in-the-scope-is-killed-as-exit-137
  (testing "the real argv and launcher: a scope at 32M kills an awk that grows a string without bound"
    (if-not (and (probe/expand-option-known? probe/default-expand-option)
                 (probe/scope-capable? probe/default-capability))
      (do (println "memory kill golden skipped: no systemd user scope with --expand-environment=no here")
          (is (some #{"MemoryMax=32M"} (hs/scope-argv ["awk"] {:mem "32M"}))
              "skipped (counted): the scope argv still carries the memory limit"))
      (let [argv (hs/scope-argv ["awk" "BEGIN{s=\"a\"; while(1) s=s s}"] {:mem "32M" :no-expand? true})
            r    (launch argv {:timeout-ms 60000})]
        (is (= {:exit 137 :timed-out? false} (select-keys r [:exit :timed-out?])) (pr-str r))))))
