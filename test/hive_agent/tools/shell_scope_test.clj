(ns hive-agent.tools.shell-scope-test
  "A ling's shell child runs in its own memory-limited scope. The argv
   decision, the capability cache and the run's mapping are fed as data and
   fake ports (counting probe, launcher and systemctl); nothing here
   allocates memory. One harmless command runs on this host through the real
   path. No with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-agent.sixth-sense.heavy-slot :as heavy-slot]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.shell-scope :as ss]
            [hive-agent.loop.stall-probe :as stall-probe])
  (:import [java.io IOException]))

(def ^:private host {:linux? true :scope-capable? true :unit "hive-ling-sh-t1"})

;; =============================================================================
;; The pure argv decision
;; =============================================================================

(deftest a-command-runs-in-its-own-memory-scope
  (let [{:keys [argv scope]} (ss/shell-argv "go test ./..." nil host)]
    (is (= ["systemd-run" "--user" "--scope" "--quiet" "--expand-environment=no"
            "--unit=hive-ling-sh-t1"
            "-p" "MemoryMax=8G" "-p" "MemorySwapMax=0" "-p" "CPUWeight=20"
            "bash" "-c" "go test ./..."]
           argv))
    (is (= {:scoped? true :memory-max "8G" :unit "hive-ling-sh-t1"} scope))
    (testing "no CPU quota: an ordinary command is not throttled like a heavy run"
      (is (not-any? #(str/starts-with? % "CPUQuota") argv)))))

(deftest the-limit-comes-from-config
  (is (some #{"MemoryMax=3G"} (:argv (ss/shell-argv "true" {:memory-max "3G"} host))))
  (is (= "8G" ss/default-memory-max (ss/memory-max {}) (ss/memory-max {:memory-max " "}))))

(deftest unscoped-when-the-host-cannot-or-config-says-no
  (doseq [[config facts reason]
          [[nil (assoc host :scope-capable? false) :shell-scope/unavailable]
           [nil (dissoc host :scope-capable?) :shell-scope/unavailable]
           [nil (assoc host :linux? false) :shell-scope/not-linux]
           [{:enabled? false} host :shell-scope/disabled]]]
    (is (= {:argv ["bash" "-c" "echo ok"] :scope {:scoped? false :reason reason}}
           (ss/shell-argv "echo ok" config facts)))))

(deftest heavy-slot-keeps-its-argv
  (is (= ["systemd-run" "--user" "--scope" "--quiet" "-p" "MemoryMax=4G" "-p" "MemorySwapMax=0"
          "-p" "CPUWeight=20" "-p" "CPUQuota=400%" "x"]
         (heavy-slot/scope-argv ["x"] {}))))

(deftest the-cpu-weight-comes-from-config
  (is (some #{"CPUWeight=20"} (:argv (ss/shell-argv "true" {} host))))
  (is (some #{"CPUWeight=70"} (:argv (ss/shell-argv "true" {:cpu-weight 70} host))))
  (testing "a user slice without the cpu controller runs as before, with a note"
    (let [{:keys [argv scope]} (ss/shell-argv "true" {} (assoc host :cpu-controller? false))]
      (is (= ["systemd-run" "--user" "--scope" "--quiet" "--expand-environment=no"
              "--unit=hive-ling-sh-t1" "-p" "MemoryMax=8G" "-p" "MemorySwapMax=0"
              "bash" "-c" "true"]
             argv))
      (is (= {:scoped? true :memory-max "8G" :unit "hive-ling-sh-t1" :note heavy-slot/cpu-weight-note}
             scope)))))

(deftest a-memory-kill-answers-with-a-keyword-reason
  (let [scope {:scoped? true :memory-max "8G" :unit "u"}
        a (ss/shell-answer {:stdout "partial" :exit-code 137 :scope scope :scope-result "oom-kill"})]
    (is (= :shell/memory-limit (:reason a)))
    (is (= "8G" (:memory-max a)))
    (is (str/includes? (:hint a) "ss heavy"))
    (is (str/starts-with? (:error a) ":shell/memory-limit"))
    (is (not (contains? a :scope-result))))
  (testing "a plain failure, or a kill the scope does not call oom, stays an exit code"
    (let [scope {:scoped? true :memory-max "8G"}]
      (is (nil? (:reason (ss/shell-answer {:exit-code 137 :scope scope :scope-result "signal"}))))
      (is (nil? (:reason (ss/shell-answer {:exit-code 1 :scope scope :scope-result "oom-kill"}))))
      (is (nil? (:reason (ss/shell-answer {:exit-code 137 :scope {:scoped? false :reason :shell-scope/disabled}
                                           :scope-result "oom-kill"})))))))

;; =============================================================================
;; The capability cache
;; =============================================================================

(deftest a-cached-answer-expires-by-its-own-ttl
  (is (true? (ss/cached-answer {:value true :at 0} (dec ss/yes-ttl-ms))))
  (is (nil? (ss/cached-answer {:value true :at 0} ss/yes-ttl-ms)))
  (is (false? (ss/cached-answer {:value false :at 0} (dec ss/no-ttl-ms))))
  (is (nil? (ss/cached-answer {:value false :at 0} ss/no-ttl-ms)))
  (is (nil? (ss/cached-answer nil 0))))

(defn- counting-holder [answer now]
  (let [probes (atom 0)]
    [probes (ss/capability-holder (fn [] (swap! probes inc) answer) (fn [] @now))]))

(deftest the-probe-runs-once-for-many-commands
  (let [now (atom 1000)
        [probes holder] (counting-holder true now)]
    (dotimes [_ 20] (is (true? (ss/scope-capable? holder))))
    (is (= 1 @probes))
    (testing "a stale answer is probed again, once"
      (reset! now (+ 1000 ss/yes-ttl-ms))
      (dotimes [_ 5] (ss/scope-capable? holder))
      (is (= 2 @probes)))
    (testing "forgetting makes the next command probe"
      (ss/forget-capability! holder)
      (ss/scope-capable? holder)
      (is (= 3 @probes)))))

(deftest a-throwing-probe-counts-as-no
  (is (false? (ss/scope-capable? (ss/capability-holder #(throw (ex-info "x" {})) (constantly 0))))))

;; =============================================================================
;; execute over fake ports
;; =============================================================================

(defn- fake-ports
  "Ports whose launcher answers `run` (or throws it) and counts every call.
   `capable?` is the probe's answer, or a vector of successive answers (the
   last one repeats)."
  [{:keys [capable? run config] :or {capable? true}}]
  (let [launched (atom []) systemctl (atom []) probes (atom 0) forgets (atom 0)
        answers  (if (vector? capable?) capable? [capable?])]
    {:launched launched :systemctl systemctl :probes probes :forgets forgets
     :ports {:config       config
             :linux?       true
             :unit         "hive-ling-sh-fake"
             :capability   (fn [] (let [i (dec (swap! probes inc))]
                                    (nth answers (min i (dec (count answers))))))
             :forget!      (fn [] (swap! forgets inc) nil)
             :launch       (fn [argv] (swap! launched conj argv)
                             (if (instance? Throwable run) (throw run) run))
             :scope-result (fn [unit] (swap! systemctl conj unit) "oom-kill")}}))

(deftest probe-no-runs-the-command-plain-with-its-own-result
  (let [{:keys [launched ports]} (fake-ports {:capable? false :run {:stdout "hi" :exit-code 3}})
        a (ss/execute "echo hi" ports)]
    (is (= [["bash" "-c" "echo hi"]] @launched))
    (is (= {:stdout "hi" :exit-code 3 :scope {:scoped? false :reason :shell-scope/unavailable}} a))))

(deftest probe-yes-runs-the-command-scoped-once
  (let [{:keys [launched probes forgets ports]} (fake-ports {:run {:stdout "ok\n" :exit-code 0}})
        a (ss/execute "echo ok" ports)]
    (is (= 1 (count @launched)))
    (is (= "systemd-run" (ffirst @launched)))
    (is (= "ok\n" (:stdout a)))
    (is (:scoped? (:scope a)))
    (testing "a scoped exit 0 triggers no extra probe"
      (is (= 1 @probes))
      (is (= 0 @forgets)))))

(deftest output-that-looks-like-systemd-failing-is-run-once
  (doseq [text ["Failed to start transient scope unit: Unit x.scope already exists."
                "Failed to connect to user scope bus via local transport: No such file or directory"
                "Failed to connect to bus: No medium found"]]
    (let [{:keys [launched ports]} (fake-ports {:run {:stdout text :exit-code 1}})
          a (ss/execute "systemd-run --user --scope true" ports)]
      (is (= 1 (count @launched)) text)
      (is (nil? (:reason a)))
      (is (= {:stdout text :exit-code 1} (select-keys a [:stdout :exit-code]))))))

(deftest a-scoped-exit-1-with-the-bus-gone-is-a-launch-failure
  (let [{:keys [launched probes forgets ports]}
        (fake-ports {:capable? [true false] :run {:stdout "" :exit-code 1}})
        a (ss/execute "make test" ports)]
    (is (= 1 (count @launched)) "the command is never run twice")
    (is (= 2 @probes))
    (is (= 1 @forgets))
    (is (= :shell-scope/launch-failed (:reason a)))
    (is (= {:scoped? true :reason :shell-scope/launch-failed}
           (select-keys (:scope a) [:scoped? :reason])))
    (is (= ss/launch-failed-hint (:hint a)))
    (is (= 1 (:exit-code a)))
    (testing "the next command runs plain"
      (ss/execute "echo next" ports)
      (is (= ["bash" "-c" "echo next"] (last @launched))))))

(deftest a-scoped-exit-1-with-the-bus-still-there-is-the-commands-own
  (let [{:keys [launched probes forgets ports]}
        (fake-ports {:capable? true :run {:stdout "FAIL" :exit-code 1}})
        a (ss/execute "grep x missing" ports)]
    (is (= 1 (count @launched)))
    (is (= 2 @probes) "exactly one extra probe")
    (is (= 1 @forgets))
    (is (nil? (:reason a)))
    (is (= {:stdout "FAIL" :exit-code 1}
           (select-keys a [:stdout :exit-code :reason :hint :error])))
    (is (nil? (:reason (:scope a))))))

(deftest a-failed-scoped-launch-is-not-rerun-and-forgets-the-capability
  (let [{:keys [launched forgets ports]} (fake-ports {:run (IOException. "Cannot run program \"systemd-run\"")})
        a (ss/execute "make" ports)]
    (is (= 1 (count @launched)))
    (is (= 1 @forgets))
    (is (= :shell-scope/launch-failed (:reason a)))
    (is (str/starts-with? (:error a) ":shell-scope/launch-failed"))))

(deftest systemd-is-asked-about-the-scope-only-after-a-kill
  (testing "exit 1 from a normal command: no systemctl call"
    (let [{:keys [systemctl ports]} (fake-ports {:run {:stdout "" :exit-code 1}})]
      (ss/execute "grep nope /dev/null" ports)
      (is (= [] @systemctl))))
  (testing "a timeout's -1 is not a kill"
    (let [{:keys [systemctl ports]} (fake-ports {:run {:stdout "" :exit-code -1 :error "Timed out"}})]
      (is (nil? (:reason (ss/execute "sleep 9" ports))))
      (is (= [] @systemctl))))
  (testing "exit 137: one systemctl call, and an oom-kill maps to the keyword"
    (let [{:keys [systemctl ports]} (fake-ports {:run {:stdout "" :exit-code 137}})
          a (ss/execute "./big-test" ports)]
      (is (= ["hive-ling-sh-fake"] @systemctl))
      (is (= :shell/memory-limit (:reason a))))))

(deftest a-cpu-weight-out-of-range-is-refused-and-nothing-runs
  (doseq [w [0 10001 "20"]]
    (let [{:keys [launched ports]} (fake-ports {:config {:cpu-weight w} :run {:stdout "" :exit-code 0}})
          a (ss/execute "true" ports)]
      (is (= [] @launched) (pr-str w))
      (is (= :shell-scope/invalid-cpu-weight (:reason a)))
      (is (= -1 (:exit-code a)))
      (is (str/includes? (str (:error a)) "1 to 10000"))))
  (testing "a command that gets no scope has no weight to refuse"
    (let [{:keys [launched ports]} (fake-ports {:config {:enabled? false :cpu-weight 0}
                                                :run {:stdout "" :exit-code 0}})]
      (ss/execute "true" ports)
      (is (= [["bash" "-c" "true"]] @launched)))))

(deftest execute-hands-the-controller-fact-to-the-argv
  (let [{:keys [launched ports]} (fake-ports {:run {:stdout "" :exit-code 0}})
        a (ss/execute "true" (assoc ports :cpu-controller? false))]
    (is (not-any? #(str/starts-with? % "CPUWeight") (first @launched)))
    (is (= heavy-slot/cpu-weight-note (get-in a [:scope :note])))))

(deftest disabled-scoping-never-probes
  (let [{:keys [probes launched ports]} (fake-ports {:config {:enabled? false}
                                                     :run {:stdout "" :exit-code 0}})]
    (ss/execute "true" ports)
    (is (= 0 @probes))
    (is (= [["bash" "-c" "true"]] @launched))))

;; =============================================================================
;; The real path, harmless commands only
;; =============================================================================

(deftest a-harmless-command-runs-through-the-real-path
  (let [r (#'bridge/native-bash bridge/empty-context {:command "echo ok"})]
    (is (= "ok\n" (:stdout r)))
    (is (= 0 (:exit-code r)))
    (is (boolean? (get-in r [:scope :scoped?])) (pr-str r))
    (println "shell-scope on this host:" (pr-str (:scope r))))
  (let [r (#'bridge/native-bash bridge/empty-context {:command "true"})]
    (is (= 0 (:exit-code r)))
    (is (= "" (:stdout r)))))

(deftest shell-variables-reach-bash-unexpanded
  (testing "systemd-run 254+ expands $VAR in its argv unless told not to; the
            command's own variables must be bash's to expand"
    (let [r (#'bridge/native-bash bridge/empty-context
                                  {:command "x=inner; echo \"[$x]\"; echo \"pid=$$\""})]
      (is (= 0 (:exit-code r)) (pr-str r))
      (is (str/includes? (:stdout r) "[inner]") (pr-str r))
      (is (re-find #"pid=\d+" (:stdout r)) (pr-str r)))))

(deftest a-scoped-command-is-named-to-the-stall-probe-while-it-runs
  (testing "staging's stall probe and the shell scope compose: the pid the
            probe registers is the user's shell itself, scoped or plain,
            because systemd-run --scope execs the command in place"
    (let [agent   "shell-scope-test-stall-probe"
          command "echo $$; sleep 1"
          ctx     (assoc bridge/empty-context :agent-id agent)
          f       (future (#'bridge/native-bash ctx {:command command}))
          entry   (loop [n 0]
                    (or (:pids (stall-probe/registered agent))
                        (when (< n 100) (Thread/sleep 20) (recur (inc n)))))
          r       @f
          [pid info] (first entry)]
      (is (= 0 (:exit-code r)) (pr-str r))
      (is (= 1 (count entry)) "one process registered")
      (is (= {:tool "bash" :command command} info) "registered with its command")
      (is (some #{(str pid)} (re-seq #"\d+" (str (:stdout r))))
          (str "the registered pid is the shell's own $$; stdout: " (pr-str (:stdout r))))
      (is (nil? (stall-probe/registered agent)) "unregistered when it ends"))))
