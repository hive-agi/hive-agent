(ns hive-agent.tools.bridge-timeout-test
  "A tool call's own timeout_ms decides how long the bridge waits for it
   (friction hypothesis), and a call the bridge gives
   up on says what it was given, how long it waited, and whether it had
   started.

   The class contract: every lost-call answer of a batch carries the requested
   timeout, the elapsed wall time, a started? fact and a next step.

   Stubs only: the native handlers are replaced, nothing is spawned."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.test-catalog :as stub]))

(use-fixtures :each
  (fn [f]
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (try (f) (finally (catalog/uninstall-source!)))))

(def ^:private ctx
  "A context whose gates all pass, with no piggyback drain."
  (assoc bridge/empty-context
         :grant-refusal nil
         :guard-decide (constantly {:verdict :allow})
         :drain-fn (constantly nil)))

(defn- sleeping-bash
  "A stub native bash: sleeps `ms`, then answers stdout. Records that it ran."
  [started]
  (fn [_ctx {:keys [command]}]
    (swap! started conj command)
    (Thread/sleep (long (parse-long (re-find #"\d+" command))))
    {:stdout (str "done " command) :exit-code 0}))

(defn- call [id cmd timeout-ms]
  {:id id :function {:name "bash"
                     :arguments (json/write-str (cond-> {:command cmd}
                                                  timeout-ms (assoc :timeout_ms timeout-ms)))}})

(defmacro ^:private with-stub-bash [started & body]
  `(with-redefs [bridge/native-handlers (assoc @#'bridge/native-handlers
                                              "bash" (sleeping-bash ~started))]
     ~@body))

(deftest a-batch-waits-as-long-as-the-call-asked
  (testing "the batch default (here 300 ms) does not cut a call that asked for 5000 ms"
    (let [started (atom [])]
      (with-stub-bash started
        (let [rs (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 300)
                                            [(call "a" "sleep 800" 5000)
                                             (call "b" "sleep 1" 5000)])]
          (is (= "done sleep 800" (:content (first rs))) (pr-str rs))
          (is (= "done sleep 1" (:content (second rs)))))))))

(defn- grep-call
  "A call to a tool with no implied deadline of its own (stubbed to sleep)."
  [id cmd]
  {:id id :function {:name "grep" :arguments (json/write-str {:command cmd})}})

(deftest a-call-to-a-tool-without-a-deadline-keeps-the-batch-default
  (let [started (atom [])]
    (with-redefs [bridge/native-handlers (assoc @#'bridge/native-handlers
                                                "grep" (sleeping-bash started))]
      (let [rs (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 300)
                                          [(grep-call "a" "sleep 1500")
                                           (grep-call "b" "sleep 1")])]
        (is (str/starts-with? (:content (first rs)) "Error:"))
        (is (= "done sleep 1" (:content (second rs))))))))

(deftest a-bash-call-without-timeout-ms-gets-bash's-own-default-in-a-batch
  (testing "review A1: alone, bash runs to its 120000 ms default; in a batch it
            must not be cut at the batch default instead"
    (let [started (atom [])]
      (with-stub-bash started
        (let [rs (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 300)
                                            [(call "a" "sleep 800" nil)
                                             (call "b" "sleep 1" nil)])]
          (is (= "done sleep 800" (:content (first rs))) (pr-str rs))
          (is (= "done sleep 1" (:content (second rs)))))))
    (is (= (+ 120000 2000) (#'bridge/call-wait-ms (call "a" "x" nil) 60000)))))

(deftest a-model-chosen-timeout-ms-is-clamped-and-never-fails-the-batch
  (testing "review A2: an hour-long timeout_ms waits at most the host cap"
    (is (= (+ 900000 2000) (#'bridge/call-wait-ms (call "a" "x" 3600000) 60000))))
  (testing "review A3: a timeout_ms too large for a long saturates instead of throwing"
    (doseq [t [1e20 (bigint 1e30) "100000000000000000000000"]]
      (is (= (+ 900000 2000) (#'bridge/call-wait-ms (call "a" "x" t) 60000)) (pr-str t))))
  (testing "junk or non-positive timeout_ms falls back to the tool's default"
    (doseq [t ["soon" -5 0]]
      (is (= (+ 120000 2000) (#'bridge/call-wait-ms (call "a" "x" t) 60000)) (pr-str t))))
  (testing "a batch carrying such a call still answers every call"
    (let [started (atom [])]
      (with-stub-bash started
        (let [rs (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 300)
                                            [(call "a" "sleep 1" 1e20)
                                             (call "b" "sleep 1" nil)])]
          (is (= ["done sleep 1" "done sleep 1"] (mapv :content rs)) (pr-str rs)))))))

(deftest a-lost-call-says-what-it-asked-for-how-long-and-whether-it-started
  (let [started (atom [])]
    (with-stub-bash started
      (let [rs   (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 300)
                                            ;; The stub ignores its deadline, so it
                                            ;; must outlive timeout_ms + grace (2200).
                                            [(call "a" "sleep 3000" 200)
                                             (call "b" "sleep 1" 200)])
            text (:content (first rs))]
        (is (re-find #"requested timeout 200 ms" text) text)
        (is (re-find #"elapsed \d+ ms" text) text)
        (is (re-find #"started\? (true|false)" text) text)
        (is (re-find #"started\? true" text) "the stub had started")))))

;; -----------------------------------------------------------------------------
;; Class contract: every way the batch can lose a call answers with the same
;; actionable facts and a next step, never the bare "produced no result".
;; -----------------------------------------------------------------------------

(def ^:private lost-call-facts
  [#"requested timeout \d+ ms" #"elapsed \d+ ms" #"started\? (true|false)"
   #"(?i)(retry|raise timeout_ms|run it detached)"])

(deftest every-lost-call-answer-carries-cause-and-next-step
  (let [started (atom [])]
    (with-redefs [bridge/native-handlers
                  (assoc @#'bridge/native-handlers
                         "bash" (sleeping-bash started)
                         "grep" (fn [_ _] (throw (StackOverflowError.))))]
      (let [rs (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 200)
                                          ;; bash with no timeout_ms now waits for its own
                                          ;; 120000 default, so the lost call names one:
                                          ;; the stub outlives 200 + grace (2200).
                                          [(call "slow" "sleep 3000" 200)
                                           {:id "boom" :function {:name "grep" :arguments "{}"}}
                                           (call "ok" "sleep 1" nil)])]
        (doseq [r (take 2 rs)
                re lost-call-facts]
          (is (re-find re (:content r)) (str (:tool_call_id r) " lacks " re ": " (:content r))))))))

(deftest a-native-bash-timeout-says-what-it-was-given-and-what-happened
  (testing "the real native handler on a 1 s sleep with timeout_ms 200 (a local child, no shared resource)"
    (let [r ((get @#'bridge/native-handlers "bash") ctx {:command "sleep 1" :timeout_ms 200})]
      (is (= -1 (:exit-code r)))
      (doseq [re lost-call-facts]
        (is (re-find re (str (:error r))) (str "lacks " re ": " (:error r)))))))

;; -----------------------------------------------------------------------------
;; BRIDGE-HANG: a shell must never wait on a
;; stdin pipe the JVM holds open, and a run killed mid-call must not leave its
;; process tree behind.
;; -----------------------------------------------------------------------------

(deftest a-command-that-reads-stdin-sees-eof-at-once
  (testing "`cat` with no file reads stdin; with stdin from /dev/null it ends at once"
    (let [t0 (System/currentTimeMillis)
          r  ((get @#'bridge/native-handlers "bash") ctx {:command "cat; echo rc=$?" :timeout_ms 10000})]
      (is (= 0 (:exit-code r)) (pr-str r))
      (is (= "rc=0" (str/trim (:stdout r))) (pr-str r))
      (is (< (- (System/currentTimeMillis) t0) 5000) "it did not wait for the deadline"))))

(defn- zombie?
  "True when /proc says `pid` has exited and waits to be reaped (state Z).
   Read with Files/readAllBytes, never `slurp`: slurp calls
   FileInputStream.available, which fails with EINVAL on procfs files on the
   CI runner (run 62897), and a failed read made the zombie look alive."
  [pid]
  (let [stat (try (String. (java.nio.file.Files/readAllBytes
                            (.toPath (java.io.File. (str "/proc/" pid "/stat")))))
                  (catch java.io.IOException _ nil))]
    (boolean (some->> stat (re-find #"\)\s+(\S)") second (= "Z")))))

(defn- alive?
  "A running process. A zombie is dead: ProcessHandle.isAlive answers true for
   it, and in a container whose PID 1 never reaps orphans (the CI runner's is
   `sleep`), a killed child of a killed shell stays a zombie for good."
  [pid]
  (let [h (java.lang.ProcessHandle/of (long pid))]
    (and (.isPresent h) (.isAlive ^java.lang.ProcessHandle (.get h)) (not (zombie? pid)))))

(deftest an-interrupted-call-kills-its-process-tree
  (testing "cancelling the calling thread mid-wait kills the shell and its children"
    (let [pid-file (java.io.File/createTempFile "bridge-hang" ".pid")
          path     (.getAbsolutePath pid-file)
          call     (future ((get @#'bridge/native-handlers "bash") ctx
                            {:command (str "sleep 30 & echo $! > " path "; wait")
                             :timeout_ms 60000}))
          child    (loop [n 0]
                     (let [s (str/trim (slurp path))]
                       (cond (seq s)  (parse-long s)
                             (< n 100) (do (Thread/sleep 50) (recur (inc n)))
                             :else    nil)))]
      (try
        (is child "the shell started its child")
        (is (alive? child))
        (future-cancel call)
        (is (loop [n 0]
              (cond (not (alive? child)) true
                    (< n 40) (do (Thread/sleep 50) (recur (inc n)))
                    :else false))
            "the child died with the interrupted call")
        (finally
          (when (and child (alive? child))
            (.destroyForcibly ^java.lang.ProcessHandle (.get (java.lang.ProcessHandle/of (long child)))))
          (.delete pid-file))))))

;; -----------------------------------------------------------------------------
;; BRIDGE-HANG (frictions):
;; a LONE tool call used to run on the run thread with no deadline at all, so
;; one tool that never answered (a stuck nREPL eval, a delegated hive-mcp call,
;; a guard decide) held the turn until the coordinator killed the ling. Every
;; call is now waited on with a deadline, a lone one included.
;; -----------------------------------------------------------------------------

(defn- never-answers
  "A stub tool that blocks until `release` is delivered (never, in the test
   body) and records whether it was interrupted."
  [release interrupted]
  (fn [_ctx _args]
    (try @release
         (catch InterruptedException _
           (deliver interrupted true)
           (throw (InterruptedException.))))
    {:content "late"}))

(deftest a-lone-tool-call-that-never-answers-times-out-with-a-visible-error
  (let [release     (promise)
        interrupted (promise)]
    (try
      (with-redefs [bridge/native-handlers (assoc @#'bridge/native-handlers
                                                  "grep" (never-answers release interrupted))]
        (let [t0   (System/currentTimeMillis)
              rs   (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 300)
                                              [{:id "only" :function {:name "grep" :arguments "{}"}}])
              ms   (- (System/currentTimeMillis) t0)
              text (:content (first rs))]
          (is (= 1 (count rs)))
          (is (= "only" (:tool_call_id (first rs))))
          (is (< ms 5000) (str "the turn was released, after " ms " ms"))
          (is (str/starts-with? text "Error: tool 'grep' timed out") text)
          (is (re-find #"started\? true" text) text)
          (is (true? (deref interrupted 2000 false)) "the hung call was cancelled")))
      (finally (deliver release :done)))))

(deftest a-lone-delegated-call-that-never-answers-times-out
  (let [release (promise)]
    (try
      (let [t0   (System/currentTimeMillis)
            rs   (bridge/execute-tool-calls
                  (assoc ctx :tool-timeout-ms 300
                         :resolve-executor (constantly (fn [_ _] @release {:success true :result "late"})))
                  [{:id "d" :function {:name "memory" :arguments "{\"command\":\"get\"}"}}])
            text (:content (first rs))]
        (is (< (- (System/currentTimeMillis) t0) 5000))
        (is (= "d" (:tool_call_id (first rs))))
        (is (str/starts-with? text "Error: tool 'memory' timed out") text))
      (finally (deliver release :done)))))

(deftest a-lone-call-still-gets-the-wait-it-asked-for
  (testing "a lone call that answers in time is answered normally, not cut at the default"
    (let [started (atom [])]
      (with-stub-bash started
        (let [rs (bridge/execute-tool-calls (assoc ctx :tool-timeout-ms 100)
                                            [(call "a" "sleep 600" 5000)])]
          (is (= "done sleep 600" (:content (first rs))) (pr-str rs))))))
  (testing "with no :tool-timeout-ms a lone call is bounded below the 300 s stall watch"
    (is (< @#'bridge/single-call-timeout-ms 300000))))

(deftest an-interrupted-caller-cancels-the-call-and-is-not-swallowed
  (let [release     (promise)
        interrupted (promise)
        outcome     (promise)]
    (try
      (with-redefs [bridge/native-handlers (assoc @#'bridge/native-handlers
                                                  "grep" (never-answers release interrupted))]
        (let [caller (Thread.
                      (fn []
                        (deliver outcome
                                 (try (bridge/execute-tool-calls
                                       (assoc ctx :tool-timeout-ms 60000)
                                       [{:id "x" :function {:name "grep" :arguments "{}"}}])
                                      (catch InterruptedException _ :interrupted)))))]
          (.start caller)
          (Thread/sleep 200)
          (.interrupt caller)
          (is (= :interrupted (deref outcome 3000 :still-blocked)))
          (is (true? (deref interrupted 2000 false)) "the worker was cancelled too")))
      (finally (deliver release :done)))))
