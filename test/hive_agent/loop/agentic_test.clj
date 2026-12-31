(ns hive-agent.loop.agentic-test
  "Tests for TransparentAgenticLoop (IAgenticLoop implementation).

   Uses mock functions to avoid real OpenRouter calls.
   All tests are nREPL-compatible (clojure.test)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.core.async :as async]
            [hive-contracts.agent.ports :as proto]
            [hive-contracts.agent.session-state :as ss]
            [hive-agent.loop.agentic :as agentic]
            [hive-agent.llm.openrouter :as llm]
            [hive-agent.tools.bridge :as bridge]))

;; =============================================================================
;; Test Helpers
;; =============================================================================

(defn- mock-chat-completion
  "Create a mock chat-completion fn that returns responses from a sequence."
  [responses]
  (let [remaining (atom (vec responses))]
    (fn [_params]
      (let [resp (first @remaining)]
        (swap! remaining #(vec (rest %)))
        (or (if (fn? resp) (resp) resp)
            {:role "assistant" :content "(no more mock responses)" :usage {}})))))

(def ^:dynamic *live-loops*
  "Loops created by `make-loop` inside the current `with-mocks` body."
  nil)

(defn make-loop
  "Create a TransparentAgenticLoop and register it with the enclosing
   `with-mocks`, so the mocks cannot be torn down while it still runs."
  [config]
  (let [l (agentic/make-transparent-loop config)]
    (when *live-loops* (swap! *live-loops* conj l))
    l))

(defn- published-result! [loop]
  ;; Join the actual worker, then check what it published for collectors.
  ;; A missing publication is nil; slow startup is not a test failure.
  @@(:run-future loop)
  (async/poll! (:result-promise loop)))

(defn quiesce!
  "Join started loops before `with-redefs` restores the shared mock vars."
  [loop]
  (when-let [f @(:run-future loop)]
    (when-not (realized? f) (proto/abort! loop))
    @f))

(defmacro with-mocks
  "Rebind chat-completion and execute-tool-calls for testing, and join every
   loop created via `make-loop` before restoring them."
  [{:keys [llm-responses tool-result-fn]} & body]
  `(binding [*live-loops* (atom [])]
     (let [tool-fn# (or ~tool-result-fn (fn [_tc#] "mock-tool-result"))]
       (with-redefs [llm/chat-completion (mock-chat-completion ~llm-responses)
                     bridge/execute-tool-calls
                     (fn [_ctx# tool-calls#]
                       (mapv (fn [tc#]
                               {:role         "tool"
                                :tool_call_id (:id tc#)
                                :content      (tool-fn# tc#)})
                             tool-calls#))]
         (try
           ~@body
           (finally (run! quiesce! @*live-loops*)))))))

;; =============================================================================
;; Protocol Satisfaction
;; =============================================================================

(deftest protocol-satisfaction-test
  (testing "TransparentAgenticLoop satisfies IAgenticLoop"
    (let [loop (make-loop {:task "test"})]
      (is (proto/agentic-loop? loop))
      (is (proto/transparent? loop)
          "transparent? is true — hooks returns static set with :cap/transparent")
      (is (= (ss/agent-session-state :session/idle) (proto/session-state loop))))))

;; =============================================================================
;; Basic Lifecycle
;; =============================================================================

(deftest start-and-collect-simple-test
  (testing "Start loop, collect simple text response"
    (let [entered (promise)
          release (promise)]
      (with-mocks {:llm-responses [(fn []
                                    (deliver entered true)
                                    @release
                                    {:role "assistant" :content "Hello from the loop."
                                     :usage {:prompt_tokens 10 :completion_tokens 5}})]}
        (let [loop (make-loop {:task "Say hello" :max-turns 5})]
          (try
            (proto/start! loop {})
            @entered
            (is (= (ss/agent-session-state :session/running) (proto/session-state loop)))
            (finally (deliver release true)))
          (let [result (published-result! loop)]
            (is (= "Hello from the loop." (:result result)))
            (is (= 1 (:turns result)))
            (is (not (:timeout result)))))))))

;; =============================================================================
;; Multi-turn with Tool Calls
;; =============================================================================

(deftest multi-turn-tool-calls-test
  (testing "Loop handles tool calls then returns text"
    (with-mocks {:llm-responses
                 [{:role       "assistant"
                   :content    ""
                   :tool_calls [{:id       "call_1"
                                 :type     "function"
                                 :function {:name      "read_file"
                                            :arguments "{\"path\":\"/tmp/test.txt\"}"}}]
                   :usage      {:prompt_tokens 20 :completion_tokens 10}}
                  {:role    "assistant"
                   :content "I read the file successfully."
                   :usage   {:prompt_tokens 30 :completion_tokens 15}}]
                 :tool-result-fn (fn [_tc] "file contents here")}
      (let [loop (make-loop {:task "Read a file" :max-turns 5})]
        (proto/start! loop {})
        (let [result (published-result! loop)]
          (is (= "I read the file successfully." (:result result)))
          (is (= 2 (:turns result))))))))

;; =============================================================================
;; Abort
;; =============================================================================

(deftest abort-test
  (testing "Abort stops a running loop"
    (let [entered (promise)
          release (promise)]
      (with-mocks {:llm-responses [{:role "assistant" :content ""
                                    :tool_calls [{:id "c1" :type "function"
                                                  :function {:name "bash" :arguments "{}"}}]
                                    :usage {:prompt_tokens 10 :completion_tokens 5}}]
                   :tool-result-fn (fn [_] (deliver entered true) @release "tool result")}
        (let [loop (make-loop {:task "Loop until aborted" :max-turns 5})]
          (try
            (proto/start! loop {})
            @entered
            (is (= :session/running (:adt/variant (proto/session-state loop))))
            (proto/abort! loop)
            (finally (deliver release true)))
          (is (:aborted? (published-result! loop)))
          (is (= :session/aborted (:adt/variant (proto/session-state loop)))))))))

;; =============================================================================
;; Cost Tracking
;; =============================================================================

(deftest cost-tracking-test
  (testing "Cost accumulates from usage data"
    ;; OpenRouter meter reads :cost from :usage (authoritative USD).
    ;; Must include :cost for meter to produce non-zero total.
    (with-mocks {:llm-responses [{:role    "assistant"
                                  :content "Done."
                                  :usage   {:prompt_tokens 100
                                            :completion_tokens 50
                                            :cost 0.0015}}]}
      (let [loop (make-loop {:task "Track cost" :max-turns 5})]
        (proto/start! loop {})
        (is (= 1 (:turns (published-result! loop))))
        (let [{:keys [total-cost-usd]} (proto/cost loop)]
          (is (number? total-cost-usd))
          (is (pos? total-cost-usd)))))))

;; =============================================================================
;; Transcript
;; =============================================================================

(deftest transcript-test
  (testing "Transcript records messages"
    (with-mocks {:llm-responses [{:role    "assistant"
                                  :content "Recorded in transcript."
                                  :usage   {}}]}
      (let [loop (make-loop {:task "Transcript test" :max-turns 5})]
        (proto/start! loop {})
        (is (= 1 (:turns (published-result! loop))))
        (let [t (proto/transcript loop)]
          (is (vector? t))
          (is (pos? (count t)))
          (is (= "assistant" (:role (first t)))))))))

;; =============================================================================
;; Constraints
;; =============================================================================

(deftest constrain-test
  (testing "Mid-session constraints can be applied"
    (let [loop (make-loop {:task "Constrain test" :max-turns 100})]
      (let [result (proto/constrain! loop {:max-turns 5 :max-cost-usd 0.01})]
        (is (:applied? result))))))

;; =============================================================================
;; Hooks
;; =============================================================================

(deftest hooks-test
  (testing "Transparent loop declares correct hooks"
    (let [loop (make-loop {:task "Hooks test"})]
      (let [h (proto/hooks loop)]
        (is (set? h))
        (is (contains? h :cap/transparent))
        (is (not (contains? h :cap/opaque)))))))

;; =============================================================================
;; Timeout
;; =============================================================================

(deftest collect-timeout-test
  (testing "collect-response! returns timeout on very short deadline"
    (let [entered (promise)
          release (promise)]
      (with-mocks {:llm-responses [(fn [] (deliver entered true) @release
                                    {:role "assistant" :content "released" :usage {}})]}
        (let [loop (make-loop {:task "Held test" :max-turns 5})]
          (try
            (proto/start! loop {})
            @entered
            (is (:timeout (proto/collect-response! loop {:timeout-ms 0})))
            (finally (deliver release true)))
          @@(:run-future loop)
          (is (= "released" (:result (proto/collect-response! loop {:timeout-ms 100})))))))))

;; =============================================================================
;; Factory
;; =============================================================================

(deftest factory-test
  (testing "make-transparent-loop-factory returns a factory fn"
    (let [factory (agentic/make-transparent-loop-factory)
          loop    (factory "test-ling" {:task "Factory test"})]
      (is (proto/agentic-loop? loop))
      (is (= (ss/agent-session-state :session/idle) (proto/session-state loop))))))
