(ns hive-agent.loop.core-test
  "Tests for the agent loop core.

   Uses mock functions to avoid real OpenRouter calls.
   All tests are nREPL-compatible (clojure.test)."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.loop.core :as loop]
            [hive-agent.llm.openrouter :as llm]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.definitions :as defs]))

;; =============================================================================
;; Test Helpers
;; =============================================================================

(defn- mock-chat-completion
  "Create a mock chat-completion fn that returns responses from a sequence.
   Each call pops the next response. Thread-safe via atom."
  [responses]
  (let [remaining (atom (vec responses))]
    (fn [_params]
      (let [resp (first @remaining)]
        (swap! remaining #(vec (rest %)))
        (or resp {:role "assistant" :content "(no more mock responses)" :usage {}})))))

(defn- mock-execute-tool-calls
  "Create a mock execute-tool-calls fn that returns fixed results.
   New signature: (fn [ctx tool-calls]) — ctx ignored in mock."
  [result-fn]
  (fn [_ctx tool-calls]
    (mapv (fn [tc]
            {:role         "tool"
             :tool_call_id (:id tc)
             :content      (result-fn tc)})
          tool-calls)))

(defmacro with-mocks
  "Rebind chat-completion and execute-tool-calls for testing.
   Expects :llm-responses (vec of response maps) and :tool-result-fn (fn of tool-call -> string)."
  [{:keys [llm-responses tool-result-fn]} & body]
  `(let [tool-fn# (or ~tool-result-fn (fn [_tc#] "mock-tool-result"))]
     (with-redefs [llm/chat-completion     (mock-chat-completion ~llm-responses)
                   bridge/execute-tool-calls (mock-execute-tool-calls tool-fn#)]
       ~@body)))

;; =============================================================================
;; Agent ID Generation
;; =============================================================================

(deftest generate-agent-id-test
  (testing "Generates unique string IDs"
    (let [id1 (loop/generate-agent-id)
          id2 (loop/generate-agent-id)]
      (is (string? id1))
      (is (str/starts-with? id1 "agent-"))
      (is (not= id1 id2) "IDs should be unique"))))

;; =============================================================================
;; Simple Text Response (No Tool Calls)
;; =============================================================================

(deftest run-agent-simple-text-test
  (testing "Single turn: model returns text without tool calls"
    (with-mocks {:llm-responses [{:role    "assistant"
                                  :content "Hello, I completed the task."
                                  :usage   {:prompt_tokens 10 :completion_tokens 5}}]}
      (let [result (loop/run-agent {:task "Say hello" :max-turns 5})]
        (is (= "Hello, I completed the task." (:result result)))
        (is (= 1 (:turns result)))
        (is (= 0 (:tool-calls-made result)))
        (is (string? (:kg-path result)))
        (is (str/starts-with? (:kg-path result) "/tmp/agent-"))))))

(deftest run-agent-passes-role-tool-policy-to-executor
  (let [seen (atom nil)]
    (with-redefs [llm/chat-completion
                  (mock-chat-completion
                   [{:role "assistant" :content ""
                     :tool_calls [{:id "read" :function {:name "read_file" :arguments "{}"}}]}
                    {:role "assistant" :content "done"}])
                  bridge/execute-tool-calls
                  (fn [ctx calls]
                    (reset! seen (select-keys ctx [:allowed-tools :disallowed-tools]))
                    (mapv (fn [call] {:role "tool" :tool_call_id (:id call)
                                      :content "ok"}) calls))]
      (loop/run-agent {:task "read" :max-turns 5
                       :allowed-tools ["read_file" "carto"]
                       :disallowed-tools ["bash"]})
      (is (= {:allowed-tools ["read_file" "carto"]
              :disallowed-tools ["bash"]} @seen)))))

;; =============================================================================
;; Tool Call Loop
;; =============================================================================

(deftest run-agent-tool-call-test
  (testing "Multi-turn: model calls tools then returns text"
    (with-mocks {:llm-responses
                 [;; Turn 1: model requests a tool call
                  {:role       "assistant"
                   :content    ""
                   :tool_calls [{:id       "call_1"
                                 :type     "function"
                                 :function {:name      "read_file"
                                            :arguments (json/write-str {:path "/tmp/test.txt"})}}]
                   :usage      {:prompt_tokens 20 :completion_tokens 10}}
                  ;; Turn 2: model returns final text
                  {:role    "assistant"
                   :content "I read the file. It contains mock-tool-result."
                   :usage   {:prompt_tokens 30 :completion_tokens 15}}]
                 :tool-result-fn (fn [_tc] "file contents here")}
      (let [result (loop/run-agent {:task "Read a file" :max-turns 5})]
        (is (= "I read the file. It contains mock-tool-result." (:result result)))
        (is (= 2 (:turns result)))
        (is (= 1 (:tool-calls-made result)))))))

(deftest run-agent-multiple-tool-calls-per-turn-test
  (testing "Model makes multiple parallel tool calls in one turn"
    (with-mocks {:llm-responses
                 [{:role       "assistant"
                   :content    ""
                   :tool_calls [{:id "c1" :type "function"
                                 :function {:name "read_file" :arguments "{\"path\":\"/a\"}"  }}
                                {:id "c2" :type "function"
                                 :function {:name "grep" :arguments "{\"pattern\":\"foo\"}"}}]
                   :usage      {}}
                  {:role    "assistant"
                   :content "Found both results."
                   :usage   {}}]
                 :tool-result-fn (fn [tc] (str "result-for-" (:id tc)))}
      (let [result (loop/run-agent {:task "Search" :max-turns 5})]
        (is (= 2 (:turns result)))
        (is (= 2 (:tool-calls-made result)))
        (is (= "Found both results." (:result result)))))))

;; =============================================================================
;; Max Turns Guard
;; =============================================================================

(deftest run-agent-max-turns-test
  (testing "Loop stops at max-turns and returns warning"
    (with-mocks {:llm-responses
                 [;; Include non-blank :content to avoid repeat-detection
                 ;; (repeat-detection triggers on consecutive single-tool-call + blank content)
                  {:role "assistant" :content "Checking..."
                   :tool_calls [{:id "c1" :type "function"
                                 :function {:name "bash" :arguments "{\"command\":\"ls\"}"}}]
                   :usage {}}
                  {:role "assistant" :content "Still working..."
                   :tool_calls [{:id "c2" :type "function"
                                 :function {:name "bash" :arguments "{\"command\":\"pwd\"}"}}]
                   :usage {}}
                  {:role "assistant" :content "Almost done..."
                   :tool_calls [{:id "c3" :type "function"
                                 :function {:name "bash" :arguments "{\"command\":\"date\"}"}}]
                   :usage {}}
                  {:role "assistant" :content "One more..."
                   :tool_calls [{:id "c4" :type "function"
                                 :function {:name "bash" :arguments "{\"command\":\"whoami\"}"}}]
                   :usage {}}]}
      (let [result (loop/run-agent {:task "Loop forever" :max-turns 3})]
        (is (= 3 (:turns result)) "Should have run exactly max-turns")
        (is (str/includes? (:result result) "Max turns"))
        (is (= 3 (:tool-calls-made result)))))))

;; =============================================================================
;; Error Handling
;; =============================================================================

(deftest run-agent-model-error-test
  (testing "Model API error returns error result without crashing"
    (with-redefs [llm/chat-completion (fn [_] (throw (ex-info "API timeout" {:status 504})))]
      (let [result (loop/run-agent {:task "Will fail" :max-turns 5})]
        (is (= 1 (:turns result)))
        (is (:error result))
        (is (str/includes? (:result result) "Error"))))))

(deftest run-agent-tool-execution-error-test
  (testing "Tool execution error is caught and loop continues"
    (with-mocks {:llm-responses
                 [{:role "assistant" :content ""
                   :tool_calls [{:id "c1" :type "function"
                                 :function {:name "bash" :arguments "{}"}}]
                   :usage {}}
                  {:role "assistant" :content "Handled the error."
                   :usage {}}]}
      ;; Override execute-tool-calls to throw
      (with-redefs [bridge/execute-tool-calls
                    (fn [_ctx _tcs] (throw (Exception. "tool bridge down")))]
        (let [result (loop/run-agent {:task "Error in tools" :max-turns 5})]
          (is (= "Handled the error." (:result result)))
          (is (= 2 (:turns result))))))))

;; =============================================================================
;; KG Directory
;; =============================================================================

(deftest run-agent-kg-directory-test
  (testing "KG directory is created and turns.edn is written"
    (with-mocks {:llm-responses [{:role "assistant" :content "Done." :usage {}}]}
      (let [result  (loop/run-agent {:task "KG test" :max-turns 5})
            kg-path (:kg-path result)
            kg-dir  (java.io.File. kg-path)
            turns-file (java.io.File. (str kg-path "/turns.edn"))]
        (is (.exists kg-dir) "KG directory should exist")
        (is (.isDirectory kg-dir) "KG path should be a directory")
        (is (.exists turns-file) "turns.edn should be created")
        (is (pos? (.length turns-file)) "turns.edn should have content")))))

;; =============================================================================
;; Precondition Checks
;; =============================================================================

(deftest run-agent-precondition-test
  (testing "Nil task throws AssertionError"
    (is (thrown? AssertionError
                 (loop/run-agent {:task nil :max-turns 5}))))

  (testing "Zero max-turns returns immediately with constraint result"
    ;; v0.3.0+: max-turns=0 is handled gracefully (exceeds on first iteration)
    ;; rather than throwing AssertionError. Only :task nil is a precondition.
    (with-mocks {:llm-responses []}
      (let [result (loop/run-agent {:task "test" :max-turns 0})]
        (is (= 0 (:turns result)))))))

;; =============================================================================
;; Message History Accumulation
;; =============================================================================

(deftest run-agent-message-accumulation-test
  (testing "Messages accumulate across turns with kg-compress disabled (v0.2.0 behavior)"
    (let [messages-seen (atom [])]
      (with-redefs [llm/chat-completion
                    (let [call-count (atom 0)]
                      (fn [params]
                        (swap! call-count inc)
                        (swap! messages-seen conj (count (:messages params)))
                        (if (= 1 @call-count)
                          ;; First call: return tool call
                          {:role "assistant" :content ""
                           :tool_calls [{:id "c1" :type "function"
                                         :function {:name "bash" :arguments "{}"}}]
                           :usage {}}
                          ;; Second call: return text
                          {:role "assistant" :content "Done"
                           :usage {}})))
                    bridge/execute-tool-calls
                    (fn [_ctx tool-calls]
                      (mapv (fn [tc] {:role "tool" :tool_call_id (:id tc) :content "ok"})
                            tool-calls))]
        ;; Must disable KG compression — with it on, messages stay constant-size
        (loop/run-agent {:task "Accumulate" :max-turns 5 :kg-compress? false})
        ;; First call had initial messages (system + user = 2)
        ;; Second call had initial + assistant + tool result = 4
        (is (= 2 (count @messages-seen)))
        (is (< (first @messages-seen) (second @messages-seen))
            "Message count should grow between turns")))))
