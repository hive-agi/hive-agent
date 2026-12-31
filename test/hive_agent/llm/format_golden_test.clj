(ns hive-agent.llm.format-golden-test
  "Golden/characterization tests for Anthropic wire format conversion.

   Pins exact conversion output against EDN snapshots to catch
   unintended format drift during refactoring."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-agent.llm.format :as fmt]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- load-golden [path]
  (-> (io/resource path)
      slurp
      edn/read-string))

;; =============================================================================
;; Golden: openrouter->anthropic-messages
;; =============================================================================

(deftest test-openrouter-to-anthropic-messages-golden
  (let [{:keys [input expected]} (load-golden "golden/llm/openrouter-to-anthropic-messages.edn")
        result (fmt/openrouter->anthropic-messages input)]
    (testing "System prompt extraction"
      (is (= (:system expected) (:system result))))
    (testing "Message count"
      (is (= (count (:messages expected)) (count (:messages result)))))
    (testing "Full message structure"
      (is (= (:messages expected) (:messages result))))))

;; =============================================================================
;; Golden: anthropic->openrouter-response
;; =============================================================================

(deftest test-anthropic-to-openrouter-response-golden
  (let [{:keys [input expected]} (load-golden "golden/llm/anthropic-to-openrouter-response.edn")
        result (fmt/anthropic->openrouter-response input)]
    (testing "Role and content"
      (is (= (:role expected) (:role result)))
      (is (= (:content expected) (:content result))))
    (testing "Tool calls"
      (is (= (count (:tool_calls expected)) (count (:tool_calls result))))
      (is (= (-> expected :tool_calls first :id)
             (-> result :tool_calls first :id)))
      (is (= (-> expected :tool_calls first :function :name)
             (-> result :tool_calls first :function :name))))
    (testing "Usage mapping"
      (is (= (:usage expected) (:usage result))))
    (testing "Finish reason"
      (is (= (:finish_reason expected) (:finish_reason result))))))

;; =============================================================================
;; Golden: openrouter->anthropic-tools
;; =============================================================================

(deftest test-openrouter-to-anthropic-tools-golden
  (let [{:keys [input expected-no-cache expected-with-cache]}
        (load-golden "golden/llm/openrouter-to-anthropic-tools.edn")]
    (testing "Without cache markers"
      (is (= expected-no-cache (fmt/openrouter->anthropic-tools input false))))
    (testing "With cache markers (last tool gets cache_control)"
      (is (= expected-with-cache (fmt/openrouter->anthropic-tools input true))))))
