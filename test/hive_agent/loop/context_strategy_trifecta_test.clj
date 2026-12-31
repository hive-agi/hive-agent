(ns hive-agent.loop.context-strategy-trifecta-test
  "Trifecta tests for hive-agent.loop.context-strategy.

   next-messages-compressed delegates to compression.fsm/compress-turn (external IO)
   so we only cover the pure builder next-messages-raw here."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.context-strategy :as ctx]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-message
  (gen/hash-map :role    (gen/elements ["system" "user" "assistant" "tool"])
                :content gen/string-alphanumeric))

(def gen-response
  (gen/one-of
   [(gen/hash-map :content gen/string-alphanumeric)
    (gen/hash-map :content (gen/return "")
                  :tool_calls (gen/vector
                                (gen/hash-map :id gen/string-alphanumeric
                                              :type (gen/return "function"))
                                1 3))]))

(def gen-tool-result
  (gen/hash-map :role         (gen/return "tool")
                :tool_call_id gen/string-alphanumeric
                :content      gen/string-alphanumeric))

;; =============================================================================
;; Unit: next-messages-raw appends assistant + tool results
;; =============================================================================

(deftest next-messages-raw-appends-test
  (testing "next-messages-raw appends assistant message + tool results in order"
    (let [msgs [{:role "user" :content "hi"}]
          resp {:content "" :tool_calls [{:id "a"}]}
          trs  [{:role "tool" :tool_call_id "a" :content "done"}]
          result (ctx/next-messages-raw msgs resp trs)]
      (is (= 3 (count result)))
      (is (= "user" (:role (first result))))
      (is (= "assistant" (:role (second result))))
      (is (= "tool" (:role (last result)))))))

(deftest next-messages-raw-no-tools-test
  (testing "with no tool_calls, only assistant is appended"
    (let [msgs [{:role "user" :content "hi"}]
          resp {:content "bye"}
          result (ctx/next-messages-raw msgs resp [])]
      (is (= 2 (count result)))
      (is (= "bye" (:content (last result))))
      (is (= "assistant" (:role (last result)))))))

;; =============================================================================
;; Property: output length = input length + 1 + tool-results count
;; =============================================================================

(defspec next-messages-raw-length-invariant 100
  (prop/for-all [msgs (gen/vector gen-message 0 5)
                 resp gen-response
                 trs  (gen/vector gen-tool-result 0 4)]
    (= (+ (count msgs) 1 (count trs))
       (count (ctx/next-messages-raw msgs resp trs)))))

(defspec next-messages-raw-prefix-preserved 100
  (prop/for-all [msgs (gen/vector gen-message 0 5)
                 resp gen-response
                 trs  (gen/vector gen-tool-result 0 4)]
    (let [result (ctx/next-messages-raw msgs resp trs)]
      (= msgs (vec (take (count msgs) result))))))

(defspec next-messages-raw-suffix-is-tool-results 100
  (prop/for-all [msgs (gen/vector gen-message 0 5)
                 resp gen-response
                 trs  (gen/vector gen-tool-result 1 4)]
    (let [result (ctx/next-messages-raw msgs resp trs)
          tail   (vec (take-last (count trs) result))]
      (= trs tail))))

(defspec next-messages-raw-assistant-slot-is-response 100
  (prop/for-all [msgs (gen/vector gen-message 0 5)
                 resp gen-response
                 trs  (gen/vector gen-tool-result 0 4)]
    (let [result (ctx/next-messages-raw msgs resp trs)
          assistant-slot (nth result (count msgs))]
      (and (= "assistant" (:role assistant-slot))
           (= (or (:content resp) "") (:content assistant-slot))))))

;; =============================================================================
;; Golden: snapshot for canonical shape
;; =============================================================================

(deftest next-messages-raw-golden-test
  (testing "golden shape for mixed user + tool flow"
    (let [msgs [{:role "user" :content "run X"}]
          resp {:content "" :tool_calls [{:id "t1" :type "function"}]}
          trs  [{:role "tool" :tool_call_id "t1" :content "ok"}]
          result (ctx/next-messages-raw msgs resp trs)]
      (is (= [{:role "user" :content "run X"}
              {:role "assistant" :content ""
               :tool_calls [{:id "t1" :type "function"}]}
              {:role "tool" :tool_call_id "t1" :content "ok"}]
             result)))))
