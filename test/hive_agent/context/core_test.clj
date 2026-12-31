(ns hive-agent.context.core-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.context.core :as ctx]))

;; =============================================================================
;; Token Estimation
;; =============================================================================

(deftest test-estimate-tokens
  (testing "empty/nil returns 0"
    (is (= 0 (ctx/estimate-tokens "")))
    (is (= 0 (ctx/estimate-tokens "  "))))
  (testing "basic estimation at ~4 chars/token"
    (is (= 3 (ctx/estimate-tokens "hello world!")))  ;; 12 chars / 4 = 3
    (is (= 1 (ctx/estimate-tokens "hi")))))           ;; 2 chars / 4 = 0.5 -> ceil = 1

;; =============================================================================
;; Truncation
;; =============================================================================

(deftest test-truncate-to-budget
  (testing "no truncation when under budget"
    (is (= "hello" (ctx/truncate-to-budget "hello" 100))))
  (testing "truncates at char boundary"
    (let [long-str (apply str (repeat 100 "x"))]
      (is (= 8 (count (ctx/truncate-to-budget long-str 2)))))))  ;; 2 tokens * 4 chars = 8

;; =============================================================================
;; build-context
;; =============================================================================

(deftest test-build-context-basic
  (testing "task-only still produces a system message — v0.8.0 behaviour"
    ;; Before v0.8.0 a task-only call produced ONLY the user message. It now
    ;; always generates a default system prompt (the tool-reality suffix that
    ;; fixed the 'endless exploration' bug), so system+user is correct and this
    ;; test was asserting the pre-v0.8.0 contract.
    (let [result (ctx/build-context {:task "do something"})]
      (is (vector? result))
      (is (= 2 (count result)))
      (is (= "system" (:role (first result))))
      (is (seq (:content (first result))) "the default system prompt is not empty")
      (is (= {:role "user" :content "do something"} (last result)))))

  (testing "with preset produces system + user"
    (let [result (ctx/build-context {:task "do X"
                                     :preset-content "You are a helpful assistant."})]
      (is (= 2 (count result)))
      (is (= "system" (:role (first result))))
      (is (= "user" (:role (second result))))
      (is (= "do X" (:content (second result))))))

  (testing "the task message is always LAST and always verbatim"
    ;; The invariant worth asserting, rather than a message count: whatever the
    ;; system half becomes, the task reaches the model unaltered and untruncated.
    (doseq [opts [{:task "t"}
                  {:task "t" :preset-content "p"}
                  {:task "t" :preset-content "p" :token-budget 1}
                  {:task "t" :tool-names #{"read_file" "bash"}}]]
      (let [result (ctx/build-context opts)]
        (is (= {:role "user" :content "t"} (last result))
            (str "task not preserved for " (pr-str opts))))))

  (testing "precondition: task is required"
    (is (thrown? AssertionError
                 (ctx/build-context {:preset-content "preset"})))))

(deftest test-build-context-token-budget
  (testing "system message truncated when over budget"
    (let [big-preset (apply str (repeat 1000 "word "))
          result (ctx/build-context {:task "do X"
                                     :preset-content big-preset
                                     :token-budget 10})]
      ;; 10 tokens * 4 chars = 40 chars max for system
      (is (<= (count (:content (first result))) 40)))))

(deftest test-build-context-memory-fallback
  (testing "graceful when hive-mcp not available"
    ;; This should not throw — requiring-resolve will fail gracefully
    (let [result (ctx/build-context {:task "do X"
                                     :project-id "test-project"})]
      (is (vector? result))
      ;; Should at minimum have the user message
      (is (>= (count result) 1))
      (is (= "do X" (:content (last result)))))))
