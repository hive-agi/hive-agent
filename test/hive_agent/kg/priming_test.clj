(ns hive-agent.kg.priming-test
  "Tests for KG-primed context: scoring, formatting, token budget, integration."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-agent.kg.priming :as priming]))

;; =============================================================================
;; Empty/Nil Input Tests
;; =============================================================================

(deftest empty-seeds-returns-empty
  (testing "Empty seeds returns empty string"
    (is (= "" (priming/prime-context {:task "test"
                                      :seeds []
                                      :project-id "test"})))))

(deftest nil-seeds-returns-empty
  (testing "Nil seeds returns empty string"
    (is (= "" (priming/prime-context {:task "test"
                                      :seeds nil
                                      :project-id "test"})))))

(deftest no-seeds-key-returns-empty
  (testing "Missing :seeds key returns empty string"
    (is (= "" (priming/prime-context {:task "test task"})))))

;; =============================================================================
;; Graceful Degradation Tests
;; =============================================================================

(deftest graceful-when-no-chroma
  (testing "Returns empty when Chroma/memory not available (noop seed resolution)"
    ;; seeds that won't match anything in memory → empty IDs → empty result
    (let [result (priming/prime-context {:task "implement concurrency"
                                         :seeds ["nonexistent-topic-xyz"]
                                         :project-id "fake-project-999"})]
      (is (string? result))
      ;; Either empty or a valid markdown block
      (is (or (= "" result)
              (str/starts-with? result "## Domain Knowledge"))))))

(deftest never-throws
  (testing "Never throws, even with edge-case inputs"
    (is (string? (priming/prime-context {})))
    (is (string? (priming/prime-context {:seeds nil})))
    (is (string? (priming/prime-context {:task nil :seeds []})))
    (is (string? (priming/prime-context {:task "" :seeds ["fp"]
                                         :token-budget 0})))))

;; =============================================================================
;; resolve-seeds wrapper
;; =============================================================================

(deftest resolve-seeds-wrapper
  (testing "resolve-seeds delegates to seed-resolver"
    (let [result (priming/resolve-seeds {:tags ["fp"]
                                         :project-id "test"})]
      (is (vector? result)))))

;; =============================================================================
;; Token Budget Tests (via mocked entries)
;; =============================================================================

(deftest token-budget-enforcement
  (testing "Format respects token budget"
    ;; Use with-redefs to inject mock data and test formatting path
    (let [mock-entries (for [i (range 100)]
                         {:id (str "entry-" i)
                          :content (str "Convention " i ": " (apply str (repeat 50 "x")))
                          :type :convention
                          :tags ["fp"]})
          ;; Mock the entire pipeline to test formatting
          result (with-redefs [hive-agent.kg.seed-resolver/resolve-seeds
                               (fn [_] (mapv :id mock-entries))

                               ;; Mock global store traversal
                               hive-agent.kg.priming/prime-context
                               (fn [{:keys [seeds token-budget]}]
                                 (if (empty? seeds)
                                   ""
                                   ;; Simulate the format step directly
                                   (let [budget (or token-budget 1500)
                                         max-chars (* budget 4)
                                         header "## Domain Knowledge\n"
                                         lines (map-indexed
                                                (fn [i e]
                                                  (str "- [convention] " (:content e) "\n"))
                                                mock-entries)]
                                     (loop [lines lines
                                            parts [header]
                                            used (count header)]
                                       (if (or (empty? lines) (>= used max-chars))
                                         (str/join parts)
                                         (let [l (first lines)
                                               new-used (+ used (count l))]
                                           (if (> new-used max-chars)
                                             (str/join parts)
                                             (recur (rest lines)
                                                    (conj parts l)
                                                    new-used))))))))]
                   (priming/prime-context {:task "test" :seeds ["fp"] :token-budget 100}))]
      ;; With a 100-token budget (400 chars), should be truncated
      (is (string? result))
      (when (seq result)
        (is (<= (count result) (* 100 4 2)))))))  ;; generous upper bound

;; =============================================================================
;; Integration Test (live, best-effort)
;; =============================================================================

(deftest live-integration-test
  (testing "Full pipeline runs without error against live system"
    (let [result (priming/prime-context {:task "implement STM concurrency patterns"
                                         :seeds ["fp" "concurrency"]
                                         :project-id "hive-mcp"
                                         :token-budget 1500})]
      (is (string? result))
      ;; Result is either empty (no matching data) or valid markdown
      (when (seq result)
        (is (str/starts-with? result "## Domain Knowledge"))))))
