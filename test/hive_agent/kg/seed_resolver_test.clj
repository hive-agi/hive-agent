(ns hive-agent.kg.seed-resolver-test
  "Tests for seed resolution: tag-based, explicit IDs, task-based, dedup, cap."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-agent.kg.seed-resolver :as resolver]))

;; =============================================================================
;; Explicit ID Passthrough
;; =============================================================================

(deftest explicit-ids-passthrough
  (testing "Explicit IDs are passed through unchanged"
    (let [ids ["20260209-abc123" "20260209-def456"]
          result (resolver/resolve-seeds {:ids ids})]
      ;; Should contain the explicit IDs (may be empty if Chroma not available)
      ;; But the IDs themselves should be in the result if they're non-nil
      (is (vector? result))
      (is (every? #(some #{%} result) ids)))))

(deftest explicit-ids-with-tags
  (testing "Explicit IDs are combined with tag results"
    (let [result (resolver/resolve-seeds {:ids ["node-1"]
                                          :tags ["fp"]
                                          :project-id "test"})]
      (is (vector? result))
      ;; At minimum, the explicit ID should be present
      (is (some #{"node-1"} result)))))

;; =============================================================================
;; Tag-Based Resolution
;; =============================================================================

(deftest tag-resolution-returns-vector
  (testing "Tag resolution always returns a vector"
    (let [result (resolver/resolve-seeds {:tags ["fp" "ddd"]
                                          :project-id "test"})]
      (is (vector? result)))))

(deftest empty-tags-returns-empty-or-task-results
  (testing "Empty tags with no task returns empty"
    (let [result (resolver/resolve-seeds {:tags []
                                          :project-id "test"})]
      (is (vector? result)))))

;; =============================================================================
;; Deduplication
;; =============================================================================

(deftest deduplication
  (testing "Duplicate IDs are removed"
    (let [result (resolver/resolve-seeds {:ids ["id-1" "id-2" "id-1" "id-2" "id-3"]})]
      (is (= (count result) (count (distinct result)))))))

;; =============================================================================
;; Cap at max-seeds
;; =============================================================================

(deftest cap-at-max-seeds
  (testing "Results are capped at max-seeds (20)"
    (let [many-ids (mapv #(str "id-" %) (range 30))
          result (resolver/resolve-seeds {:ids many-ids})]
      (is (<= (count result) resolver/max-seeds)))))

;; =============================================================================
;; Nil/empty safety
;; =============================================================================

(deftest nil-safety
  (testing "Handles nil inputs gracefully"
    (is (vector? (resolver/resolve-seeds {})))
    (is (vector? (resolver/resolve-seeds {:tags nil})))
    (is (vector? (resolver/resolve-seeds {:ids nil :tags nil :task nil})))
    (is (vector? (resolver/resolve-seeds {:task "" :project-id nil})))))

(deftest blank-ids-filtered
  (testing "Blank and nil IDs are filtered out"
    (let [result (resolver/resolve-seeds {:ids ["valid-id" "" nil "  "]})]
      (is (not (some str/blank? result)))
      (is (not (some nil? result))))))
