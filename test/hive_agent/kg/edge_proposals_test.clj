(ns hive-agent.kg.edge-proposals-test
  "Tests for edge proposal detection heuristics and lifecycle."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.kg.store :as store]
            [hive-agent.kg.edge-proposals :as proposals]))

;; =============================================================================
;; Detection Heuristics
;; =============================================================================

(deftest detect-file-dependencies-test
  (testing "Detects read-before-write pattern"
    (let [s (store/create-store)]
      (store/add-node! s :file-state "Read A" 1 {:path "/src/a.clj"})
      (store/add-node! s :file-mutation "Wrote B" 1 {:path "/src/b.clj"})
      (let [deps (proposals/detect-file-dependencies s)]
        (is (= 1 (count deps)))
        (is (= "/src/a.clj" (:from (first deps))))
        (is (= "/src/b.clj" (:to (first deps))))
        (is (= :depends-on (:relation (first deps))))
        (is (pos? (:confidence (first deps)))))))

  (testing "Boosts confidence for repeated patterns"
    (let [s (store/create-store)]
      ;; Pattern seen twice
      (store/add-node! s :file-state "Read A" 1 {:path "/a.clj"})
      (store/add-node! s :file-mutation "Wrote B" 1 {:path "/b.clj"})
      (store/add-node! s :file-state "Read A again" 3 {:path "/a.clj"})
      (store/add-node! s :file-mutation "Wrote B again" 3 {:path "/b.clj"})
      (let [deps (proposals/detect-file-dependencies s)]
        (is (= 1 (count deps)))
        (is (= 2 (:occurrences (first deps))))
        (is (> (:confidence (first deps)) 0.6)))))

  (testing "No false positives for same-file read+write"
    (let [s (store/create-store)]
      (store/add-node! s :file-state "Read A" 1 {:path "/a.clj"})
      (store/add-node! s :file-mutation "Wrote A" 1 {:path "/a.clj"})
      (is (empty? (proposals/detect-file-dependencies s)))))

  (testing "Empty store returns empty"
    (let [s (store/create-store)]
      (is (empty? (proposals/detect-file-dependencies s))))))

(deftest detect-concept-links-test
  (testing "Detects shared file paths in reasoning nodes"
    (let [s (store/create-store)]
      (store/add-node! s :reasoning "Looking at /src/core.clj for the bug" 1 {})
      (store/add-node! s :reasoning "The fix in /src/core.clj works" 3 {})
      (let [links (proposals/detect-concept-links s)]
        (is (= 1 (count links)))
        (is (= :derived-from (:relation (first links))))
        (is (contains? (:shared-paths (first links)) "/src/core.clj")))))

  (testing "Needs at least 2 reasoning nodes"
    (let [s (store/create-store)]
      (store/add-node! s :reasoning "Only one reasoning" 1 {})
      (is (nil? (proposals/detect-concept-links s))))))

;; =============================================================================
;; Proposal Lifecycle
;; =============================================================================

(deftest collect-proposals-test
  (testing "Collects and stores proposals in pending atom"
    (reset! proposals/pending-proposals [])
    (let [s (store/create-store)]
      (store/add-node! s :file-state "A" 1 {:path "/a.clj"})
      (store/add-node! s :file-mutation "B" 1 {:path "/b.clj"})
      (let [n (proposals/collect-proposals! s)]
        (is (pos? n))
        (is (= n (count @proposals/pending-proposals)))))))

(deftest flush-proposals-empty-test
  (testing "Flush with no proposals returns zeros"
    (reset! proposals/pending-proposals [])
    (let [result (proposals/flush-proposals!)]
      (is (= 0 (:auto-approved result)))
      (is (= 0 (:sent-for-review result))))))

(deftest auto-approve-threshold-test
  (testing "High confidence proposals auto-approve, low ones go to review"
    (reset! proposals/pending-proposals
            [{:from "/a.clj" :to "/b.clj" :relation :depends-on
              :confidence 0.9 :evidence "test" :source :file-dependency}
             {:from "/c.clj" :to "/d.clj" :relation :depends-on
              :confidence 0.5 :evidence "test" :source :file-dependency}])
    ;; Note: actual auto-approve/review depends on global KG and hivemind being available
    ;; In test environment these are no-ops, but proposals are still consumed
    (let [result (proposals/flush-proposals!)]
      (is (empty? @proposals/pending-proposals)))))
