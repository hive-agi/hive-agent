(ns hive-agent.kg.schema-test
  "The KG store's vocabularies, and the drift they were exposed to.

   `add-node!` accepts any keyword as a node type, and the reconstructor selects
   nodes BY TYPE when it rebuilds the agent's context. So a node stored under a
   type nothing reconstructs is not an error anywhere — it is simply never seen
   again. A typo silently drops information out of the context instead of
   failing, which is the quietest failure mode in this repo.

   These tests pin the vocabulary as data and check the store round-trips it."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.kg.schema :as kgs]
            [hive-agent.kg.store :as store]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(deftest vocabularies-are-single-sourced
  (testing "the derived sets cannot drift from their enums"
    (is (= kgs/node-types (set (rest kgs/NodeType))))
    (is (= kgs/edge-relations (set (rest kgs/EdgeRelation))))
    (is (= kgs/backends (set (rest kgs/Backend)))))

  (testing "known-node-type? agrees with the enum"
    (is (every? kgs/known-node-type? kgs/node-types))
    (is (not (kgs/known-node-type? :not-a-real-type)))
    (is (not (kgs/known-node-type? nil)))))

(deftest node-type-vocabulary-is-the-documented-one
  (testing "the eight kinds the extractor produces and the reconstructor reads"
    (is (= #{:file-state :search-result :command-result :file-mutation
             :reasoning :decision :tool-result :task-context}
           kgs/node-types))))

(deftest edge-relation-vocabulary
  (is (= #{:derived-from :modifies :depends-on :supersedes} kgs/edge-relations)))

;; =============================================================================
;; What the store actually stores
;; =============================================================================

(deftest stored-nodes-conform-for-every-declared-type
  (testing "every node type round-trips through the store as a KgNode"
    (doseq [t kgs/node-types]
      (let [s  (store/create-store)
            id (store/add-node! s t {:some "content"} 1)
            n  (store/get-node s id)]
        (is (string? id))
        (is (m/validate kgs/KgNode n)
            (str t " -> " (pr-str (m/explain kgs/KgNode n))))
        (is (= t (:type n)))))))

(deftest stored-edges-conform-for-every-relation
  (doseq [rel kgs/edge-relations]
    (let [s  (store/create-store)
          a  (store/add-node! s :reasoning "a" 1)
          b  (store/add-node! s :reasoning "b" 1)]
      (store/add-edge! s a b rel)
      (let [e (first (store/get-edges-from s a))]
        (is (m/validate kgs/KgEdge e)
            (str rel " -> " (pr-str (m/explain kgs/KgEdge e))))))))

(deftest store-stats-conform
  (testing "a fresh store reports the counters the schema promises"
    (let [s (store/create-store)]
      (is (m/validate kgs/StoreStats (store/store-stats s))
          (pr-str (m/explain kgs/StoreStats (store/store-stats s))))))

  (testing "and still conforms after mutation"
    (let [s (store/create-store)
          a (store/add-node! s :file-state "x" 1)
          b (store/add-node! s :reasoning "y" 2)]
      (store/add-edge! s a b :derived-from)
      (let [st (store/store-stats s)]
        (is (m/validate kgs/StoreStats st))
        (is (= 2 (:total-nodes st)))))))

;; =============================================================================
;; create-store — widest fan-in in the namespace
;; =============================================================================

(deftest create-store-rejects-an-unknown-backend-by-name
  (testing "the error names the backend and the supported set"
    (let [e (is (thrown? clojure.lang.ExceptionInfo
                         (store/create-store {:backend :redis})))
          d (ex-data e)]
      (is (= :kg-store/unknown-backend (:reason d)))
      (is (= :redis (:backend d)))
      (is (= kgs/backends (:supported d)))))

  (testing "the default backend still works with no options"
    (is (some? (store/create-store)))
    (is (some? (store/create-store {})))))

;; =============================================================================
;; Property — the store preserves what it is told, for any legal vocabulary
;; =============================================================================

(defspec every-legal-node-round-trips 100
  (prop/for-all [t    (gen/elements (vec kgs/node-types))
                 turn (gen/choose 0 500)
                 txt  gen/string-alphanumeric]
    (let [s  (store/create-store)
          id (store/add-node! s t txt turn)
          n  (store/get-node s id)]
      (and (m/validate kgs/KgNode n)
           (= t (:type n))
           (= turn (:turn n))
           (= txt (:content n))))))

(defspec stats-count-what-was-added 60
  (prop/for-all [n (gen/choose 0 6)]
    (let [s (store/create-store)]
      (dotimes [i n] (store/add-node! s :reasoning (str i) i))
      (let [st (store/store-stats s)]
        (and (m/validate kgs/StoreStats st)
             (= n (:total-nodes st)))))))

(deftest registry-resolves-kg-schemas
  (doseq [k (keys kgs/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))
