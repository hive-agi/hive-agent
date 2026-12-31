(ns hive-agent.persona.convergence-property-test
  "Property-based tests for hive-agent.persona.convergence.

   Properties:
     1. progress-totals-match: (:total p) = (+ :ok :err :pending).
     2. converged?-iff-all-ok: converged? ↔ (= (:ok p) (:total p)).
     3. harvest-total: never throws — every tree yields an ok or err Result.
     4. harvest-round-trip: on an all-ok tree with map-payloads, the
        harvested parent's :state contains every key from every payload."
  (:require [clojure.test                    :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators   :as gen]
            [clojure.test.check.properties   :as prop]
            [hive-agent.persona              :as p]
            [hive-agent.persona.convergence  :as c]
            [hive-dsl.result                 :as r]))

;; =============================================================================
;; Generators — mirror persona_property_test.clj's style
;; =============================================================================

(def gen-id
  (gen/elements [:p/a :p/b :p/c :p/d :p/e :p/f]))

(def gen-child-id
  (gen/elements [:p/c1 :p/c2 :p/c3 :p/c4 :p/c5 :p/c6]))

(def gen-map-state
  (gen/map (gen/elements [:a :b :c :d]) gen/small-integer))

(def gen-payload-map
  (gen/map (gen/elements [:x :y :z :w]) gen/small-integer))

(def gen-root-parent-map-state
  (gen/fmap (fn [[id st]]
              (p/persona :persona/root {:id id :parent nil :state st}))
            (gen/tuple gen-id gen-map-state)))

(defn- gen-child-persona
  "Child persona spawned from parent's id — keeps :parent wiring sane."
  [parent-id]
  (gen/fmap (fn [[cid bud]]
              (p/persona :persona/child
                         {:id     cid
                          :parent parent-id
                          :state  {}
                          :budget bud}))
            (gen/tuple gen-child-id
                       (gen/fmap (fn [t] {:turns (Math/abs ^long t)})
                                 gen/small-integer))))

(def gen-merge-ok
  (gen/fmap (fn [pl] (p/merge-result :merge/ok {:payload pl}))
            gen-payload-map))

(def gen-merge-err
  (gen/fmap (fn [[rsn dt]] (p/merge-result :merge/err
                                           {:reason rsn :detail dt}))
            (gen/tuple (gen/elements [:boom :budget :timeout])
                       (gen/map (gen/elements [:a :b]) gen/small-integer))))

(def gen-result-or-pending
  "Any of: nil (pending) | :merge/ok | :merge/err."
  (gen/one-of [(gen/return nil)
               gen-merge-ok
               gen-merge-err]))

(defn- gen-child-entry
  "Child entry with arbitrary result state."
  [parent-id]
  (gen/fmap (fn [[ch res]] {:child ch :result res})
            (gen/tuple (gen-child-persona parent-id) gen-result-or-pending)))

(defn- gen-child-entry-ok
  "Child entry guaranteed to have a :merge/ok result (for round-trip)."
  [parent-id]
  (gen/fmap (fn [[ch res]] {:child ch :result res})
            (gen/tuple (gen-child-persona parent-id) gen-merge-ok)))

(def gen-tree
  "Arbitrary well-formed persona-tree with mixed child states."
  (gen/bind gen-root-parent-map-state
            (fn [parent]
              (gen/fmap
                (fn [entries] {:parent parent :children entries})
                (gen/vector (gen-child-entry (:id parent)) 0 5)))))

(def gen-tree-all-ok
  "Well-formed persona-tree where every child has a :merge/ok result
   with a map payload — the domain of the round-trip property."
  (gen/bind gen-root-parent-map-state
            (fn [parent]
              (gen/fmap
                (fn [entries] {:parent parent :children entries})
                (gen/vector (gen-child-entry-ok (:id parent)) 0 5)))))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- result? [x]
  (or (r/ok? x) (r/err? x)))

;; =============================================================================
;; Property 1 — progress totals match
;; =============================================================================

(defspec progress-totals-match 200
  (prop/for-all [tree gen-tree]
    (let [{:keys [total ok err pending]} (c/progress tree)]
      (= total (+ ok err pending)))))

;; =============================================================================
;; Property 2 — converged? iff all-ok
;; =============================================================================

(defspec converged?-iff-all-ok 200
  (prop/for-all [tree gen-tree]
    (let [{:keys [total ok]} (c/progress tree)]
      (= (c/converged? tree) (= ok total)))))

;; =============================================================================
;; Property 3 — harvest is total (never throws for well-formed trees)
;; =============================================================================

(defspec harvest-total 200
  (prop/for-all [tree gen-tree]
    (let [res (try (c/harvest tree) (catch Throwable t t))]
      (result? res))))

;; =============================================================================
;; Property 4 — harvest round-trip: all-ok + map-payloads preserves keys
;; =============================================================================

(defspec harvest-round-trip 200
  (prop/for-all [tree gen-tree-all-ok]
    (let [res (c/harvest tree)]
      (and (r/ok? res)
           (let [parent-state (:state (:ok res))
                 payload-keys (into #{}
                                    (mapcat (fn [{:keys [result]}]
                                              (keys (:payload result))))
                                    (:children tree))]
             (and (map? parent-state)
                  (every? #(contains? parent-state %) payload-keys)))))))

;; =============================================================================
;; Sanity — generators produce valid values
;; =============================================================================

(deftest generators-produce-valid-trees
  (is (every? c/persona-tree? (map (fn [seed] (gen/generate gen-tree 30 seed)) (range 20))))
  (is (every? c/persona-tree? (map (fn [seed] (gen/generate gen-tree-all-ok 30 seed)) (range 20))))
  (is (every? c/converged?    (map (fn [seed] (gen/generate gen-tree-all-ok 30 seed)) (range 20)))))
