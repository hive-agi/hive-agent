;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.kill-tree-trifecta-test
  "Trifecta (golden + property + mutation) for the cancel-tree planner.

   The property: for any forest, the plan for a root holds every descendant
   exactly once, the root last, and each child before its parent."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.swarm.kill-tree :as kt]))

(defn- row
  ([id] {:slave/id id})
  ([id parent] {:slave/id id :slave/parent parent}))

(defn plan
  "The planner over one input map {:rows :root :max-depth?}: the trifecta's
   single-argument target."
  [{:keys [rows root max-depth]}]
  (if max-depth
    (kt/kill-plan rows root max-depth)
    (kt/kill-plan rows root)))

;; =============================================================================
;; Generators: a random forest (every parent precedes its child), a root in it
;; =============================================================================

(def gen-forest
  "Rows for ids n0..nk, each naming an earlier id as parent or none."
  (gen/let [n       (gen/choose 1 14)
            parents (gen/vector (gen/one-of [(gen/return nil) gen/nat]) n)]
    (vec (map-indexed (fn [i p]
                        (let [id (str "n" i)]
                          (if (and p (pos? i))
                            (row id (str "n" (mod p i)))
                            (row id))))
                      parents))))

(def gen-input
  (gen/let [rows gen-forest
            root (gen/elements (mapv :slave/id rows))]
    {:rows rows :root root}))

(defn- descendants-of
  "Reference descendants by brute-force ancestor walk."
  [rows root]
  (let [parents (kt/parent-index rows)
        anc     (fn [id] (take-while some? (rest (iterate parents id))))]
    (into #{} (filter #(some #{root} (anc %))) (map :slave/id rows))))

(defn- valid-plan?
  "The plan invariants, checked against the input the plan came from."
  [{:keys [rows root]} out]
  (let [parents (kt/parent-index rows)
        pos     (zipmap out (range))
        want    (conj (descendants-of rows root) root)]
    (and (= (count out) (count (distinct out)))
         (= want (set out))
         (= root (peek out))
         (every? (fn [id]
                   (let [p (get parents id)]
                     (or (= id root) (nil? p) (< (pos id) (pos p)))))
                 out))))

;; =============================================================================
;; Mutants
;; =============================================================================

(defn- parent-first
  "Mutant: root before its descendants."
  [{:keys [rows root]}]
  (vec (reverse (kt/kill-plan rows root))))

(defn- dropped-grandchildren
  "Mutant: only one level below the root."
  [{:keys [rows root]}]
  (kt/kill-plan rows root 1))

(defn- no-cycle-guard
  "Mutant: the walk without the seen set (bounded only by depth)."
  [{:keys [rows root]}]
  (let [children (kt/children-index rows)
        walk     (fn walk [id depth]
                   (conj (into [] (mapcat #(walk % (inc depth)))
                               (when (< depth kt/default-max-depth) (get children id)))
                         id))]
    (walk root 0)))

(deftrifecta kill-plan
  hive-agent.swarm.kill-tree-trifecta-test/plan
  {:golden-path "test/golden/swarm/kill-tree-plan.edn"
   :cases       {:chain      {:rows [(row "a") (row "b" "a") (row "c" "b")] :root "a"}
                 :fan-out    {:rows [(row "r") (row "x" "r") (row "y" "r") (row "z" "r")
                                     (row "x1" "x") (row "y1" "y")]
                              :root "r"}
                 :cycle      {:rows [(row "a" "c") (row "b" "a") (row "c" "b")] :root "a"}
                 :self       {:rows [(row "a" "a")] :root "a"}
                 :unknown    {:rows [(row "a") (row "b" "a")] :root "ghost"}
                 :blank      {:rows [(row "a")] :root ""}
                 :subtree    {:rows [(row "a") (row "b" "a") (row "c" "b") (row "d" "a")]
                              :root "b"}
                 :nested-map {:rows [(row "a") {:slave/id "b" :slave/parent {:slave/id "a"}}
                                     {:slave/id "c" :slave/parent-id "b"}]
                              :root "a"}
                 :depth-cap  {:rows [(row "a") (row "b" "a") (row "c" "b") (row "d" "c")]
                              :root "a" :max-depth 2}}
   :gen         gen-input
   :pred        (fn [out] (and (vector? out) (seq out) (apply distinct? out)))
   :num-tests   200
   :mutations   [["parent first"          parent-first]
                 ["dropped grandchildren" dropped-grandchildren]
                 ["no cycle guard"        no-cycle-guard]]})

(defspec plan-covers-each-descendant-once-children-first 300
  (prop/for-all [in gen-input]
    (valid-plan? in (plan in))))

(deftest mutants-break-the-plan-invariants
  (testing "each mutant violates the input-aware property on a case it changes"
    (let [chain {:rows [(row "a") (row "b" "a") (row "c" "b")] :root "a"}
          cycle {:rows [(row "a" "c") (row "b" "a") (row "c" "b")] :root "a"}]
      (is (valid-plan? chain (plan chain)))
      (is (not (valid-plan? chain (parent-first chain))))
      (is (not (valid-plan? chain (dropped-grandchildren chain))))
      (is (= ["c" "b" "a"] (plan cycle)))
      (is (> (count (no-cycle-guard cycle)) 3)))))

(deftest batch-plan-dedups-across-roots
  (let [rows [(row "a") (row "b" "a") (row "c" "b")]]
    (is (= ["c" "b" "a"] (kt/batch-plan rows ["b" "a"])))
    (is (= ["c" "b" "a"] (kt/batch-plan rows ["a" "b"])))
    (testing "the tree names the root each id was cancelled under"
      (is (= [{:id "c" :root "b" :parent "b"} {:id "b" :root "b" :parent "a"}
              {:id "a" :root "a"}]
             (kt/cancelled-tree rows ["b" "a"] ["c" "b" "a"]))))))
