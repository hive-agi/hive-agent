;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.claim.waits
  "The wait-for graph of parked claim requests, and its cycles.

   Facts are {:key claim-key :agent id} maps: `held` says who holds a key,
   `waiting` says who is parked on one. Agent A is blocked by agent B when A
   waits on a key B holds. A deadlock is a cycle of that relation.

   Pure: every function takes the facts and answers from them."
  (:require [clojure.core.logic :as l]
            [clojure.core.logic.pldb :as pldb]))

(def Fact
  [:map
   [:key :string]
   [:agent :any]
   [:at {:optional true} [:maybe :int]]])

;; =============================================================================
;; Relations
;; =============================================================================

(pldb/db-rel holds ^:index key agent)
(pldb/db-rel waits ^:index agent key)

(defn graph
  "The logic database for `held` and `waiting` facts."
  [held waiting]
  (as-> (pldb/db) db
    (reduce (fn [db {:keys [key agent]}] (pldb/db-fact db holds key agent)) db held)
    (reduce (fn [db {:keys [key agent]}] (pldb/db-fact db waits agent key)) db waiting)))

;; =============================================================================
;; Goals
;; =============================================================================

(defn blocked-byo
  "Goal: `a` waits on a key that a different agent `b` holds."
  [a b]
  (l/fresh [k]
    (waits a k)
    (holds k b)
    (l/!= a b)))

(defn- patho
  "Goal: `path` is the agents after `from` on a simple blocked-by walk that
   ends at `to`. `seen` is the ground list of agents already walked."
  [from to seen path]
  (l/fresh [mid]
    (blocked-byo from mid)
    (l/conde
      [(l/== mid to)
       (l/conso mid '() path)]
      [(l/!= mid to)
       (l/nafc l/membero mid seen)
       (l/fresh [seen' tail]
         (l/conso mid seen seen')
         (l/conso mid tail path)
         (patho mid to seen' tail))])))

;; =============================================================================
;; Queries
;; =============================================================================

(defn blocked-by
  "The set of agents `agent` is directly blocked by."
  [db agent]
  (set (pldb/with-db db
         (l/run* [b] (blocked-byo agent b)))))

(defn- canonical
  "`cycle` rotated so its least agent (by string) comes first."
  [cycle]
  (let [n (count cycle)
        k (first (sort-by #(str (nth cycle %)) (range n)))]
    (vec (take n (drop k (concat cycle cycle))))))

(defn cycles-through
  "Every simple blocked-by cycle through `agent`, each as a vector of agents
   in wait order starting at `agent`: each waits on the next, the last on the
   first."
  [db agent]
  (->> (pldb/with-db db
         (l/run* [path] (patho agent agent (list agent) path)))
       (map (fn [path] (vec (cons agent (butlast path)))))
       distinct
       vec))

(defn deadlocks
  "Every distinct deadlock among `held` and `waiting`, each a canonical cycle."
  [held waiting]
  (let [db (graph held waiting)]
    (->> (distinct (map :agent waiting))
         (mapcat #(cycles-through db %))
         (map canonical)
         distinct
         vec)))

(defn would-deadlock
  "The cycle that parking `agent` on `keys` would close, or nil."
  [held waiting agent keys]
  (let [parked (into (vec waiting) (map (fn [k] {:key k :agent agent})) keys)]
    (first (cycles-through (graph held parked) agent))))

;; =============================================================================
;; Policy
;; =============================================================================

(defn victim
  "The agent of `cycle` that yields: the one holding the fewest keys, then
   the one that began waiting last, then the greatest name."
  [cycle held waiting]
  (let [held-n (frequencies (map :agent held))
        since  (reduce (fn [m {:keys [agent at]}]
                         (if at (update m agent (fnil max at) at) m))
                       {}
                       waiting)]
    (->> cycle
         (sort-by str #(compare %2 %1))
         (sort-by (fn [a] [(get held-n a 0) (- (long (get since a 0)))]))
         first)))
