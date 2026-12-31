;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.pack.chain
  "A chain of resumed runs is one child of a pack.

   A resume gets a new name (hive-agent.loop.park-owner) and counts on from the
   turns of the run it continues. So the newest run speaks for the chain, its
   turns are the highest count of the chain and not the sum, and a parked run
   that was continued waits for nothing. Pure."
  (:require [clojure.string :as str]
            [hive-agent.loop.park-owner :as park-owner]
            [malli.core :as m]))

(def ^:private max-named
  "Earlier runs one row names."
  3)

(defn- run-order [id]
  [(:generation (park-owner/root+generation id) 0) (count id) id])

(defn- continues?
  "Does run `later` continue run `id`, and not the other way round?"
  [id later]
  (and (park-owner/resumed-from? id later) (not (park-owner/resumed-from? later id))))

(defn- first-run
  "The earliest of `ids` that `id` continues, or `id`."
  [ids id]
  (first (sort-by run-order (cons id (filter #(park-owner/resumed-from? % id) ids)))))

(defn- stem
  "What the names of one chain have in common at least."
  [id]
  (re-find #"^.+?(?=-w|-r\d|$)" id))

(defn chains
  "`rows` grouped into the chains they form. Two that run at once are no chain,
   whatever their names say."
  [rows]
  (for [[_ near] (group-by (comp stem :agent) rows)
        :let     [ids (mapv :agent near)]
        [_ runs] (group-by #(first-run ids (:agent %)) near)
        chain    (if (< 1 (count (filter #(= :running (:outcome %)) runs)))
                   (map vector runs)
                   [runs])]
    chain))

(defn- newest
  "The run that speaks for `runs`: one that runs now, else one that waits to
   start, else the one that ended or was heard last. The names decide only between
   runs of the same moment. A run without any time is the newest, so that no
   better one hides it, unless another run continues it."
  [runs]
  (let [ids        (map :agent runs)
        continued? (fn [{:keys [agent]}] (boolean (some (partial continues? agent) ids)))
        time-of    (fn [run] (or (:ended-at run) (if (continued? run) 0 Long/MAX_VALUE)))]
    (last (sort-by (juxt #(= :running (:outcome %)) (comp boolean :queued) time-of
                         (complement continued?) (comp run-order :agent))
                   runs))))

(defn- counted [n words] (str n " " words (when (not= 1 n) "s")))

(defn- chain-facts
  "What a reader must know of the `earlier` runs. A parked one only waited."
  [earlier]
  (let [parked (filter #(= :parked (:outcome %)) earlier)
        others (remove #(= :parked (:outcome %)) earlier)
        more   (count (drop max-named others))]
    (cond-> []
      (seq others) (conj (str "continues "
                              (str/join ", " (map #(str (:agent %) " (" (name (:outcome %)) ")")
                                                  (take max-named others)))
                              (when (pos? more) (str " and " more " more"))))
      (seq parked) (conj (str "resumed after " (counted (count parked) "parked run"))))))

(defn merge-runs
  "The one row of the chain `runs`. :earlier is {run id outcome} of the others."
  [runs]
  (let [head    (newest runs)
        earlier (sort-by (comp run-order :agent) (remove #(= (:agent head) (:agent %)) runs))
        turns   (keep :turns runs)
        card    (some :card (cons head (reverse earlier)))]
    (cond-> head
      card          (assoc :card card)
      (seq turns)   (assoc :turns (reduce max turns))
      (seq earlier) (-> (assoc :earlier (into {} (map (juxt :agent :outcome)) earlier))
                        (update :facts into (chain-facts earlier))))))

(m/=> chains [:=> [:cat [:sequential [:map [:agent :string]]]] [:sequential [:sequential :map]]])
