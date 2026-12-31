;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.pack
  "`ss pack`: reads what is known about a lead's children and answers
   hive-agent.swarm.pack/summary of it. Reads only, consumes no sense.

   No single source knows every child: the host registry forgets a killed ling,
   the ledger holds live runs only and the sense log is bounded. So the parents
   are the union of all sources, and the surest one wins (`parents-of`).

   A parent is the one a spawn NAMES (:slave/parent), because its reports go
   there. Who really made the spawn call (:slave/spawned-by) is not read."
  (:require [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.sixth-sense.lineage :as lineage]
            [hive-agent.sixth-sense.pack.sources :as sources]
            [hive-agent.swarm.pack :as pack]
            [malli.core :as m]))

(defn note
  "What every text says about its own reach."
  [lead]
  (str "This pack follows the parent a spawn names: a ling spawned under another parent than "
       lead " is not in it. Ends are remembered since the host started, so an older child can "
       "be missing, a killed one above all."))

(defn- beat-parents
  "{ling parent} as the pulse heard it."
  [beats]
  (into {} (keep (fn [{:beat/keys [agent parent]}] (when parent [agent parent]))) beats))

(defn parents-of
  "{child parent} of all sources, the surest last: what a ling's shouts said, the
   spawn queue, the finished runs, the registry, the live leases."
  [{:keys [senses beats queue spawners registry leases]}]
  (merge {}
         (lineage/sense-parents senses)
         (beat-parents beats)
         (into {} (keep (fn [{:keys [id parent]}] (when parent [id parent]))) queue)
         spawners
         (lineage/slave-parents (:rows registry))
         (ledger/parent-links leases)))

(defn- cards-of [rows]
  (into {} (keep (fn [{:slave/keys [id kanban-task-id]}]
                   (when kanban-task-id [(str id) (str kanban-task-id)])))
        rows))

(def ^:private dead-statuses
  "Registry statuses of a ling the host gave up. One that finished rests as :idle."
  #{:zombie :terminated :dead :killed :orphaned})

(defn- dead-of
  "{ling status} of the registry `rows` that the host holds for dead."
  [rows]
  (into {} (keep (fn [{:slave/keys [id status alive?]}]
                   (let [status (some-> status keyword)]
                     (when (or (false? alive?) (dead-statuses status))
                       [(str id) (name (or status :not-alive))]))))
        rows))

(defn default-port
  ":sources (hive-agent.sixth-sense.pack.sources) and :now-ms."
  []
  {:sources (sources/default-sources)
   :now-ms  #(System/currentTimeMillis)})

(defn pack
  "The summary of the children of `lead`. A source that gives no answer within a
   second is named in it, and the pack then calls itself incomplete."
  [{:keys [sources now-ms]} lead]
  (let [{:keys [values failed]}                              (sources/read-all sources)
        {:keys [registry leases beats senses runs asks queue]} values
        now (now-ms)]
    (pack/summary
     {:lead       lead
      :now        now
      :parents    (parents-of values)
      :known      (concat (keys leases) (map :beat/agent beats) (map :sense/agent senses) (keys runs))
      :senses     senses
      :runs       runs
      :leases     (mapv (fn [[id entry]] (ledger/lease-row id entry now)) leases)
      :beats      beats
      :asks       asks
      :queue      queue
      :cards      (cards-of (:rows registry))
      :dead       (dead-of (:rows registry))
      :wave-roots (:wave-roots registry)
      :incomplete failed
      :note       (note lead)})))

(m/=> pack [:=> [:cat :map :string] pack/Summary])
