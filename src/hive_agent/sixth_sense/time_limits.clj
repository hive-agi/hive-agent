;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.time-limits
  "What a ling's lease has left, put where its coordinator already looks: the
   rows of `ss pulse` and the block a spawn answer carries.

   Pure. `entries` are the live leases (hive-agent.loop.budget.ledger/entries);
   a ling without one gains nothing."
  (:require [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.swarm.kinship :as kinship]
            [hive-agent.loop.run-context :as run-context]))

(defn with-limits
  "Pulse wire `rows` with \"turns-left\", \"minutes-left\" for a run with a clock,
   and \"context\" {\"size\" \"window\" \"share\"}, how full the run is, for a loop
   that tells it; at `now` (epoch ms)."
  [rows entries now]
  (mapv (fn [row]
          (let [{:keys [budget* context]} (get entries (get row "agent"))]
            (if-let [budget (some-> budget* deref)]
              (let [minutes (ledger/minutes-left budget now)]
                (cond-> (assoc row "turns-left" (budget/remaining budget))
                  minutes (assoc "minutes-left" minutes)
                  context (assoc "context" (run-context/->wire (context)))))
              row)))
        rows))

(def fresh-ms
  "A lease started this recently belongs to the spawn being answered."
  60000)

(defn just-spawned
  "{agent-id minutes-left} of the lings `caller` started within `fresh-ms`
   before `now`, or nil when it started none that has a clock."
  [entries caller now]
  (let [caller (kinship/canonical-id caller)]
    (not-empty
     (into {}
           (keep (fn [[id {:keys [budget* parent-id]}]]
                   (let [budget  @budget*
                         started (get-in budget [:time :time/started-at])]
                     (when (and caller started
                                (= caller (kinship/canonical-id parent-id))
                                (< (- (budget/now-ms budget now) (long started)) (long fresh-ms)))
                       [id (ledger/minutes-left budget now)]))))
           entries))))
