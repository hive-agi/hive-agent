;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip-queue.reading
  "What the gate and the pump of the line (hive-agent.swarm.wip-queue) share:
   one reading of the host, who may start by it, and the places taken and given
   back. Every function takes the port of the line."
  (:require [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.wip :as wip]
            [hive-agent.swarm.wip-queue.places :as places]
            [hive-agent.swarm.wip-queue.rows :as rows]))

(defn observe!
  "One reading of the host: {:limits :snapshot :rows :parents :running :waiting
   :now}. :blind? when the registry cannot be read: who works is unknown then,
   and the host counts as full. Drops the reservations that ended. Call it
   under the lock."
  [{:keys [state* config snapshot rows wave-root? now-ms]}]
  (let [now    (now-ms)
        limits (wip/read-limits (config))
        rows   (rows)
        works? (into #{} (comp (filter (comp rows/at-work :slave/status)) (map :slave/id)) rows)
        state  (swap! state* places/standing works? now)]
    {:now      now
     :blind?   (nil? rows)
     :limits   limits
     :snapshot (snapshot)
     :parents  (rows/spawners rows)
     :present? (into #{} (map (comp kinship/canonical-id :slave/id)) rows)
     :running  (into (rows/lings-at-work limits wave-root? rows)
                     (comp (remove (comp works? :id)) (map :ling))
                     (vals (places/whole state)))
     :waiting  (:waiting state)}))

(defn reserve!
  "Hold a place for `request`: see `places/hold`. Call it under the lock."
  [{:keys [state*]} now starting? request]
  (swap! state* places/hold now starting? request))

(defn- held?
  "Did the host say that `request` cannot start before some time after `now`?"
  [now {:keys [not-before]}]
  (boolean (and not-before (< now not-before))))

(defn look
  "`wip/next-admitted` for the requests of `waiting` that the host does not hold
   back. The held ones keep waiting and take no place from the others. On a
   blind host all are held."
  [{:keys [limits snapshot now blind?] :as host} waiting]
  (let [{held true ready false} (group-by #(or blind? (held? now %)) waiting)]
    (update (wip/next-admitted limits snapshot (assoc host :waiting (vec ready)))
            :waiting into held)))
