;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip-queue.rows
  "The swarm registry as the admission decision (hive-agent.swarm.wip) reads it:
   who works, for which swarm, and at what cost. Pure."
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.lineage :as lineage]
            [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.wip.limits :as limits]
            [hive-agent.swarm.wip.schema :as schema]
            [malli.core :as m]))

(def at-work
  "The states in which a ling takes a place."
  #{:spawning :starting :initializing :working :blocked})

(defn kind-of
  "A ling is a :reader only when it has presets and all of them are read-only."
  [{:keys [read-only-presets]} presets]
  (let [names (map #(if (keyword? %) (name %) (str %)) (if (string? presets) [presets] presets))]
    (if (and (seq names) (every? read-only-presets names)) :reader :builder)))

(def unknown-swarm
  "The one swarm of all whose spawner the host does not know. It is shared, so
   being unknown buys no share of its own."
  "unknown")

(defn swarm-of
  "The coordinator at the root of the spawners of `id`, or `unknown-swarm` when
   they end at none."
  [parents id]
  (let [root (or (first (peek (kinship/lineage parents id)))
                 (kinship/canonical-id id))]
    (if (str/starts-with? (str root) "coordinator") root unknown-swarm)))

(defn above
  "Every ling and coordinator above `id`."
  [parents id]
  (into [] cat (kinship/lineage parents id)))

(defn spawners
  "{ling who-spawned-it} of the registry `rows`, as the host recorded it. Never
   the `parent` a spawn names: that is routing and may be any agent."
  [rows]
  (lineage/slave-parents
   (map #(array-map :slave/id (:slave/id %) :slave/parent (:slave/spawned-by %)) rows)))

(defn lings-at-work
  "The registry `rows` that take a place, as the decision reads them. A
   coordinator and the root row of a wave are no lings."
  [limits wave-root? rows]
  (let [parents (spawners rows)]
    (into []
          (comp (filter (comp at-work :slave/status))
                (remove #(str/starts-with? (str (:slave/id %)) "coordinator"))
                (remove (comp wave-root? :slave/id))
                (map (fn [{:slave/keys [id presets]}]
                       {:id    (kinship/canonical-id id)
                        :swarm (swarm-of parents id)
                        :kind  (kind-of limits presets)})))
          rows)))

(def Rows [:maybe [:sequential :map]])

(m/=> kind-of [:=> [:cat limits/Limits :any] schema/Kind])
(m/=> swarm-of [:=> [:cat kinship/Parents [:maybe :string]] :string])
(m/=> above [:=> [:cat kinship/Parents [:maybe :string]] [:vector :string]])
(m/=> spawners [:=> [:cat Rows] kinship/Parents])
(m/=> lings-at-work [:=> [:cat limits/Limits ifn? Rows] [:vector schema/Ling]])
