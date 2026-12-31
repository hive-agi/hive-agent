;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wave-spec
  "L0 data for a ling-wave: the closed WaveStrategy ADT plus builder helpers
   for the per-member descriptor and the launched-wave handle. No effects."
  (:require [hive-dsl.adt :refer [defadt]]))

(defadt WaveStrategy
  "How a wave's task(s) map onto its provider members."
  :wave/replicate    ;; one task — every member runs it
  :wave/spread       ;; K tasks round-robined across members
  :wave/zip)         ;; providers zipped 1:1 with tasks

(def default-strategy :wave/replicate)

(defn ->strategy
  "Coerce a strategy keyword (or nil) into a WaveStrategy ADT value."
  [k]
  (wave-strategy (or k default-strategy)))

(defn ->handle
  "Build the immutable handle for a launched wave."
  [wave-id members]
  {:wave-id wave-id
   :members (vec members)
   :size    (count members)})
