;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.tools.swarm.jvm.summary (hive-mcp).

(ns hive-agent.swarm.tools.jvm.summary
  "Pure summary builders for JVM management operations."
  (:require [hive-agent.swarm.tools.jvm.memory :as memory]))

(defn- swarm-summary
  "Build swarm-specific summary from classified processes."
  [classified]
  (let [swarm-procs (filter :swarm-spawned classified)
        by-slave (group-by :swarm-slave-id swarm-procs)]
    {:total-swarm-spawned (count swarm-procs)
     :by-slave (into {}
                     (map (fn [[k v]]
                            [(or k "unknown")
                             {:count (count v)
                              :pids (map :pid v)}])
                          by-slave))}))

(defn- orphan-detection-summary
  "Build orphan detection summary."
  [all-classified true-orphans-only]
  (let [managed (filter :parent-is-claude all-classified)]
    {:mode (if true-orphans-only "true-orphans" "age-based")
     :truly-orphaned-count (count (filter :truly-orphaned all-classified))
     :managed-by-claude (count managed)}))

(defn- process-details
  "Extract relevant details from classified processes."
  [all-classified]
  (map #(select-keys % [:pid :ppid :type :etime :orphan :reason :age-minutes
                        :truly-orphaned :parent-alive :parent-comm :parent-is-claude
                        :swarm-spawned :swarm-slave-id :swarm-master-id :swarm-depth])
       all-classified))

(defn build-cleanup-summary
  "Build the summary map for a jvm_cleanup response from FACTS:
   {:all-procs :classified :all-classified :orphans :killed-pids
    :dry-run :swarm-only :min-age :true-orphans-only}."
  [{:keys [all-procs classified all-classified orphans killed-pids
           dry-run swarm-only min-age true-orphans-only]}]
  (let [by-type (group-by :type classified)]
    {:total-jvm-processes (count all-procs)
     :by-type (into {} (map (fn [[k v]] [(name k) (count v)]) by-type))
     :swarm (swarm-summary classified)
     :orphan-detection (orphan-detection-summary all-classified true-orphans-only)
     :orphans-found (count orphans)
     :orphan-pids (map :pid orphans)
     :dry-run dry-run
     :swarm-only-mode swarm-only
     :killed (if dry-run [] (or killed-pids []))
     :min-age-threshold min-age
     :details (process-details all-classified)}))

(defn- determine-status
  "Determine status keyword based on memory state before/after cleanup."
  [initial-high? final-high?]
  (cond
    (not initial-high?) :healthy
    (and initial-high? (not final-high?)) :recovered-after-cleanup
    :else :capacity-reached))

(defn build-resource-guard-summary
  "Build the summary map for a resource-guard response from FACTS:
   {:can-spawn :initial-mem :final-mem :threshold :min-available
    :initial-high? :final-high? :auto-clean :cleanup-dry :cleanup-data}."
  [{:keys [can-spawn initial-mem final-mem threshold min-available
           initial-high? final-high? auto-clean cleanup-dry cleanup-data]}]
  (let [orphans-killed (when cleanup-data (count (:killed cleanup-data)))]
    {:can-spawn can-spawn
     :memory {:initial initial-mem
              :final final-mem
              :threshold-percent threshold
              :min-available-mb min-available}
     :status (determine-status initial-high? final-high?)
     :cleanup (when cleanup-data
                {:ran true
                 :dry-run cleanup-dry
                 :orphans-found (:orphans-found cleanup-data)
                 :killed orphans-killed})
     :recommendation (memory/spawn-recommendation can-spawn auto-clean cleanup-dry)}))
