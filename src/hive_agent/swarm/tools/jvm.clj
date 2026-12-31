;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.tools.swarm.jvm (hive-mcp).

(ns hive-agent.swarm.tools.jvm
  "JVM process management and resource guard tools for orphan cleanup and OOM prevention."
  (:require [hive-agent.swarm.response :refer [mcp-error mcp-json]]
            [clojure.data.json :as json]
            [clojure.java.shell :as shell]
            [taoensso.timbre :as log]
            [hive-agent.swarm.tools.jvm.classifier :as classifier]
            [hive-agent.swarm.tools.jvm.orphan :as orphan]
            [hive-agent.swarm.tools.jvm.memory :as memory]
            [hive-agent.swarm.tools.jvm.summary :as summary] [hive-dsl.result :refer [rescue]]))

(defn- kill-orphans!
  "Kill orphan processes, returning list of killed PIDs."
  [orphans]
  (doseq [{:keys [pid]} orphans]
    (try
      (shell/sh "kill" pid)
      (catch Exception e
        (log/warn "Failed to kill PID" pid ":" (.getMessage e)))))
  (map :pid orphans))

(defn handle-jvm-cleanup
  "Find and optionally kill orphaned JVM processes."
  [{:keys [min_age_minutes dry_run keep_types swarm_only true_orphans_only]}]
  (try
    (let [min-age (or min_age_minutes 30)
          dry-run (if (nil? dry_run) true dry_run)
          keep-types-set (set (or keep_types ["shadow-cljs" "leiningen"]))
          swarm-only (boolean swarm_only)
          true-orphans-only (if (nil? true_orphans_only) true true_orphans_only)

          all-procs (classifier/find-jvm-processes)
          all-parents (classifier/get-all-process-parents)
          classified (->> all-procs
                          (map classifier/classify-jvm-process)
                          (map #(orphan/enrich-with-parent-info % all-parents)))

          working-procs (if swarm-only
                          (filter :swarm-spawned classified)
                          classified)

          all-classified (orphan/identify-orphans working-procs
                                                  :protected-types keep-types-set
                                                  :true-orphans-only true-orphans-only
                                                  :min-age-minutes min-age)

          orphans (filter :orphan all-classified)

          killed-pids (when (and (not dry-run) (seq orphans))
                        (kill-orphans! orphans))

          result (summary/build-cleanup-summary
                  {:all-procs all-procs
                   :classified classified
                   :all-classified all-classified
                   :orphans orphans
                   :killed-pids killed-pids
                   :dry-run dry-run
                   :swarm-only swarm-only
                   :min-age min-age
                   :true-orphans-only true-orphans-only})]

      (mcp-json result))
    (catch Exception e
      (mcp-error (str "Error during JVM cleanup: " (.getMessage e))))))

(defn- cleanup-data
  "The parsed cleanup report when CLEANUP-RESULT is an MCP envelope carrying
   JSON, else nil."
  [cleanup-result]
  (when cleanup-result
    (rescue nil (json/read-str (:text cleanup-result) :key-fn keyword))))

(defn- memory-after-cleanup
  "The memory usage after a cleanup that killed ORPHANS-KILLED processes:
   re-read once the killed processes had half a second to exit, else the
   initial reading."
  [initial-mem cleanup-data orphans-killed]
  (if (and cleanup-data (pos? (or orphans-killed 0)))
    (do (Thread/sleep 500)
        (memory/get-memory-usage))
    initial-mem))

(defn handle-resource-guard
  "Check system resources and auto-clean orphaned JVMs if memory is high."
  [{:keys [ram_threshold min_available_mb auto_cleanup cleanup_dry_run]}]
  (try
    (let [threshold (or ram_threshold 80)
          min-available (or min_available_mb 2048)
          auto-clean (if (nil? auto_cleanup) true auto_cleanup)
          cleanup-dry (if (nil? cleanup_dry_run) false cleanup_dry_run)

          initial-mem (memory/get-memory-usage)

          _ (when (:error initial-mem)
              (throw (Exception. (str "Cannot read memory: " (:error initial-mem)))))

          initial-high? (memory/memory-high? initial-mem threshold min-available)

          cleanup-result (when (and initial-high? auto-clean)
                           (log/info "Memory high (" (:percent-used initial-mem) "%), running jvm_cleanup...")
                           (handle-jvm-cleanup {:dry_run cleanup-dry
                                                :true_orphans_only true}))

          cleanup-report (cleanup-data cleanup-result)

          orphans-killed (when cleanup-report (count (:killed cleanup-report)))
          final-mem (memory-after-cleanup initial-mem cleanup-report orphans-killed)

          final-high? (memory/memory-high? final-mem threshold min-available)

          result (summary/build-resource-guard-summary
                  {:can-spawn (not final-high?)
                   :initial-mem initial-mem
                   :final-mem final-mem
                   :threshold threshold
                   :min-available min-available
                   :initial-high? initial-high?
                   :final-high? final-high?
                   :auto-clean auto-clean
                   :cleanup-dry cleanup-dry
                   :cleanup-data cleanup-report})]

      (mcp-json result))
    (catch Exception e
      (mcp-error (str "Resource guard error: " (.getMessage e))))))
