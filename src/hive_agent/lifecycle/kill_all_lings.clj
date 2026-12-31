;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.lifecycle.kill-all-lings
  "Kill-all-lings shutdown hook (priority 100 — subprocess band).

   Moved from hive-mcp.system.shutdown.kill-all-lings in task c1: hive-mcp
   owns the IShutdownHook protocol + registry; hive-agent owns this
   concretion and registers it via IAddon.init! (loading this ns triggers
   the defonce auto-register below).

   Priority 100 places this hook after Olympus WS (10, external services
   band) and before NATS (200+), ensuring subprocess lings are terminated
   before the messaging backbone is torn down."
  (:require [hive-spi.lifecycle.ports :as lifecycle]
            [hive-spi.lifecycle.registry :as reg]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; KillAllLings — priority 100 (subprocess band)
;; =============================================================================

(defrecord KillAllLings []
  lifecycle/IShutdownHook
  (shutdown-priority [_] 100)
  (shutdown-name     [_] "lings/kill-all")
  (shutdown!         [_ _ctx]
    ;; All cross-ns lookups via requiring-resolve to preserve the zero
    ;; compile-time addon-dep rule. Any nil resolve → graceful log, no throw.
    (let [get-all-slaves (try
                           (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-all-slaves)
                           (catch Throwable _ nil))
          find-ling      (try
                           (requiring-resolve 'hive-mcp.agent.ling.spawn/find-ling)
                           (catch Throwable _ nil))
          kill!-fn       (try
                           (requiring-resolve 'hive-mcp.agent.protocol/kill!)
                           (catch Throwable _ nil))]
      (if (and get-all-slaves find-ling kill!-fn)
        (let [slaves (try (get-all-slaves) (catch Throwable _ nil))
              ids    (keep :slave/id slaves)
              killed (atom 0)
              errors (atom [])]
          (doseq [id ids]
            (try
              (when-let [ling (find-ling id)]
                (kill!-fn ling)
                (swap! killed inc))
              (catch Throwable t
                (swap! errors conj {:id id :error (.getMessage t)}))))
          (log/info "lings/kill-all finished"
                    {:killed @killed :errors (count @errors)}))
        (log/warn "lings/kill-all: resolve failed, nothing killed"
                  {:get-all-slaves (some? get-all-slaves)
                   :find-ling      (some? find-ling)
                   :kill!          (some? kill!-fn)})))))

;; =============================================================================
;; Registration
;; =============================================================================

(defn start!
  "Register the kill-all-lings shutdown hook (priority 100, subprocess band).
   Idempotent — same shutdown-name overwrites. Called by the HiveAgentAddon
   record's initialize!."
  []
  (reg/register-shutdown! "lings/kill-all" (->KillAllLings))
  "lings/kill-all")

(m/=> start! [:=> [:cat] [:= "lings/kill-all"]])

(defn stop!
  "Unregister the kill-all-lings shutdown hook by its stable name. Idempotent.
   Called by the HiveAgentAddon record's shutdown!."
  []
  (reg/unregister-shutdown! "lings/kill-all"))

(m/=> stop!
  ;; Whatever the hive-spi registry's unregister answers (nil today).
  [:=> [:cat] :any])
