;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.lifecycle.spawn-mode
  "Lifecycle module: contributes the `:hive-agent` spawn-mode keyword to
   hive-mcp's spawn-mode registry.

   hive-mcp source contains zero references to `:hive-agent` — the keyword +
   its metadata are addon-contributed via `register!` (same pattern as
   hive-tmux registers `:tmux`). The HiveAgentAddon record calls `register!` in
   initialize! and `unregister!` in shutdown! (OCP: hive-agent passes its own
   keyword to the generic register-mode!/deregister-mode! seams)."
  (:require [taoensso.timbre :as log]
            [malli.core :as m]))

(defn- try-resolve [sym]
  (try (requiring-resolve sym)
       (catch Throwable _ nil)))

(defn register!
  "Register :hive-agent as a spawn-mode in hive-mcp's registry.
   Idempotent (re-register replaces silently). No-op if hive-mcp not loaded."
  []
  (when-let [reg-mode! (try-resolve 'hive-mcp.agent.spawn-mode-registry/register-mode!)]
    (reg-mode! :hive-agent
               {:description     "Provider-agnostic agentic loop (hive-agent addon)"
                :requires-vessel? false
                :io-model        :api
                :slot-limit      nil
                :mcp?            true
                :alias-of        nil
                :capabilities    #{:dispatch :kill :stdin :stdout-ring
                                   :multi-provider :tool-use :cost-tracking}})
    (log/info "hive-agent: registered :hive-agent spawn-mode in hive-mcp")
    :hive-agent))

(m/=> register! [:=> [:cat] [:maybe [:= :hive-agent]]])

(defn unregister!
  "Deregister the :hive-agent spawn-mode from hive-mcp's registry.
   Idempotent; no-op if hive-mcp not loaded."
  []
  (when-let [dereg-mode! (try-resolve 'hive-mcp.agent.spawn-mode-registry/deregister-mode!)]
    (dereg-mode! :hive-agent)
    (log/info "hive-agent: deregistered :hive-agent spawn-mode from hive-mcp")
    :hive-agent))

(m/=> unregister! [:=> [:cat] [:maybe [:= :hive-agent]]])
