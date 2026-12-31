;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.lifecycle.transcript-tools
  "Lifecycle module for the SplitTranscriptStore embedding sweeper.

   `start!`:
     1. Loads `hive-agent.events.core` so `hive-agent.events.handlers`'s
        bottom-of-file `(defonce registered (register-all!))` fires and the
        `:transcript/embed-pending` handler is in the `hive.events` registry
        BEFORE the sweeper can dispatch any. (Incident 2026-05-08: a producer
        loaded without its handler → unbounded pending-row accumulation in
        Datalevin → JVM OOM, 12.6GB heap dump. Owning BOTH here prevents the
        spatial-separation failure the old manifest :lifecycle-addons set had.)
     2. Starts the embedding-status sweeper via
        `hive-agent.loop.transcript.sweeper/start!`.
   `stop!` stops the sweeper (idempotent).

   The `transcript` MCP tool-def is surfaced separately, via the HiveAgentAddon
   record's `tools` method (addon-core register-tool!s / deregister-tool!s it) —
   it is NOT installed here.

   Steps degrade silently when hive-mcp / hive-events are absent from the
   classpath."
  (:require [hive-agent.loop.transcript.sweeper :as sweeper]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(defn- ensure-handlers-registered!
  "Force-load `hive-agent.events.core` so `hive-agent.events.handlers`'s
   bottom-of-file `(defonce registered (register-all!))` fires. Without this,
   the sweeper would dispatch `:transcript/embed-pending` events that no handler
   claims — pending Datalevin rows then accumulate forever and OOM the JVM."
  []
  (try
    (require 'hive-agent.events.core)
    (catch Throwable t
      (log/warn "hive-agent: events.core load failed — sweeper will start anyway but :transcript/embed-pending will drop"
                {:error (ex-message t)}))))

(defn start!
  "Register the transcript event handlers, then start the embedding sweeper.
   Order matters: handlers MUST be registered before the sweeper dispatches.
   Returns the sweeper handle (for health/telemetry), or nil on failure."
  []
  (ensure-handlers-registered!)
  (try
    (when-let [handle (sweeper/start!)]
      (log/info "hive-agent: transcript sweeper started"
                {:interval-ms  (:interval-ms handle)
                 :age-ms       (:age-ms handle)
                 :max-attempts (:max-attempts handle)})
      handle)
    (catch Throwable t
      (log/warn "hive-agent: transcript sweeper start failed"
                {:error (ex-message t)})
      nil)))

(m/=> start!
  ;; The sweeper handle (a map carrying its cadence), or nil on failure.
  [:=> [:cat] [:maybe :map]])

(defn stop!
  "Stop the transcript embedding sweeper (hive-agent.loop.transcript.sweeper
   holds the singleton handle). Idempotent."
  []
  (try
    (sweeper/stop!)
    (log/info "hive-agent: transcript sweeper stopped")
    true
    (catch Throwable t
      (log/warn "hive-agent: transcript sweeper stop failed"
                {:error (ex-message t)})
      false)))

(m/=> stop! [:=> [:cat] :boolean])
