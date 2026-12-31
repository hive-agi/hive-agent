;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.lifecycle.heap-sweep
  "Lifecycle module: the hive-dsl bounded-atom GLOBAL sweep scheduler.

   `start!` starts `(hive-dsl.bounded-atom/start-sweep-scheduler!
   {:interval-ms 60000})`; `stop!` stops it. The HiveAgentAddon record calls
   `start!` in initialize! and `stop!` in shutdown! — but ONLY stops the
   scheduler when THIS addon started it (see the started-it? return of start!),
   because the scheduler is JVM-GLOBAL and shared with hive-knowledge bounded
   atoms; stopping one another project depends on would starve its TTL eviction.

   Why the scheduler exists: the in-heap bounded registries — hive-knowledge
   similarity `signature-index-cache`, hive-agent event `ring-buffer/buffers`,
   and headless `session-registry` instances — all call `register-sweepable!`
   on construction, but their TTL eviction only fires when either (a) something
   calls bput!/bounded-swap! (eager enforce-capacity on write) or (b) this
   global scheduler sweeps them. A FULLY-IDLE registry that takes no further
   writes never sheds expired entries on its own — so without the scheduler the
   TTL half of every bound is inert. One scheduler covers the whole JVM.

   Degrades silently when hive-dsl is stripped from the classpath."
  (:require [hive-dsl.bounded-atom :as ba]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def ^:const sweep-interval-ms
  "Cadence for the global bounded-atom TTL sweep. 60s matches the transcript
   sweeper — frequent enough to bound idle registries, cheap (one pass over a
   handful of registered atoms each tick)."
  60000)

(defn start!
  "Idempotently start the bounded-atom global sweep scheduler. Returns true ONLY
   when THIS call started it (it was not already running) — so the caller knows
   it owns the scheduler and may `stop!` it later. The scheduler is JVM-GLOBAL
   and shared with hive-knowledge; never stop one you did not start. Never
   throws — a missing/stripped hive-dsl just warns and returns false."
  []
  (try
    (let [was-running? (boolean (:running? (ba/sweep-scheduler-status)))]
      (ba/start-sweep-scheduler! {:interval-ms sweep-interval-ms})
      (log/info "hive-agent: bounded-atom global sweep scheduler started"
                (ba/sweep-scheduler-status))
      (not was-running?))
    (catch Throwable t
      (log/warn "hive-agent: bounded-atom sweep scheduler start failed"
                {:error (ex-message t)})
      false)))

(m/=> start! [:=> [:cat] :boolean])

(defn stop!
  "Stop the bounded-atom global sweep scheduler. Call ONLY when `start!`
   returned true (we own it). Idempotent (no-op when not running). Never throws."
  []
  (try
    (ba/stop-sweep-scheduler!)
    (log/info "hive-agent: bounded-atom global sweep scheduler stopped")
    true
    (catch Throwable t
      (log/warn "hive-agent: bounded-atom sweep scheduler stop failed"
                {:error (ex-message t)})
      false)))

(m/=> stop! [:=> [:cat] :boolean])
