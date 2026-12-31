;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.host.ports
  "The seam between hive-agent and whatever PROCESS is hosting it.

   hive-agent runs as an addon inside a host JVM (today: hive-mcp) and needs a
   few things only that process owns — chiefly the live NATS Connection the
   ling-wave counts on. Reaching for them by namespace makes the host a
   COMPILE-TIME dependency of the addon, which inverts the relationship: the
   host loads the addon, not the other way round.

   So the runtime need is a PORT, and the host is injected. `install!` is called
   once from the addon's init, inside the host process; every other namespace
   asks this one and gets nil when nothing is installed.

   Contract: no method throws, absence is nil. A standalone hive-agent (tests,
   CLI, a different host) runs on the Noop and degrades exactly as it does when
   the host is up but NATS is disconnected — a branch every caller already has."
  (:require [taoensso.timbre :as log]))

(defprotocol IHostRuntime
  "Process-owned resources the addon may borrow."
  (nats-connection [this]
    "The host's live io.nats.client.Connection, or nil when disconnected."))

(def noop-host
  "The degraded host: owns nothing, answers nil, never throws."
  (reify IHostRuntime
    (nats-connection [_] nil)))

(defonce ^:private -host (atom nil))

(defn install!
  "Register `host` as the process this addon is running inside. Idempotent by
   overwrite — the last installer wins, which is what a re-init should do."
  [host]
  (when-not (satisfies? IHostRuntime host)
    (throw (ex-info "install! expects an IHostRuntime" {:host (type host)})))
  (reset! -host host)
  (log/debug "hive-agent: host runtime installed" (type host))
  host)

(defn uninstall!
  "Forget the installed host. For tests and for a clean addon shutdown."
  []
  (reset! -host nil))

(defn installed?
  "True when a host has been injected."
  []
  (some? @-host))

(defn current
  "The installed host, or the Noop."
  []
  (or @-host noop-host))

;; =============================================================================
;; Facade — what callers use
;; =============================================================================

(defn live-nats-connection
  "The host's live NATS Connection, or nil.

   nil is the normal answer in a standalone JVM and when the host's connection
   is down; callers must treat it as 'no bus', never as an error."
  []
  (nats-connection (current)))
