;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.host.hive-mcp
  "The hive-mcp adapter for `hive-agent.host.ports/IHostRuntime`.

   THE ONE PLACE in hive-agent that names a hive-mcp namespace for a RESOURCE
   (as opposed to an optional integration call), and it does so by late symbol
   resolution — so hive-agent compiles, tests and ships without hive-mcp on the
   classpath, and picks the connection up only when it is actually running
   inside that host.

   Every lookup is fresh: the host reconnects, and a cached Connection would
   hand out a dead socket after the first outage."
  (:require [hive-agent.host.ports :as host]
            [taoensso.timbre :as log]))

(def ^:private connection-var
  "The host var holding the live NATS Connection atom. Private in hive-mcp; the
   adapter is the only reader, which is the point of quarantining it here."
  'hive-mcp.nats.client/connection)

(defn- resolve-connection
  "Deref the host's connection var, or nil.

   `requiring-resolve` THROWS when the namespace is absent (the standalone
   case), so absence is rescued to nil rather than allowed to surface as a
   failure of the caller's own work."
  []
  (try
    (when-let [v (requiring-resolve connection-var)]
      (let [held (deref v)]
        (if (instance? clojure.lang.IDeref held) (deref held) held)))
    (catch Throwable _ nil)))

(defn ->adapter
  "An IHostRuntime backed by the live hive-mcp process."
  []
  (reify host/IHostRuntime
    (nats-connection [_] (resolve-connection))))

(defn install!
  "Install the hive-mcp host adapter, then let the host fill the swarm's
   hive-spi port slots with its own adapters. Called from hive-agent's addon
   init; safe to call in a JVM with no hive-mcp: the runtime adapter answers
   nil and the swarm ports keep their noops."
  []
  (host/install! (->adapter))
  (try
    (when-let [install-swarm-adapters! (requiring-resolve 'hive-mcp.swarm.adapters.boot/install-all!)]
      (install-swarm-adapters!))
    (catch Throwable _ nil))
  (log/debug "hive-agent: hive-mcp host adapter installed")
  :installed)
