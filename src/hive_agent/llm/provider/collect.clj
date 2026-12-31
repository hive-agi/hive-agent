;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.provider.collect
  "Provider COLLECT stratum: the ONLY provider namespace that reads the world.

   Two worlds, both optional. The host config and secret store are reached by
   soft resolution, so this namespace — and everything above it — loads on a
   vanilla classpath with no hive-mcp. The environment is read directly.

   Every function here RETURNS what it found and decides nothing.
   `hive-agent.llm.provider-strata-test` gates that no sibling stratum names
   hive-mcp or the environment.")

(defn- host-fn
  "Soft-resolve a host var. nil when hive-mcp is absent or fails to load."
  [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn config-providers
  "The host config's :llm-providers map, or nil when hive-mcp is not on the
   classpath or holds no such map."
  []
  (when-let [g (host-fn 'hive-mcp.config.core/get-config-value)]
    (let [m (try (g "llm-providers") (catch Throwable _ nil))]
      (when (map? m) m))))

(defn stored-secret
  "A secret from hive-mcp's hive-di-backed store (secrets.edn / pass: entries).
   nil when the store is unavailable, so the env fallback still works."
  [secret-key]
  (when secret-key
    (when-let [g (host-fn 'hive-mcp.config.core/get-secret)]
      (try (g secret-key) (catch Throwable _ nil)))))

(defn env-value
  "The value of one environment variable, or nil."
  [env-var]
  (when env-var (System/getenv env-var)))

(defn present-env-vars
  "Those of `env-vars` that hold a value right now."
  [env-vars]
  (into #{} (filter #(some? (System/getenv %))) env-vars))
