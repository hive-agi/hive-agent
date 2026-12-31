;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.init
  "Extension initializer — constructs and drives hive-agent's first-class
   hive-mcp IAddon (`hive-agent.addon/HiveAgentAddon`).

   Loader entry points (hive-mcp.extensions.loader):
   - `init-as-addon!`     (zero-arg) — Step 3 PRIMARY: construct the record,
                                       register-addon!, init-addon! \"hive.agent\".
   - `->hive-agent-addon` (1-arg)    — Step 4 fallback: the manifest
                                       `:addon/init-fn` ctor; returns a fresh
                                       IAddon record for (ctor config).
   - `init!`              (zero-arg) — standalone / legacy: init-as-addon! when
                                       addon-core resolves, else proto/initialize!
                                       directly.

   Migrated from hive-di `defmanifest` (2026-07-05, ticket HAGENT-IADDON-P8):
   the four manifest steps (lifecycle requires → extension register-many! →
   bridge install! → headless register) now live in
   `HiveAgentAddon.initialize!` / `.shutdown!`, giving real teardown + health.

   This ns hard-requires NOTHING from hive-mcp (only timbre) — everything is
   reached via requiring-resolve — so requiring `hive-agent.init` never pulls
   hive-mcp onto the classpath. The IAddon record itself (hive-agent.addon)
   is the sole compile-time hive-mcp consumer.

   Architecture unchanged: ling-only / agentic-loop; provider-agnostic headless backend
   (the internal LLMRouter handles anthropic OAuth, openrouter, venice, groq …
   behind one backend at priority 10)."
  (:require [taoensso.timbre :as log]
            [hive-agent.host.hive-mcp :as host-adapter]
            [malli.core :as m]))

(defn- try-resolve [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

;; =============================================================================
;; LLM Router Factory (v0.7.0 DIP) — registered as the :ag/llm-router extension
;; =============================================================================
;; Referenced by hive-agent.addon/extension-specs under :ag/llm-router.

(defn start-llm-router!
  "Construct and start a new `LLMRouter` component via `hive-dsl.lifecycle`.
   Returns a started router. Nil when the classpath strips dependencies."
  []
  (let [->router (try-resolve 'hive-agent.llm.router/->llm-router)
        start!   (try-resolve 'hive-dsl.lifecycle/start!)]
    (if (and ->router start!)
      (start! (->router))
      (do (log/warn "hive-agent start-llm-router!: deps missing"
                    {:->router? (some? ->router)
                     :lifecycle-start!? (some? start!)})
          nil))))

(m/=> start-llm-router!
  ;; The started LLMRouter record, or nil on a stripped classpath. The record
  ;; type is reached through requiring-resolve, so it is named by shape only.
  [:=> [:cat] [:maybe [:and :map [:fn {:error/message "a record"} record?]]]])

;; =============================================================================
;; IAddon construction + loader entry points
;; =============================================================================

(defn ->hive-agent-addon
  "Manifest `:addon/init-fn` constructor (loader Step 4). Returns a fresh
   HiveAgentAddon IAddon record. 1-arg (config) per
   hive-mcp.addons.manifest/init-from-manifest! `(ctor config)`."
  [_config]
  (if-let [ctor (try-resolve 'hive-agent.addon/->addon)]
    (ctor)
    (throw (ex-info "hive-agent.addon/->addon unresolved — is hive-mcp on the classpath?"
                    {:ns 'hive-agent.addon}))))

(def ^:private AddonRecord
  "A fresh HiveAgentAddon (reached through requiring-resolve, so by shape)."
  [:and {:gen/schema :nil :gen/fmap (fn [_] (->hive-agent-addon {}))}
   :map
   [:fn {:error/message "a record"} record?]])

(m/=> ->hive-agent-addon [:=> [:cat :any] AddonRecord])

(defn init-as-addon!
  "Loader Step 3 PRIMARY entry (zero-arg). Construct the record, register it in
   hive-mcp's addon-core, and initialize it. Returns a NON-NIL map (with :total)
   on success, so the loader marks this ns successful and does NOT also fire the
   Step-4 fallback. Returns nil when addon-core is unresolvable (→ init! then
   falls back to a direct proto/initialize!).

   Also installs the host-runtime adapter: this fn runs INSIDE the host process,
   which is the only moment the process can be injected. Installing before the
   addon-core check means a host whose addon-core is missing still lends its
   NATS connection."
  []
  (host-adapter/install!)
  (let [rec         (->hive-agent-addon {})
        register!   (try-resolve 'hive-mcp.addons.core/register-addon!)
        init-addon! (try-resolve 'hive-mcp.addons.core/init-addon!)]
    (if (and register! init-addon!)
      (do (register! rec)
          (let [res (init-addon! "hive.agent" {})]
            (log/info "hive-agent: registered as IAddon via addon-core"
                      {:success? (:success? res)})
            {:total 1 :addon "hive.agent" :result res}))
      (do (log/warn "hive-agent: addon-core unresolved — deferring to init! direct path")
          nil))))

(m/=> init-as-addon!
  [:=> [:cat] [:maybe [:map [:total [:= 1]] [:addon [:= "hive.agent"]] [:result :any]]]])

(defn init!
  "Standalone / legacy zero-arg entry. Prefer addon-core (init-as-addon!); when
   hive-mcp addon-core is unavailable, construct the record and drive
   `proto/initialize!` directly so a bare host still self-wires."
  []
  (or (init-as-addon!)
      (let [rec         (->hive-agent-addon {})
            initialize! (try-resolve 'hive-mcp.addons.protocol/initialize!)]
        (when initialize! (initialize! rec {}))
        {:total 1 :addon "hive.agent" :standalone true})))

(m/=> init!
  [:=> [:cat] [:map [:total [:= 1]] [:addon [:= "hive.agent"]]]])
