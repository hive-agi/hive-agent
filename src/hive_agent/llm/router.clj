;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.router
  "Multi-provider LLM router.

   Dispatches to the correct provider based on request params:
   - claude-* or anthropic/* model       → Anthropic (OAuth/API key)
   - Explicit :provider keyword           → OpenAICompat for that provider
   - 'provider:model' prefix in :model    → OpenAICompat (e.g. venice:qwen3-...)
   - Neither :provider nor :model         → the router's :default-model-fn
                                            (host config), then routed as above
   - Bare model / everything else         → OpenAICompat :openrouter

   v0.8.0 ISP refactor: a single OpenAICompatProvider handles all
   OpenAI-compatible endpoints (openrouter, venice, groq, together,
   fireworks, openai, ollama-compat). Adding a provider = one registry
   entry in hive-agent.llm.openrouter, zero router changes.

   v0.7.0 DIP refactor:
   - `LLMRouter` record satisfies `ILLMProvider` and `Lifecycle`.
   - Constructed via `hive-dsl.lifecycle/start!` in `hive-agent.init`.
   - Back-compat singleton shim retained for callers still using the
     top-level `chat-completion`/`chat-completion-stream` fns. Downstream
     refactor steps depend on the shim — DO NOT REMOVE without coordination.
   - No auto-init at ns load (reload-safe)."
  (:require [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.anthropic :as anthropic]
            [hive-agent.llm.chatgpt :as chatgpt]
            [hive-agent.llm.kimi :as kimi]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-dsl.lifecycle :as lc]
            [taoensso.timbre :as log]
            [hive-agent.llm.bedrock :as bedrock]
            [hive-agent.llm.vertex :as vertex]
            [hive-agent.provider.vendors :as vendors]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-agent.llm.gemini :as gemini]
            [hive-agent.llm.agy :as agy]))

;; =============================================================================
;; OpenAI-Compat Provider Wrapper
;; =============================================================================
;; One record serves every OpenAI-compatible provider — venice, openrouter,
;; groq, together, fireworks, openai, ollama-compat. The HTTP layer
;; (hive-agent.llm.openrouter) resolves the actual endpoint from request
;; params (:provider kw or 'provider:model' prefix). This is the core ISP
;; win: narrow protocol, narrow record, broad provider reach.

(defrecord OpenAICompatProvider []
  proto/ILLMProvider
  (chat-completion [_ params]
    (openrouter/chat-completion params))
  (chat-completion-stream [_ params]
    (openrouter/chat-completion-stream params)))

;; Back-compat alias — older callsites may reference OpenRouterProvider.
(def ->OpenRouterProvider ->OpenAICompatProvider)

;; =============================================================================
;; Model → Provider Routing
;; =============================================================================

(def ^:private provider-aliases
  "Explicit :provider keyword -> the provider key it addresses. :google is the
   spelling Gemini's vendor table also accepts. :agy and :antigravity address
   Gemini through the Antigravity CLI login (hive-agent.llm.agy)."
  {:anthropic   :anthropic
   :chatgpt     :chatgpt
   :kimi        :kimi
   :gemini      :gemini
   :google      :gemini
   :agy         :agy
   :antigravity :agy
   :bedrock     :bedrock
   :vertex      :vertex})

(def ^:private model-route-table
  "A `provider:model` (or `provider/model`) routing prefix -> the provider key
   it addresses. Order matters: the first matching prefix wins, and a bare id
   matches none of them."
  [[#"^claude-"        :anthropic]
   [#"^anthropic/"    :anthropic]
   [#"^chatgpt[:\/]"  :chatgpt]
   [#"^kimi[:\/]"     :kimi]
   [#"^(gemini|google)[:\/]" :gemini]
   [#"^(agy|antigravity)[:\/]" :agy]])

(defn- router-method
  "The provider key an explicit :provider names, or nil when none is named."
  [provider]
  (let [k (some-> provider keyword)]
    (when k (get provider-aliases k :openai-compat))))

(defn- model-route
  "The provider key MODEL's routing prefix addresses, or nil for a bare id."
  [model]
  (when (string? model)
    (some (fn [[prefix key]] (when (re-find prefix model) key)) model-route-table)))

(defn resolve-provider-key
  "Determine top-level provider key (:anthropic, :chatgpt, :kimi, :gemini,
   :agy, :bedrock, :vertex, or :openai-compat) from request params. Explicit
   :provider keyword routes through :openai-compat unless it names one of the
   dedicated providers."
  [{:keys [provider model]}]
  (or (router-method provider)
      (model-route model)
      :openai-compat))

(defn with-default-model
  "PARAMS with :model set to DEFAULT-MODEL when the request names neither a
   :provider nor a :model, so routing then follows the default's own prefix
   (venice:, kimi:, chatgpt:, claude-...). Any other request is returned
   unchanged. Pure."
  [params default-model]
  (if (and (nil? (:provider params))
           (let [m (:model params)] (or (nil? m) (and (string? m) (str/blank? m))))
           (string? default-model)
           (not (str/blank? default-model)))
    (assoc params :model default-model)
    params))

(defn host-default-model
  "The host's primary model, from the same source the agent loop uses:
   config.edn [:models :default-model] > env AGENT_DEFAULT_MODEL >
   `hive-agent.config/default-model`. nil when that namespace cannot load."
  []
  (try
    (when-let [f (requiring-resolve 'hive-agent.config/resolve-default-model)]
      (f))
    (catch Throwable e
      (log/warn "llm router: no host default model" {:error (ex-message e)})
      nil)))

(defn known-provider-keys
  "Every :provider keyword a request or a wave member may name: the keys of
   the effective OpenAI-compatible registry (seed plus host config) plus
   :anthropic, :chatgpt, :kimi, :gemini, :bedrock, and :vertex."
  []
  (into #{:anthropic :chatgpt :kimi :gemini :bedrock :vertex}
        (keys (openrouter/effective-registry))))

(defn- lookup-provider
  [providers k]
  (or (get providers k)
      (throw (ex-info (str "No LLM provider registered for: " k)
                      {:provider k :available (keys providers)}))))

;; =============================================================================
;; LLMRouter — ILLMProvider + Lifecycle Component
;; =============================================================================

(defn- request-provider
  "Construct a cloud provider only for this request when it has its own
   credential map. Never mutate the router's default provider instances."
  [providers k params]
  (if-let [cred (:llm-cred params)]
    (case k
      :bedrock (bedrock/make-provider cred)
      :vertex  (vertex/make-provider cred)
      (lookup-provider providers k))
    (lookup-provider providers k)))

(def ^:private keeps-llm-cred
  "Providers that read `:llm-cred` themselves. Bedrock and Vertex build a
   provider from it; Gemini reads an OAuth token out of it and otherwise picks
   the API-key shim. Every other provider gets the param stripped before it
   reaches the wire."
  #{:bedrock :vertex :gemini})

(defn- invoke-provider
  "Keep cloud credential failures out of the loop's error rail. Neither the
   original exception nor its data is safe to propagate or log."
  [providers params stream?]
  (let [k (resolve-provider-key params)]
    (if (contains? #{:bedrock :vertex} k)
      (try
        (let [provider (request-provider providers k params)
              request  (dissoc params :llm-cred)]
          (if stream?
            (proto/chat-completion-stream provider request)
            (proto/chat-completion provider request)))
        (catch Throwable _
          (throw (ex-info "Cloud LLM request failed" {:provider k}))))
      (let [provider (request-provider providers k params)
            request  (cond-> params
                       (not (keeps-llm-cred k)) (dissoc :llm-cred))]
        (if stream?
          (proto/chat-completion-stream provider request)
          (proto/chat-completion provider request))))))

(defrecord LLMRouter [providers state]
  proto/ILLMProvider
  (chat-completion [this params]
    (invoke-provider providers
                     (with-default-model params (some-> (:default-model-fn this) (apply [])))
                     false))
  (chat-completion-stream [this params]
    (invoke-provider providers
                     (with-default-model params (some-> (:default-model-fn this) (apply [])))
                     true))

  lc/Lifecycle
  (start! [this]
    (when (= :started @state)
      (throw (ex-info "LLMRouter already started" {:state @state})))
    (reset! state :started)
    this)
  (stop! [this]
    (reset! state :stopped)
    this))

(defn ->llm-router
  "Construct an unstarted `LLMRouter`.

   Options (map):
     :providers        map of {provider-key ILLMProvider}. Merged over defaults.
     :default-model-fn 0-arg fn returning the model a request gets when it
                       names neither :provider nor :model. Defaults to
                       `host-default-model`. A nil return leaves the request
                       unchanged.

   Call `hive-dsl.lifecycle/start!` to activate.

   :agy is installed but kept out of `known-provider-keys`: it serves one-shot
   text completions, never a ling's tool loop, so no backend may claim it."
  ([] (->llm-router {}))
  ([{:keys [providers default-model-fn]
     :or   {default-model-fn host-default-model}}]
   (let [defaults {:openai-compat (->OpenAICompatProvider)
                   :anthropic     (anthropic/make-provider)
                   :chatgpt       (chatgpt/make-provider)
                   :kimi          (kimi/make-provider)
                   :gemini        (gemini/make-provider)
                   :agy           (agy/make-provider)
                   :bedrock       (bedrock/make-provider)
                   :vertex        (vertex/make-provider)}]
     (assoc (->LLMRouter (merge defaults providers) (atom :stopped))
            :default-model-fn default-model-fn))))

(defn direct-oauth-provider-keys
  "Sources served by the direct API OAuth router, not the CLI runtime: the
   vendor table's :substrate/oauth-direct sources that this router installs a
   provider for. Bedrock and Vertex are installed but key-only."
  []
  (set/intersection (vendors/direct-oauth-sources vendors/seed-table)
                    (set (keys (:providers (->llm-router))))))

;; =============================================================================
;; Back-Compat Singleton Shim  (DEPRECATED — do not use from new code)
;; =============================================================================
;;
;; Old callers `require` this ns and invoke the top-level `chat-completion` /
;; `chat-completion-stream` fns. We lazily construct a singleton router on
;; first call and log a one-time deprecation warning. Downstream refactor
;; steps still rely on this shim — removal is coordinated separately.

(def ^:private lazy-router
  "Lazily-started process-level router for back-compat shim callers.
   `def` (not `defonce`) + `delay` means a ns-reload re-creates the
   delay, giving tests a fresh router without needing a reset atom."
  (delay
    (log/warn "[llm/router] DEPRECATED: top-level chat-completion called."
              "Inject an LLMRouter via the :llm-router parameter instead."
              "This shim will be removed in a future release.")
    (lc/start! (->llm-router))))

(defn chat-completion
  "DEPRECATED shim — prefer injecting an `LLMRouter` via DI.
   Non-streaming chat completion via a lazily-started process router."
  [params]
  (proto/chat-completion @lazy-router params))

(defn chat-completion-stream
  "DEPRECATED shim — prefer injecting an `LLMRouter` via DI.
   Streaming chat completion via a lazily-started process router."
  [params]
  (proto/chat-completion-stream @lazy-router params))

;; Re-export for legacy loop/core compatibility.
(def parse-response openrouter/parse-response)

;; =============================================================================
;; Legacy API (kept as no-ops for source compatibility)
;; =============================================================================

(defn register-provider!
  "DEPRECATED: no-op in the DI model. Pass `:providers` to `->llm-router`
   instead. Retained only so legacy callsites still compile."
  [_key _provider]
  nil)

(defn init-providers!
  "DEPRECATED: no-op. The old auto-init atom has been replaced by
   `->llm-router` + `hive-dsl.lifecycle/start!`. Retained only so legacy
   callsites still compile."
  []
  nil)
