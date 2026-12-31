;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.well-known
  "Pluggable OAuth flow registry for Anthropic auth surfaces.

   A 'flow' is the resolved tuple
     (provider, scope-policy) → (authorize-url, token-url, client-id,
                                  scopes, description)
   that determines which Anthropic OAuth surface a login targets and
   what scopes it requests.

   Stratified Design / DDD:

     Provider axis      — 'where the user authorizes'
                          (claude.ai vs console.anthropic.com)
     ScopePolicy axis   — 'what scopes to request'
                          (see hive-agent.auth.scope-policy)
     Flow registry      — composition of the two axes; sugar keywords
                          like :claude-ai-inference-only resolve to
                          (provider × policy) without duplication.

   Sugar keys (the public surface — used by login!, mcp-tool, oauth):

     :claude-ai                — Pro/Max consumer, full scopes
     :claude-ai-inference-only — Pro/Max consumer, narrowed scope
                                 (long-TTL precedent from openclaude)
     :console                  — developer/API tier, full scopes
     :console-inference-only   — developer/API tier, narrowed scope

   Adding a new sugar key = adding one row in `flow-key->dimensions`.
   Adding a new provider = adding one row in `providers`. Adding a new
   ScopePolicy variant = touching only hive-agent.auth.scope-policy.

   SOLID:

     SRP — this ns owns flow assembly only; scope strings live in
           scope-policy, FSM lives in fsm.
     OCP — new (provider × policy) combinations require zero changes
           to the compose-flow body.
     DIP — depends on the ScopePolicy abstraction, not literal scopes.

   Selection (callers): `(login! {:flow :claude-ai-inference-only})`
   or `(login! {:flow :console})`. Default flow is `:claude-ai`."
  (:require [hive-agent.auth.scope-policy :as sp]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-agent.auth.schema :as schema]))

;; =============================================================================
;; Wire constants — token endpoint + Claude Code's public client id
;; =============================================================================

(def claude-code-public-client-id
  "9d1c250a-e61b-44d9-88ed-5944d1962f5e")

(def claude-token-url
  "https://platform.claude.com/v1/oauth/token")

;; =============================================================================
;; Provider axis — pure data
;; =============================================================================

(def ^:private providers
  "Where the user authorizes. Pure data — what changes when Anthropic
   publishes a new auth surface (e.g. Console gets its own client-id,
   Pro/Max moves to a new domain). The token-url + client-id are
   currently shared across providers (legacy Claude Code parity); when
   that splits, lift them into per-provider entries."
  {:claude-ai
   {:authorize-url    "https://claude.ai/oauth/authorize"
    :description-base "Claude.ai consumer (Pro/Max) — subscription billing"}

   :console
   {:authorize-url    "https://console.anthropic.com/oauth/authorize"
    :description-base "console.anthropic.com developer/API tier"}})

(defn providers-keys
  "Vector of registered provider keys — for inputSchema enums + tests."
  []
  (vec (keys providers)))

(m/=> providers-keys [:=> [:cat] [:vector :keyword]])

;; =============================================================================
;; Composition — provider × policy → flow-config
;; =============================================================================

(def FlowConfig
  "One resolved flow: (provider × policy) tuple plus the wire fields a
   login needs. :policy holds a ScopePolicy ADT value; :scopes is the
   scope vector the authorize URL requests."
  [:map
   [:provider :keyword]
   [:policy :map]
   [:authorize-url :string]
   [:token-url :string]
   [:client-id :string]
   [:scopes [:vector :string]]
   [:description :string]])

(defn ^:private description-suffix
  "Append a short policy descriptor to the provider's description-base.
   Pure — no I/O, no side effects."
  [policy-kw]
  (case policy-kw
    :scope/full           ""
    :scope/inference-only " — inference-only narrowed scope (long-TTL precedent)"
    :scope/custom         " — custom scope vector"))

(m/=> description-suffix [:=> [:cat :keyword] :string])

(defn ^:private compose-flow
  "Pure composition: (provider-key, ScopePolicy) → flow-config map.
   The single point where the two axes converge — adding a new
   provider or scope policy variant changes one input here, never
   the body."
  [provider-key policy]
  (let [{:keys [authorize-url description-base]} (get providers provider-key)
        scopes    (sp/scopes-for policy)
        policy-kw (sp/policy-keyword policy)]
    {:provider      provider-key
     :policy        policy
     :authorize-url authorize-url
     :token-url     claude-token-url
     :client-id     claude-code-public-client-id
     :scopes        scopes
     :description   (str description-base (description-suffix policy-kw))}))

(m/=> compose-flow [:=> [:cat :keyword sp/ScopePolicySchema] FlowConfig])

;; =============================================================================
;; Sugar registry — flat keyword → (provider, policy) dimensions
;; =============================================================================

(def ^:private flow-key->dimensions
  "Sugar keyword → {:provider :policy}. Adding a row here adds a flow
   without touching compose-flow's body. The matrix is intentionally
   not full Cartesian — only combinations we want to expose are listed."
  {:claude-ai                {:provider :claude-ai :policy sp/full}
   :claude-ai-inference-only {:provider :claude-ai :policy sp/inference-only}
   :console                  {:provider :console   :policy sp/full}
   :console-inference-only   {:provider :console   :policy sp/inference-only}})

(def flows
  "Public registry — sugar-keyword → flow-config. Auto-derived from
   `flow-key->dimensions`; do NOT modify directly."
  (into {} (for [[k {:keys [provider policy]}] flow-key->dimensions]
             [k (compose-flow provider policy)])))

(def default-flow :claude-ai)

;; =============================================================================
;; Resolution — sugar OR explicit dimensions
;; =============================================================================

(defn flow-config
  "Resolve a sugar flow keyword to its flow-config. Returns hive-dsl.result.

   Refuses unknown keys with `:auth.flow/unknown` rather than nil-ing
   silently — matches the strict-boundary convention in
   hive-agent.auth.credential-store."
  [flow-key]
  (if-let [cfg (get flows flow-key)]
    (r/ok cfg)
    (r/err :auth.flow/unknown
           {:flow      flow-key
            :available (vec (keys flows))})))

(m/=> flow-config [:=> [:cat :keyword] [:or [:map [:ok FlowConfig]] schema/Err]])

(defn resolve-explicit
  "Compose a flow-config from an explicit (provider, policy) pair.
   Returns hive-dsl.result.

   ENTRY POINT — kept public with no in-tree caller on purpose. `compose-flow`
   and `flow-key->dimensions` are private and the sugar matrix is deliberately
   not full Cartesian, so this is the ONLY way to reach a (provider x policy)
   combination that has no sugar key — every :scope/custom policy included.
   Removing it removes the capability, not just a call site.

   params:
     :provider  — keyword from `(providers-keys)`
     :policy    — ScopePolicy ADT value (see hive-agent.auth.scope-policy)"
  [{:keys [provider policy]}]
  (cond
    (not (contains? providers provider))
    (r/err :auth.provider/unknown
           {:provider  provider
            :available (providers-keys)})

    (nil? (:adt/variant policy))
    (r/err :auth.policy/invalid
           {:reason   "policy must be a ScopePolicy ADT value"
            :received policy})

    :else
    (r/ok (compose-flow provider policy))))

(m/=> resolve-explicit
     [:=> [:cat [:map [:provider :keyword] [:policy :any]]]
      [:or [:map [:ok FlowConfig]] schema/Err]])
