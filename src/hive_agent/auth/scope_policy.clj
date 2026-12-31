;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.scope-policy
  "ScopePolicy — pure value object (DDD) describing what OAuth scopes
   the user wants to request.

   Layer 1 of the auth stack: no I/O, no protocols. The well-known
   registry composes (provider × policy) into a flow-config; this ns
   owns the *policy* axis only.

   Variants (closed sum):

     :scope/full            All default scopes (org:create_api_key,
                            user:profile, user:inference). Required for
                            full Claude Code feature set including the
                            API-key creation surface.

     :scope/inference-only  Narrow scope (user:inference). Cross-clone
                            precedent (openclaude inferenceOnly): the
                            auth server may issue a longer-TTL refresh
                            token in exchange for the narrower grant.
                            Cannot create API keys; cannot read profile.

     :scope/custom          Caller-supplied scope vector. Escape hatch
                            for future provider extensions.

   SOLID/DDD alignment:

     SRP   — answers exactly one question: given a policy, what scope
             strings should the authorize URL request?
     OCP   — adding a new policy = adding one variant + one branch.
     LSP   — every policy returns a non-empty vec<string?>.
     ISP   — separated from provider config (where to authorize) so
             callers can choose policy independent of authorize-url.
     DIP   — well-known.clj depends on this abstraction (ScopePolicy +
             scopes-for), not on hardcoded scope strings.
     DDD   — ScopePolicy is a value object: immutable, equality by
             value, no identity, behavior via pure resolver."
  (:require [hive-dsl.adt :refer [defadt adt-case]]
            [malli.core :as m]))

;; =============================================================================
;; Scope vectors — pure data, slowest-changing
;; =============================================================================

(def ^:private full-scopes
  "Default scope set — matches Claude Code's authorize URL surface."
  ["org:create_api_key" "user:profile" "user:inference"])

(def ^:private inference-only-scopes
  "Narrowed scope — matches openclaude's inferenceOnly precedent.
   The auth server may grant a longer-TTL refresh token because the
   narrower scope reduces blast radius on credential leak."
  ["user:inference"])

;; =============================================================================
;; ADT — closed sum of supported policies
;; =============================================================================

(defn ^:private valid-scope-vec?
  "Predicate for :scope/custom :scopes — non-empty seq of strings."
  [v]
  (and (sequential? v) (seq v) (every? string? v)))

(def ScopePolicySchema
  "Malli view of a ScopePolicy value: the ADT map, dispatched on its
   variant. :scope/custom carries its scope strings: scope-policy does not
   enforce valid-scope-vec? at construction, so an empty or list-valued
   :scopes is a value callers can hold."
  [:multi {:dispatch :adt/variant}
   [:scope/full [:map [:adt/variant [:= :scope/full]] [:adt/type [:= :ScopePolicy]]]]
   [:scope/inference-only [:map [:adt/variant [:= :scope/inference-only]] [:adt/type [:= :ScopePolicy]]]]
   [:scope/custom [:map [:adt/variant [:= :scope/custom]] [:adt/type [:= :ScopePolicy]]
                   [:scopes [:sequential :string]]]]])

(m/=> valid-scope-vec? [:=> [:cat :any] [:maybe :boolean]])

(defadt ScopePolicy
  "Closed sum of supported scope policies. Constructed via
   (scope-policy :scope/full {}) etc."
  [:scope/full           {}]
  [:scope/inference-only {}]
  [:scope/custom         {:scopes valid-scope-vec?}])

;; =============================================================================
;; Resolver — pure
;; =============================================================================

(defn scopes-for
  "Pure resolver: ScopePolicy → vec<string?>.

   Returns the scope vector the authorize URL should request. Total —
   exhaustive over ScopePolicy variants (adt-case enforces at compile
   time). For :scope/custom, returns the caller-provided vector."
  [policy]
  (adt-case ScopePolicy policy
    :scope/full           full-scopes
    :scope/inference-only inference-only-scopes
    :scope/custom         (vec (:scopes policy))))

(m/=> scopes-for [:=> [:cat ScopePolicySchema] [:vector :string]])

(defn policy-keyword
  "Return the variant keyword for a ScopePolicy value (e.g. :scope/full).
   Convenience for telemetry payloads — avoids leaking the ADT shape
   into observers."
  [policy]
  (:adt/variant policy))

(m/=> policy-keyword [:=> [:cat [:maybe :map]] [:maybe :keyword]])

;; =============================================================================
;; Pre-constructed sentinels — for fixtures + registry composition
;; =============================================================================

(def full
  "Sentinel value for the full-scope policy. Stateless variant — safe
   to share."
  (scope-policy :scope/full {}))

(def inference-only
  "Sentinel value for the inference-only policy."
  (scope-policy :scope/inference-only {}))

(def stateless-policies
  "Vector of pre-constructed sentinel policies for the two stateless
   variants. The source of truth for well-known's compose-flow registry."
  [full inference-only])
