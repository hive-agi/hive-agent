;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.schema
  "Malli value objects for ling-wave orchestration.

   `:provider` is deliberately left as an open `:keyword` rather than an enum.
   The OpenAI-compatible set is REGISTRY-driven (openrouter, venice, groq,
   together, fireworks, openai, ollama-compat, …) and grows without touching
   this namespace; pinning it here would create the second vocabulary this
   sweep keeps removing. Only `:anthropic` is named, because it is the one
   provider the planner treats specially.

   That special case is the domain rule worth stating out loud: an Anthropic
   member MUST carry an explicit `:profile`. Anthropic OAuth resolves against a
   process-singleton credential store, so a 401 force-refresh on an unset
   profile mutates the shared default and disturbs every other default-profile
   ling in the same wave. OpenAI-compat providers key auth per request and are
   exempt. `planner/validate-wave-spec` enforces it; `AnthropicMemberOk` is the
   same rule as a schema."
  (:require [hive-agent.swarm.wave-spec :as ws]
            [hive-dsl.adt :as adt]
            [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; Strategy — derived from the ADT
;; =============================================================================

(def WaveStrategy
  (into [:enum] (sort (adt/type-variants :WaveStrategy))))

(def wave-strategies (set (rest WaveStrategy)))

(def default-strategy
  "Mirrors wave-spec/default-strategy so a contract can reference it."
  ws/default-strategy)

;; =============================================================================
;; Inbound — the spec a caller writes
;; =============================================================================

(def ProviderSpec
  "One entry in a wave spec's :providers. `:count` expands to that many
   members; everything else is carried through onto each of them."
  [:map {:closed false}
   [:provider :keyword]
   [:count {:optional true} [:maybe [:int {:min 1}]]]
   [:profile {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]])

(def WaveSpec
  "What a caller hands the planner. :task and :tasks are both optional here
   because which one is required depends on the strategy — :replicate wants a
   single :task, :spread wants :tasks — and the planner owns that dispatch."
  [:map {:closed false}
   [:providers [:vector ProviderSpec]]
   [:task {:optional true} [:maybe :string]]
   [:tasks {:optional true} [:maybe [:vector :string]]]
   [:strategy {:optional true} [:maybe WaveStrategy]]
   [:allow-shared-profile? {:optional true} [:maybe :boolean]]])

(def AnthropicMemberOk
  "The planner's safety guard as a schema: a member is acceptable unless it is
   an :anthropic member with no :profile."
  [:fn {:error/message "anthropic member must carry an explicit :profile"}
   (fn [{:keys [provider profile]}]
     (or (not= :anthropic provider) (some? profile)))])

;; =============================================================================
;; Outbound — what the planner and the launcher produce
;; =============================================================================

(def MemberDescriptor
  "A per-member spawn descriptor: one ProviderSpec with :count expanded away."
  [:map {:closed false}
   [:provider :keyword]
   [:profile {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]])

(def WaveHandle
  "The immutable handle for a launched wave. `:size` is redundant with
   `(count :members)` by construction — pinned by swarm.schema-test."
  [:map {:closed false}
   [:wave-id :any]
   [:members [:vector :any]]
   [:size :int]])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.swarm/strategy      WaveStrategy
   :hive-agent.swarm/provider-spec ProviderSpec
   :hive-agent.swarm/wave-spec     WaveSpec
   :hive-agent.swarm/member        MemberDescriptor
   :hive-agent.swarm/handle        WaveHandle})

(reg/register-all! registered)
