;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.schema
  "Malli value objects for the LLM wire seam — the bottom stratum the readers,
   the codec and the integrity verifier all sit on.

   Two vocabularies, deliberately distinct:

   CANONICAL — the internal OpenRouter/OpenAI shape (`Role`, `ToolCall`,
   `CanonicalMessage`). Modelled permissively and OPEN: producers add keys the
   codec ignores. These schemas describe the KEYWORD-KEYED spelling; string-keyed
   producers are equally legal at runtime and are read through
   `hive-agent.llm.message`, whose tolerance is a property of the readers rather
   than something a malli map schema can state.

   WIRE — what the Anthropic Messages API accepts (`WireRole`, `ContentBlock`,
   `WireMessage`, `AnthropicBody`). Modelled CLOSED and tight, because this is
   the vocabulary a provider validates. Two production defects are encoded here
   as types: `WireRole` admits only user/assistant (system is hoisted to a
   top-level parameter, tool is folded into a user message), and `WireMessage`
   requires a non-empty content vector.

   Registered under `:hive-agent.llm/*` in the hive-spi composite registry so the
   codec, the tests and any downstream projection name one schema, not a copy."
  (:require [hive-spi.schema.registry :as reg]
            [malli.util :as mu]))

;; =============================================================================
;; Canonical vocabulary — internal OpenRouter/OpenAI shape
;; =============================================================================

(def Role
  "A role the canonical (pre-wire) message format admits."
  [:enum "user" "assistant" "system" "tool"])

(def known-roles
  "Role set, derived from `Role` so the two cannot drift."
  (set (rest Role)))

(def ToolCall
  "An OpenAI-shaped tool call as it arrives on an assistant message."
  [:map {:closed false}
   [:id :string]
   [:type {:optional true} :string]
   [:function [:map {:closed false}
               [:name :string]
               [:arguments {:optional true} [:maybe :string]]]]])

(def CanonicalMessage
  "One message in the internal format. Open: the kernel, the tool bridge and
   transcript replay each decorate messages with keys the codec ignores."
  [:map {:closed false}
   [:role Role]
   [:content {:optional true} [:maybe [:or :string [:vector :map]]]]
   [:tool_calls {:optional true} [:vector ToolCall]]
   [:tool_call_id {:optional true} :string]])

(def CanonicalHistory
  "A message array in the internal format."
  [:vector CanonicalMessage])

;; =============================================================================
;; Wire vocabulary — Anthropic Messages API
;; =============================================================================

(def WireRole
  "A role the Anthropic messages array admits. `system` is hoisted to a
   top-level parameter and `tool` is folded into a user message, so conversion
   can only ever emit these two."
  [:enum "user" "assistant"])

(def CacheControl
  "Prompt-caching breakpoint marker. `:ttl` is absent for the 5-minute default
   and \"1h\" for the extended lifetime, which also needs the extended-cache-ttl
   beta header on the request."
  [:map {:closed true}
   [:type [:= "ephemeral"]]
   [:ttl {:optional true} [:enum "5m" "1h"]]])

(def TextBlock
  [:map {:closed true}
   [:type [:= "text"]]
   [:text :string]
   [:cache_control {:optional true} CacheControl]])

(def ToolUseBlock
  [:map {:closed true}
   [:type [:= "tool_use"]]
   [:id [:maybe :string]]
   [:name [:maybe :string]]
   [:input :any]
   [:cache_control {:optional true} CacheControl]])

(def ToolResultBlock
  [:map {:closed true}
   [:type [:= "tool_result"]]
   [:tool_use_id [:maybe :string]]
   [:content :string]
   [:cache_control {:optional true} CacheControl]])

(def ContentBlock
  "A block on the Anthropic wire, dispatched on its :type."
  [:multi {:dispatch :type}
   ["text" TextBlock]
   ["tool_use" ToolUseBlock]
   ["tool_result" ToolResultBlock]])

(def WireMessage
  "One message on the Anthropic wire. The `:min 1` is load-bearing: a message
   carrying no content blocks is rejected by the API."
  [:map {:closed true}
   [:role WireRole]
   [:content [:vector {:min 1} ContentBlock]]])

(def ConversionResult
  "What `openrouter->anthropic-messages` yields: the hoisted system text, the
   per-message parts it was joined from, and the wire-shaped message array.
   `:system-texts` keeps the system prompt's SEAM, which the joined string
   destroys: a part flagged `:stable?` is byte-identical from turn to turn and
   earns a cache breakpoint the volatile parts behind it must not evict."
  [:map {:closed true}
   [:system [:maybe :string]]
   [:system-texts [:vector [:map {:closed true}
                            [:text :string]
                            [:stable? :boolean]]]]
   [:messages [:vector WireMessage]]])

(def SystemBlock
  "A system prompt block. Carries the same cache marker as a text block."
  [:map {:closed true}
   [:type [:= "text"]]
   [:text :string]
   [:cache_control {:optional true} CacheControl]])

(def AnthropicBody
  "A built Anthropic Messages API request body. Open — the transport adds
   `:stream` and callers may pass provider extras. The `:min 1` on `:messages`
   is load-bearing: a request with no messages is rejected by the API."
  [:map {:closed false}
   [:model [:maybe :string]]
   [:max_tokens :int]
   [:messages [:vector {:min 1} WireMessage]]
   [:system {:optional true} [:vector SystemBlock]]
   [:tools {:optional true} [:vector :map]]
   [:temperature {:optional true} number?]
   [:top_p {:optional true} number?]
   [:stop_sequences {:optional true} [:vector :string]]])

(def ToolPairDiagnosis
  "Read-only account of tool_use/tool_result pairing over a message array.
   `:balanced?` false means the array is a 400 risk. Id samples are capped."
  [:map {:closed true}
   [:message-count :int]
   [:tool-call-ids :int]
   [:tool-result-ids :int]
   [:dangling-calls [:vector :string]]
   [:orphan-results [:vector :string]]
   [:balanced? :boolean]])

;; =============================================================================
;; Wire vocabulary — OpenAI-compatible providers
;; =============================================================================

(def OpenAIMessage
  "One message on an OpenAI-compatible wire. Unlike Anthropic, this protocol
   carries `system` and `tool` as first-class roles and accepts a null content
   on an assistant turn that is only making tool calls — so the canonical shape
   travels almost unchanged, and `Role` is the right enum."
  [:map {:closed false}
   [:role Role]
   [:content {:optional true} [:maybe [:or :string [:vector :map]]]]
   [:tool_calls {:optional true} [:vector ToolCall]]
   [:tool_call_id {:optional true} :string]])

(def OpenAIBody
  "A built OpenAI-compatible request body. OPEN, and every field beyond
   :model/:messages optional, because the provider registry's `:field-allowlist`
   quirk (Gemini, Mistral strict-mode) legitimately strips keys from the body
   before it is sent."
  [:map {:closed false}
   [:model :string]
   [:messages [:vector {:min 1} OpenAIMessage]]
   [:stream {:optional true} :boolean]
   [:tools {:optional true} [:vector :map]]
   [:temperature {:optional true} number?]
   [:max_tokens {:optional true} :int]
   [:top_p {:optional true} number?]])

;; =============================================================================
;; Wire vocabulary — hosted families (Bedrock, Vertex)
;; =============================================================================

(def BuilderParams
  "What a provider body builder is handed: the canonical request params. OPEN,
   and only :messages required, because each builder reads its own extras and
   messages may arrive keyword- or string-keyed."
  [:map {:closed false}
   [:messages [:sequential :map]]
   [:model {:optional true} [:maybe :string]]
   [:tools {:optional true} [:maybe [:sequential :map]]]
   [:temperature {:optional true} [:maybe number?]]
   [:max_tokens {:optional true} [:maybe :int]]
   [:top_p {:optional true} [:maybe number?]]])

(def AnthropicPassthroughBody
  "An Anthropic Messages body as a cloud passthrough sends it (Claude on Bedrock
   InvokeModel, Claude on Vertex): the URL carries the model, so :model is
   absent, and the host's :anthropic_version is mandatory."
  (-> AnthropicBody
      (mu/dissoc :model)
      (mu/assoc :anthropic_version :string)))

(def ConverseContentBlock
  "One Bedrock Converse content block: text, a tool use or a tool result."
  [:or
   [:map {:closed false} [:text [:maybe :string]]]
   [:map {:closed false}
    [:toolUse [:map {:closed false}
               [:toolUseId [:maybe :string]]
               [:name [:maybe :string]]
               [:input :any]]]]
   [:map {:closed false}
    [:toolResult [:map {:closed false}
                  [:toolUseId [:maybe :string]]
                  [:content [:vector :map]]]]]])

(def ConverseMessage
  "One message on the Bedrock Converse wire. System is hoisted and tool results
   ride on a user turn, so only these two roles appear."
  [:map {:closed false}
   [:role WireRole]
   [:content [:vector ConverseContentBlock]]])

(def ConverseBody
  "A built Bedrock Converse request body. The model travels in the URL."
  [:map {:closed false}
   [:messages [:vector ConverseMessage]]
   [:system {:optional true} [:vector [:map {:closed false} [:text [:maybe :string]]]]]
   [:inferenceConfig {:optional true} :map]
   [:toolConfig {:optional true} [:map {:closed false} [:tools [:vector :map]]]]])

(def GeminiPart
  "One Gemini `parts` entry. Open and every field optional: a part is a text
   block, a `:functionCall` the model made, a `:functionResponse` answering
   one, or a `:thought` text block. `:thoughtSignature` rides on a
   `:functionCall` part and must be replayed verbatim on the next turn
   (Gemini 2.5/3 reject a tool result whose call lost its signature)."
  [:map {:closed false}
   [:text {:optional true} :string]
   [:thought {:optional true} :boolean]
   [:thoughtSignature {:optional true} [:maybe :string]]
   [:functionCall {:optional true}
    [:map {:closed false}
     [:name {:optional true} [:maybe :string]]
     [:args {:optional true} :any]]]
   [:functionResponse {:optional true}
    [:map {:closed false}
     [:name {:optional true} [:maybe :string]]
     [:response {:optional true} :any]]]])

(def GeminiContent
  "One Gemini `contents` entry. Tool traffic rides as `:functionCall` /
   `:functionResponse` parts (`GeminiPart`), not flattened into text."
  [:map {:closed false}
   [:role [:enum "user" "model"]]
   [:parts [:vector GeminiPart]]])

(def GeminiBody
  "A built Gemini `generateContent` request body."
  [:map {:closed false}
   [:contents [:vector GeminiContent]]
   [:systemInstruction {:optional true}
    [:map {:closed false} [:parts [:vector [:map {:closed false} [:text :string]]]]]]
   [:tools {:optional true} [:vector :map]]
   [:generationConfig {:optional true} :map]])

;; =============================================================================
;; Registry — one name per schema, reachable by qualified keyword
;; =============================================================================

(def registered
  "Qualified-keyword names for the schemas shared across the seam."
  {:hive-agent.llm/role                       Role
   :hive-agent.llm/tool-call                  ToolCall
   :hive-agent.llm/canonical-message          CanonicalMessage
   :hive-agent.llm/canonical-history          CanonicalHistory
   :hive-agent.llm/wire-role                  WireRole
   :hive-agent.llm/content-block              ContentBlock
   :hive-agent.llm/wire-message               WireMessage
   :hive-agent.llm/conversion-result          ConversionResult
   :hive-agent.llm/anthropic-body             AnthropicBody
   :hive-agent.llm/tool-pair-diagnosis        ToolPairDiagnosis
   :hive-agent.llm/openai-message             OpenAIMessage
   :hive-agent.llm/openai-body                OpenAIBody
   :hive-agent.llm/builder-params             BuilderParams
   :hive-agent.llm/anthropic-passthrough-body AnthropicPassthroughBody
   :hive-agent.llm/converse-message           ConverseMessage
   :hive-agent.llm/converse-body              ConverseBody
   :hive-agent.llm/gemini-part                GeminiPart
   :hive-agent.llm/gemini-content             GeminiContent
   :hive-agent.llm/gemini-body                GeminiBody})

(reg/register-all! registered)
