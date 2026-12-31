;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.tools.schema
  "Malli value objects for the tool bridge.

   The bridge sits between two vocabularies that already have schemas, and its
   job is to turn one into the other:

     ToolCall (llm.schema)  --execute-->  ToolResult  --> back into the history

   `ToolResult` is deliberately defined as a REFINEMENT of the LLM seam's
   canonical message rather than as its own shape. A tool result IS a message
   with `:role \"tool\"`, and it is appended straight into the array the wire
   codec later converts. Defining it twice is how the two ends drift, and a
   drifted tool result is precisely the dangling/orphan shape that produced
   BB-LING-400.

   `ExecutorResult` is the DELEGATED executor's side of the contract — what
   hive-mcp hands back. The bridge reads only `:success`, `:result` and
   `:error` from it, so it is modelled open."
  (:require [hive-agent.llm.schema :as llm]
            [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; What the bridge produces
;; =============================================================================

(def ToolResult
  "The message a tool call turns into. Refines the canonical message: role is
   pinned to \"tool\", and both the id it answers and its rendered content are
   required — a tool result missing either is unpairable on the wire."
  [:and
   llm/CanonicalMessage
   [:map {:closed false}
    [:role [:= "tool"]]
    [:tool_call_id :string]
    [:content :string]]])

;; =============================================================================
;; What the delegated executor returns
;; =============================================================================

(def ExecutorResult
  "hive-mcp's executor reply. Open: it carries diagnostics the bridge ignores.
   `:success` decides which of `:result` / `:error` the bridge renders."
  [:map {:closed false}
   [:success :boolean]
   [:result {:optional true} :any]
   [:error {:optional true} :any]])

;; =============================================================================
;; What the model is offered
;; =============================================================================

(def ToolParameters
  "JSON-Schema object describing a tool's arguments."
  [:map {:closed false}
   [:type [:= "object"]]
   [:properties {:optional true} :map]
   [:required [:vector :string]]])

(def ToolDefinition
  "One OpenRouter/OpenAI tool definition, as advertised to the model. This is
   the input `llm.format/openrouter->anthropic-tool` converts."
  [:map {:closed false}
   [:type [:= "function"]]
   [:function [:map {:closed false}
               [:name :string]
               [:description :string]
               [:parameters ToolParameters]]]])

(def Tier
  "Which side of the bridge dispatches a tool."
  [:enum :native :delegated])

(def RegistryEntry
  [:map {:closed false}
   [:description :string]
   [:tier Tier]])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.tools/tool-result     ToolResult
   :hive-agent.tools/executor-result ExecutorResult
   :hive-agent.tools/tool-definition ToolDefinition
   :hive-agent.tools/registry-entry  RegistryEntry
   :hive-agent.tools/tier            Tier})

(reg/register-all! registered)
