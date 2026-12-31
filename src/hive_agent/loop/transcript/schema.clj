;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.schema
  "Malli value objects for the transcript persistence boundary.

   `store/transcript-schema` is a datalog attribute list — the single source
   for what a transcript entry IS, shared by the Datalevin and Datahike stores.
   The malli entry here is DERIVED from it rather than written beside it: the
   optional-key set comes from the attribute idents, and
   `loop.transcript.schema-test` asserts the two agree, so adding an attribute
   to the store schema without teaching the value object is a build failure.

   Entries are modelled with every key OPTIONAL except the four that identify
   an entry. That is not laxity: `:embedding-status`, `:embedding-attempts` and
   `:vec-storage-id` only exist when the SplitTranscriptStore arm is wired, and
   the vanilla backends legitimately never write them."
  (:require [hive-agent.loop.transcript.store :as store]
            [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; Vocabularies
;; =============================================================================

(def TranscriptRole
  "Who produced the entry."
  [:enum :user :assistant :tool :system])

(def EmbeddingStatus
  "SplitTranscriptStore watermark. Only meaningful when a vector index is
   wired; nil on vanilla single-store backends."
  [:enum :pending :ready :failed])

(def attribute-idents
  "Every :db/ident the store schema declares. Derived — this is the set the
   value objects must cover between them."
  (into #{} (map :db/ident) store/transcript-schema))

(def idents-by-entity
  "The store schema describes TWO entities, distinguished by the ident's
   namespace: the transcript entry itself, and the tool-call entities
   `:transcript/tool-calls` refs into. Partitioning here is what lets the
   coverage test check each value object against its own attributes instead of
   against one undifferentiated pile."
  (group-by namespace attribute-idents))

;; =============================================================================
;; The entry
;; =============================================================================

(def TranscriptEntry
  "One persisted transcript entry. Open, because a backend may carry its own
   :db/id or adapter bookkeeping alongside these."
  [:map {:closed false}
   [:transcript/agent-id :string]
   [:transcript/turn :int]
   [:transcript/role TranscriptRole]
   [:transcript/timestamp :int]
   [:transcript/content {:optional true} [:maybe :string]]
   [:transcript/project-id {:optional true} [:maybe :string]]
   [:transcript/cost-usd {:optional true} [:maybe number?]]
   [:transcript/tool-calls {:optional true} :any]
   [:transcript/parent-msg {:optional true} :any]
   [:transcript/kg-extracted-from {:optional true} :any]
   [:transcript/embedding-status {:optional true} [:maybe EmbeddingStatus]]
   [:transcript/embedding-attempts {:optional true} [:maybe :int]]
   [:transcript/vec-storage-id {:optional true} [:maybe :string]]
   [:transcript/thinking {:optional true} [:maybe :string]]
   [:transcript/tool-call-id {:optional true} [:maybe :string]]
   [:transcript/tool-name {:optional true} [:maybe :string]]
   [:transcript/tool-ok? {:optional true} [:maybe :boolean]]
   [:transcript/tool-duration-ms {:optional true} [:maybe :int]]
   [:transcript/kanban-task-id {:optional true} [:maybe :string]]])

(def ToolCallEntity
  "A tool call as PERSISTED — the ref target of `:transcript/tool-calls`.

   Distinct from the in-flight `tools.schema/ToolResult`: this is the stored
   record of one invocation, and `:tool-call/arguments` keeps the raw JSON
   string rather than a parsed map, deliberately, for full fidelity on replay."
  [:map {:closed false}
   [:tool-call/id {:optional true} [:maybe :string]]
   [:tool-call/name :string]
   [:tool-call/arguments {:optional true} [:maybe :string]]
   [:tool-call/result {:optional true} [:maybe :string]]])

(def Cursor
  "Where a reader has got to. `transcript-since` returns entries with a turn
   strictly greater than this."
  [:map {:closed false}
   [:turn :int]])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.transcript/entry            TranscriptEntry
   :hive-agent.transcript/tool-call        ToolCallEntity
   :hive-agent.transcript/role             TranscriptRole
   :hive-agent.transcript/embedding-status EmbeddingStatus
   :hive-agent.transcript/cursor           Cursor})

(reg/register-all! registered)
