;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.events.schema
  "Malli value objects for the hive-agent event taxonomy.

   Unlike the other seams typed this week, this one needed no repair. The
   taxonomy was already DATA (`events.taxonomy/event-taxonomy` maps 28 event
   ids to 8 bounded contexts), `builders/event` already REFUSES an id outside
   it, and every builder already emits an id the taxonomy knows. The schemas
   here are derived from that map rather than restating it, so they are a
   projection of the existing single source, not a second one.

   That is the point: an enum written out by hand next to a map that already
   holds the vocabulary is a drift bug waiting to happen."
  (:require [hive-agent.events.taxonomy :as taxonomy]
            [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; Derived vocabularies — no literal lists
;; =============================================================================

(def BoundedContext
  "The bounded contexts hive-agent events belong to."
  (into [:enum] (sort (keys taxonomy/bounded-contexts))))

(def EventId
  "Every event id the taxonomy admits. Derived from the taxonomy map, so a new
   event is admitted here the moment it is registered there."
  (into [:enum] (sort (keys taxonomy/event-taxonomy))))

(def event-ids (set (keys taxonomy/event-taxonomy)))
(def bounded-contexts (set (keys taxonomy/bounded-contexts)))

;; =============================================================================
;; The event value
;; =============================================================================

(def EventPayload
  "An event's payload. Open — each builder adds its own keys — but the two
   routing keys are always stamped by `builders/event` and downstream handlers
   filter on them without re-deriving the taxonomy from the keyword namespace."
  [:map {:closed false}
   [:event/id EventId]
   [:event/context BoundedContext]])

(def DomainEvent
  "What `builders/event` returns: a [id payload] tuple."
  [:tuple EventId EventPayload])

;; =============================================================================
;; Agent lifecycle events on the backbone
;; =============================================================================

(def SanitizedResult
  "What `builders/sanitize-result` produces from a raw loop result.

   `:error?` and `:timeout?` are FLAGS; `:result` is the (500-char capped)
   human-readable body. `:max-turns?` and `:budget` (the turn lease summary)
   survive sanitisation so a run that ran out of turns is recognisable on the
   wire, not only in the process that ran it."
  [:map {:closed false}
   [:status [:enum :completed :failed :timeout]]
   [:error? :boolean]
   [:timeout? :boolean]
   [:result {:optional true} [:maybe :string]]
   [:turns {:optional true} [:maybe :int]]
   [:tool-calls {:optional true} [:maybe :int]]
   [:max-turns? {:optional true} :boolean]
   [:budget {:optional true} [:maybe :map]]])

(def FailedAgentResult
  "The `:result` map of a `:failed` agent event as it reaches the backbone.

   Carries two keys that are NOT synonyms and must not be collapsed:
     :error?  boolean flag  — set by `builders/sanitize-result`
     :error   message string — added by `handlers/spawn-failed-effects`, and
              read as a message by hive-mcp.nats.bridge/handle-agent-failed"
  [:and
   SanitizedResult
   [:map {:closed false}
    [:status [:= :failed]]
    [:error? [:= true]]
    [:error :string]]])

(def AgentEvent
  "Payload published on hive.v1.agent.<event-type>.<ling-id>."
  [:map {:closed false}
   [:event-type [:enum :completed :failed :progress]]
   [:ling-id :string]
   [:result {:optional true} [:maybe :map]]
   [:timestamp {:optional true} [:maybe :int]]])

(def FailedAgentEvent
  "An AgentEvent whose :result is a FailedAgentResult."
  [:and
   AgentEvent
   [:map {:closed false}
    [:event-type [:= :failed]]
    [:result FailedAgentResult]]])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.events/event-id             EventId
   :hive-agent.events/context              BoundedContext
   :hive-agent.events/payload              EventPayload
   :hive-agent.events/domain-event         DomainEvent
   :hive-agent.events/sanitized-result     SanitizedResult
   :hive-agent.events/failed-agent-result  FailedAgentResult
   :hive-agent.events/agent-event          AgentEvent
   :hive-agent.events/failed-agent-event   FailedAgentEvent})

(reg/register-all! registered)
