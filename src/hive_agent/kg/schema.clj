;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.kg.schema
  "Malli value objects for the per-agent KG store.

   The node-type and edge-relation vocabularies existed only as prose in
   `hive-agent.kg.store`'s ns docstring. That matters more here than it looks:
   `add-node!` accepts ANY keyword, and the reconstructor selects nodes by type
   when it rebuilds context. A node stored under a type nobody reconstructs is
   not an error anywhere — it is simply never seen again, so a typo silently
   drops information out of the agent's context instead of failing.

   These enums are that vocabulary as data, so a caller can ask
   `known-node-type?` instead of guessing, and a test can assert the store and
   the reconstructor still agree on it."
  (:require [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Vocabularies
;; =============================================================================

(def NodeType
  "What a KG node records. Sourced from the node kinds the extractor produces
   and the reconstructor reads."
  [:enum
   :file-state       ;; file path + content summary (read_file)
   :search-result    ;; pattern + matches (grep/glob)
   :command-result   ;; command + output summary (bash)
   :file-mutation    ;; file path + what changed (file_write)
   :reasoning        ;; LLM conclusions/analysis (assistant content)
   :decision         ;; a choice the agent made
   :tool-result      ;; generic tool result
   :task-context])   ;; the original task + system prompt info

(def node-types
  "NodeType as a set, derived so the two cannot drift."
  (set (rest NodeType)))

(defn known-node-type?
  "True when `t` is a node type the reconstructor knows how to read."
  [t]
  (contains? node-types t))

(m/=> known-node-type? [:=> [:cat :any] :boolean])

(def EdgeRelation
  "How one node relates to another."
  [:enum
   :derived-from   ;; B was derived from A's data
   :modifies       ;; B modifies state established by A
   :depends-on     ;; B depends on A
   :supersedes])   ;; B replaces A (newer file state, etc.)

(def edge-relations
  (set (rest EdgeRelation)))

(def Backend
  "Storage backends `create-store` can build."
  [:enum :atom :datalevin :datahike])

(def backends
  "Backend as a set, derived so the two cannot drift."
  (set (rest Backend)))

(defn node-id
  "A store-unique id for a KG node.
   Shape: `type-tTURN-INDEX-RAND`. INDEX is positional (may repeat across
   stores or after a delete); RAND is 8 hex chars carrying the uniqueness.
   Opaque — callers must not parse it."
  [index node-type turn]
  (str (name node-type) "-t" turn "-" index "-"
       (subs (str (random-uuid)) 0 8)))

(m/=> node-id
  ;; `name` takes any keyword (stores accept unknown types such as :finding),
  ;; string or symbol; index and turn are printed.
  [:=> [:cat :int [:or NodeType :keyword :string :symbol] :int] [:string {:min 14}]])

;; =============================================================================
;; Stored values
;; =============================================================================

(def KgNode
  "A node as both AtomStore and the legacy atom path construct it."
  [:map {:closed false}
   [:id :string]
   [:type NodeType]
   [:content :any]
   [:turn :int]
   [:timestamp :int]
   [:meta :map]])

(def KgEdge
  [:map {:closed false}
   [:from :string]
   [:to :string]
   [:relation EdgeRelation]])

(def StoreStats
  "What `store-stats` reports. Open — backends add their own counters."
  [:map {:closed false}
   [:total-nodes :int]
   [:total-edges :int]
   [:turns-compressed :int]])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.kg/node-type     NodeType
   :hive-agent.kg/edge-relation EdgeRelation
   :hive-agent.kg/backend       Backend
   :hive-agent.kg/node          KgNode
   :hive-agent.kg/edge          KgEdge
   :hive-agent.kg/store-stats   StoreStats})

(reg/register-all! registered)
