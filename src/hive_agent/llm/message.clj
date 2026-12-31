;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.message
  "Tolerant readers for a canonical (OpenRouter/OpenAI-shaped) message map.

   Messages reach the wire codecs from several producers — the bb-ling
   kernel, the tool bridge, KG reconstruction, and JSON replay — and those
   producers do not agree on key style or on how a role is spelled. Every
   reader here accepts keyword keys and string keys, and `role` accepts
   `:user`, `\"user\"` and `\"User\"` alike.

   Contract:
     (role m)        -> canonical lowercase role string, or nil when absent
     (known-role? r) -> r is admissible in the canonical format
     (content m) / (tool-calls m) / (tool-call-id m) -> raw value or nil

   Pure — no I/O, no state."
  (:require [clojure.string :as str]
            [hive-agent.llm.schema :as schema]
            [malli.core :as m]))

(def known-roles
  "Roles the canonical (pre-wire) message format admits. Single-sourced from
   `hive-agent.llm.schema/Role`."
  schema/known-roles)

(defn mget
  "Read key `k` whether the map carries it as a keyword or as a string.
   nil for a non-map."
  [m k]
  (when (map? m)
    (let [v (get m k)]
      (if (some? v) v (get m (name k))))))

(defn role
  "Canonical lowercase role string, or nil when the message declares none."
  [m]
  (when-let [r (mget m :role)]
    (-> (if (keyword? r) (name r) (str r))
        str/lower-case
        not-empty)))

(defn known-role?
  "True when `r` is one of the canonical roles."
  [r]
  (contains? known-roles r))

(defn content
  "Raw :content value (string, block vector, or nil)."
  [m]
  (mget m :content))

(defn tool-calls
  "Raw :tool_calls value ([] when absent)."
  [m]
  (or (mget m :tool_calls) []))

(defn tool-call-id
  "The tool_call_id a tool-result message answers, or nil."
  [m]
  (mget m :tool_call_id))

(defn text-of
  "Flatten message content to plain text: a string passes through, a block
   vector contributes its text blocks, nil becomes the empty string."
  [c]
  (cond
    (string? c)     c
    (sequential? c) (->> c (keep #(mget % :text)) (str/join ""))
    (nil? c)        ""
    :else           (str c)))

;; =============================================================================
;; Contracts — inert data until a scoped malli.instrument enables them
;; =============================================================================

(m/=> role [:=> [:cat :any] [:maybe schema/Role]])
(m/=> known-role? [:=> [:cat :any] :boolean])
(m/=> tool-calls [:=> [:cat :any] [:sequential :any]])
(m/=> text-of [:=> [:cat :any] :string])
