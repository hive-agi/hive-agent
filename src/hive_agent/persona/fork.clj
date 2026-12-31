(ns hive-agent.persona.fork
  "Pure persona fork operation (T11 — Wave 4 Track D).

   Given a parent `Persona`, a `PersonaConfig`, and a fresh child-id,
   `fork` returns an ok Result wrapping:

     {:child   <ChildPersona>          ;; reuses persona/spawn semantics
      :tx-data [<datahike tx map> ...]} ;; ready for (d/transact conn ...)

   This ns is the pure half of the fork operation. It DOES NOT talk to
   Datahike: the tx-data vector is the handoff point. A follow-up T11b
   will wire it to a live `(d/transact conn ...)` call via hive-proximum.

   Schema target: `hive-proximum.store/entry-schema`. The entry schema
   does NOT contain a native parent-ref attribute (`:entry/parent-id`,
   `:entry/ref`, etc. are absent), so we namespace the parent pointer
   under `:persona.fork/parent-id` and keep it as a plain string. Live
   wiring in T11b can either:

     (a) transact this attribute with `:db/valueType :db.type/string`
         (schema-flexibility :read allows on-the-fly attrs), or
     (b) extend `entry-schema` with a dedicated parent-ref attribute.

   The payload of the child persona is serialized via `pr-str` — we are
   not optimizing storage shape in this wave. `:entry/content` (string,
   already in the schema) is used as the payload slot.

   Constraints upheld:
     - Never throws.
     - Rejects forking from a terminal parent state (delegates to
       `persona/spawn`'s terminal check).
     - Pure — no side effects, no live DB, no hive-proximum dep.

   Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
   SPDX-License-Identifier: LicenseRef-MITNC-1.1"
  (:require [hive-dsl.result     :as r]
            [hive-agent.persona  :as persona])
  (:import  [java.util Date]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const child-entry-type
  "Value of :entry/type used for a forked child persona entry."
  :persona/child)

(def ^:const parent-ref-attr
  "Attribute used to point a child entry at its parent.

   The stock `hive-proximum.store/entry-schema` has no dedicated parent-ref
   attribute, so we namespace our own under `:persona.fork/parent-id`.
   Datahike with `:schema-flexibility :read` accepts unknown attrs at
   transact time; T11b can decide whether to register this attr formally."
  :persona.fork/parent-id)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- ->str
  "Coerce an id (keyword / symbol / string / nil) to a string suitable for
   `:entry/id`. Nil becomes the empty string — we do not invent a UUID here;
   call sites are expected to supply a concrete id."
  [x]
  (cond
    (nil? x)     ""
    (string? x)  x
    (keyword? x) (subs (str x) 1)
    :else        (str x)))

(defn- serialize-persona
  "Serialize a persona ADT value for durable storage."
  [p]
  (pr-str p))

;; =============================================================================
;; Public API
;; =============================================================================

(defn tx-data-for-fork
  "Pure helper exposed for testing: produce ONLY the tx-data vector for a
   forked child, given the resolved ids, the config that produced the
   child, the serialized child persona, and the fork timestamp.

   Arguments (map):
     :parent-id   — id of the parent persona (any; coerced to string).
     :child-id    — id of the new child persona (any; coerced to string).
     :child       — the ChildPersona ADT value (serialized via pr-str).
     :config      — the PersonaConfig used (stored as EDN under :entry/source).
     :ts          — fork timestamp. Defaults to `(java.util.Date.)`.

   Returns a Datahike tx-data vector: `[{...}]`."
  [{:keys [parent-id child-id child config ts]}]
  (let [^Date stamp (or ts (Date.))
        base        {:entry/id         (->str child-id)
                     :entry/type       child-entry-type
                     :entry/created-at stamp
                     :entry/updated-at stamp
                     :entry/deleted?   false
                     :entry/content    (serialize-persona child)
                     :entry/source     (pr-str config)
                     parent-ref-attr   (->str parent-id)}]
    [base]))

(defn fork
  "Pure persona fork: derive a `:persona/child` from `parent` + `config`
   stamped with `child-id`, and produce Datahike tx-data for the resulting
   child entry.

   Delegates the terminal-parent check and child-persona construction to
   `hive-agent.persona/spawn`, so the semantics of `fork` are a strict
   super-set of `spawn`: fork ADDS tx-data but never diverges from spawn.

   Returns a Result:
     ok  -> {:child   <ChildPersona>
             :tx-data [<datahike tx map>, ...]}
     err -> whatever `persona/spawn` would have returned (e.g.
            :persona/spawn-denied with :reason :terminal / :invalid-cfg /
            :invalid-parent).

   Never throws."
  ([parent config child-id]
   (fork parent config child-id (Date.)))
  ([parent config child-id ts]
   (let [spawned (persona/spawn parent config child-id)]
     (if (r/err? spawned)
       spawned
       (let [child   (:ok spawned)
             tx-data (tx-data-for-fork
                      {:parent-id (:id parent)
                       :child-id  child-id
                       :child     child
                       :config    config
                       :ts        ts})]
         (r/ok {:child   child
                :tx-data tx-data}))))))
