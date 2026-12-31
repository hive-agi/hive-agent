(ns hive-agent.persona.fork-live
  "Side-effecting wrapper around `hive-agent.persona.fork` — transact the
   pure fork tx-data against a live Datahike connection (T11b — Wave 5).

   This is the wiring half of the fork operation. The pure half
   (`hive-agent.persona.fork/fork`) produces tx-data; this ns pushes it
   into Datahike.

   Contents:
     - `fork-schema`        — minimal schema covering the fields written by
                               `tx-data-for-fork`, including the invented
                               `:persona.fork/parent-id` ref attribute.
     - `ensure-fork-schema!` — idempotent schema install.
     - `execute-fork!`      — transact the tx-data from a pure fork :ok.
     - `fork-and-persist!`  — one-shot combinator over fork + execute.
     - `query-child-entry`  — pull the persisted child by id (nil when
                               absent or tombstoned).

   Never throws. All live-DB exceptions are wrapped as err Results
   under `:persona.fork/transact-failed`.

   This ns requires Datahike directly (already on the classpath via
   hive-mcp's transitive deps). It does NOT require hive-proximum — the
   base entry-schema is re-declared here so the module is usable against
   any in-memory or file-backed Datahike connection without depending on
   the proximum store lifecycle. Callers that already run against a
   proximum-owned conn can skip `ensure-fork-schema!` for the proximum
   fields and call it only to register `:persona.fork/parent-id`.

   Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
   SPDX-License-Identifier: LicenseRef-MITNC-1.1"
  (:require [datahike.api            :as d]
            [hive-dsl.result         :as r]
            [hive-agent.persona.fork :as fork])
  (:import  [java.util Date]))

;; =============================================================================
;; Schema
;; =============================================================================

(def fork-schema
  "Datahike schema covering the fields written by
   `hive-agent.persona.fork/tx-data-for-fork`.

   If a caller runs against a connection owned by hive-proximum (which
   already registers most of these), only `:persona.fork/parent-id` is
   strictly new — the others will be no-ops under
   `:schema-flexibility :read`."
  [{:db/ident       :entry/id
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/unique      :db.unique/identity}
   {:db/ident       :entry/type
    :db/valueType   :db.type/keyword
    :db/cardinality :db.cardinality/one
    :db/index       true}
   {:db/ident       :entry/content
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident       :entry/source
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident       :entry/created-at
    :db/valueType   :db.type/instant
    :db/cardinality :db.cardinality/one}
   {:db/ident       :entry/updated-at
    :db/valueType   :db.type/instant
    :db/cardinality :db.cardinality/one}
   {:db/ident       :entry/deleted?
    :db/valueType   :db.type/boolean
    :db/cardinality :db.cardinality/one}
   {:db/ident       fork/parent-ref-attr
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/index       true}])

(defn ensure-fork-schema!
  "Idempotent: transact `fork-schema` unless `:entry/id` is already a known
   ident on the connection. Returns the connection.

   Uses `d/datoms` to probe for the `:entry/id` ident without raising the
   'Nothing found for entity id' log that `d/pull` produces on an unknown
   ident."
  [conn]
  (let [db          (d/db conn)
        registered? (try
                      (some (fn [d] (= :entry/id (:v d)))
                            (d/datoms db :avet :db/ident))
                      (catch Exception _ false))]
    (when-not registered?
      (d/transact conn {:tx-data fork-schema}))
    conn))

;; =============================================================================
;; Execute
;; =============================================================================

(defn execute-fork!
  "Transact the `:tx-data` from an ok fork result against `conn`.

   `fork-ok` is the value wrapped inside `(:ok (fork/fork ...))` — i.e.
   a map with `:child` and `:tx-data`.

   Returns:
     ok  -> {:child     <ChildPersona>
             :tx-data   <the vector transacted>
             :tx-report <raw datahike transact report>}
     err -> {:error :persona.fork/transact-failed,
             :reason {:message ... :ex-class ...}}

   Never throws — all Datahike exceptions are wrapped."
  [conn fork-ok]
  (try
    (let [tx-data (:tx-data fork-ok)
          report  (d/transact conn {:tx-data tx-data})]
      (r/ok {:child     (:child fork-ok)
             :tx-data   tx-data
             :tx-report report}))
    (catch Throwable t
      (r/err :persona.fork/transact-failed
             {:message  (.getMessage t)
              :ex-class (.getName (class t))}))))

(defn fork-and-persist!
  "Combine the pure `fork/fork` with `execute-fork!`: derive the child,
   then transact its entry. Returns the same Result shape as
   `execute-fork!`. On pure-fork err, returns that err unchanged (no
   transaction attempted)."
  ([conn parent config child-id]
   (fork-and-persist! conn parent config child-id (Date.)))
  ([conn parent config child-id ts]
   (let [pure (fork/fork parent config child-id ts)]
     (if (r/err? pure)
       pure
       (execute-fork! conn (:ok pure))))))

;; =============================================================================
;; Query
;; =============================================================================

(defn query-child-entry
  "Pull the persisted child entry by id. Returns the raw Datahike entity
   map (with namespaced keys), or nil if absent or tombstoned."
  [conn child-id]
  (let [db (d/db conn)]
    (try
      (let [e (d/pull db '[*] [:entry/id (str child-id)])]
        (when (and e (:entry/id e) (not (:entry/deleted? e)))
          e))
      (catch Exception _ nil))))
