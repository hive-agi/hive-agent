;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.test-support.mem-store
  "In-memory store stub for tests of the engine-backed adapters
   (persona.fork-live, loop.chat-point.datahike) and the classpath smoke.

   NO-VENDOR-IN-TESTS: this is the ONE test
   ns that names the storage engine. The adapters under test require the
   engine themselves and have no port above them, so their tests still need
   a real in-memory store, but they reach it only through this surface and
   treat the connection as opaque. Like adapter-owned tests, this stub stays
   out of the inventory. Same shape as hive-knowledge.test-support.mem-store
   (hive-knowledge #170).

   Surface: mem-config, create!, connect, open!, release!, destroy!,
   transact!, q."
  (:require [datahike.api :as d]))

(defn mem-config
  "A fresh in-memory store config (random store id, read-time schema).
   `overrides` is merged on top, e.g. {:keep-history? true}."
  ([] (mem-config {}))
  ([overrides]
   (merge {:store {:backend :memory
                   :id (random-uuid)}
           :schema-flexibility :read}
          overrides)))

(defn create!
  "Create the database `cfg` describes."
  [cfg]
  (d/create-database cfg))

(defn connect
  "Connect to an existing database."
  [cfg]
  (d/connect cfg))

(defn open!
  "Create and connect. With no cfg, a fresh in-memory store."
  ([] (open! (mem-config)))
  ([cfg]
   (create! cfg)
   (connect cfg)))

(defn release!
  "Release a connection, keeping its database."
  [conn]
  (d/release conn))

(defn destroy!
  "Release a connection and delete its database."
  [conn]
  (let [cfg (:config @conn)]
    (d/release conn)
    (when (d/database-exists? cfg)
      (d/delete-database cfg))))

(defn transact!
  "Transact `tx` (tx-data vector or {:tx-data ...}) on `conn`."
  [conn tx]
  (d/transact conn tx))

(defn q
  "Run datalog `query` against the current value of `conn`."
  [query conn & inputs]
  (apply d/q query (d/db conn) inputs))
