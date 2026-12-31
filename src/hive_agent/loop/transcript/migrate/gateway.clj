;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.migrate.gateway
  "Effect boundary for the legacy-transcript migration.

   `IMigrationGateway` is the only surface through which the migration
   service reaches a filesystem or a store. No backend keyword, path, or
   store handle escapes this namespace.

   Contract of `count-target`: returns 0 for an absent target and MUST NOT
   bring one into existence."
  (:require [clojure.java.io :as io]
            [hive-agent.loop.transcript.layout :as layout]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-dsl.resource :refer [with-resource]]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import [java.io File]))

;; =============================================================================
;; Port (ISP: four role-sized operations, no lifecycle verbs)
;; =============================================================================

(defprotocol IMigrationGateway
  "Read the legacy side, measure the target side, write the target side."

  (agent-ids [gw]
    "Result<vector of agent-id> — agents with a legacy store, sorted.")

  (read-legacy [gw agent-id]
    "Result<vector of entries> — the legacy store's entries for agent-id.")

  (count-target [gw agent-id]
    "Result<nat-int> — entries already in the target. 0 when the target does
     not exist; never creates it.")

  (copy-to-target! [gw agent-id txs]
    "Result<{:written nat-int :failed nat-int}> — append txs to the target."))

;; =============================================================================
;; Store-backed implementation
;; =============================================================================

(def ^:private CopyReport
  [:map [:written [:int {:min 0}]] [:failed [:int {:min 0}]]])

(defn- subdirectory-names
  [^File dir]
  (if (.isDirectory dir)
    (->> (.listFiles dir)
         (filter #(.isDirectory ^File %))
         (map #(.getName ^File %))
         sort
         vec)
    []))

(defn- open-legacy
  [root agent-id]
  (tstore/make-store
   :datahike
   {:agent-id agent-id
    :db-cfg   (layout/datahike-file-cfg agent-id (layout/legacy-store-dir root agent-id))}))

(defn- open-target
  [root project-id agent-id]
  (tstore/make-store
   :datalevin
   {:agent-id agent-id
    :dir      (layout/store-dir {:root root :project-id project-id :agent-id agent-id})}))

(defn- append-all!
  [store txs]
  (reduce (fn [acc tx]
            (if (r/ok? (tstore/append-entry! store tx))
              (update acc :written inc)
              (update acc :failed inc)))
          {:written 0 :failed 0}
          txs))

(defrecord StoreMigrationGateway [root project-id]
  IMigrationGateway

  (agent-ids [_]
    (r/try-effect* :migrate/legacy-scan-failed
                   (subdirectory-names (io/file (layout/legacy-root root)))))

  (read-legacy [_ agent-id]
    (with-resource [src (open-legacy root agent-id)]
      :release tstore/close!
      (r/map-ok (tstore/query-by-agent src agent-id) vec)))

  (count-target [_ agent-id]
    (let [dir (layout/store-dir {:root root :project-id project-id :agent-id agent-id})]
      (if-not (.isDirectory (io/file dir))
        (r/ok 0)
        (with-resource [dst (open-target root project-id agent-id)]
          :release tstore/close!
          (r/map-ok (tstore/query-by-agent dst agent-id) count)))))

  (copy-to-target! [_ agent-id txs]
    (with-resource [dst (open-target root project-id agent-id)]
      :release tstore/close!
      (r/try-effect* :migrate/copy-failed (append-all! dst txs)))))

(defn store-gateway
  "Gateway over the real transcript stores.

   opts: :root (required) — transcript root holding both layouts
         :project-id      — target project segment (default \"global\")"
  [{:keys [root project-id]}]
  (->StoreMigrationGateway root project-id))

(m/=> store-gateway [:=> [:cat [:map [:root :string]]] [:fn #(satisfies? IMigrationGateway %)]])
