;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.layout
  "Filesystem layout for per-agent transcript stores. Pure — no I/O, no
   config reads, no backend knowledge.

   Current layout:  <root>/<project-id>/<agent-id>
   Legacy layout:   <root>/datahike/<agent-id>

   Contract: every path a transcript backend or the migration touches is
   produced here. Callers do not concatenate transcript paths."
  (:require [clojure.string :as str]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def ^:const default-project-id
  "Project segment used when an entry carries no project scope."
  "global")

(def ^:const legacy-segment
  "Path segment under `root` holding the pre-partition Datahike stores."
  "datahike")

(def ^:const card-marker-name
  "File a store directory carries once an entry naming a kanban card was
   appended to it. Its body is the card id. The retention listing reads it to
   keep the store as evidence without opening the store."
  ".kanban-task-id")

(def ^:const card-marker-file-suffix
  "Suffix that names the card marker of a FILE store (the JSONL fallback):
   `<id>.jsonl` gets `<id>.jsonl.kanban-task-id` beside it, so the marker is
   one more artifact of the same store id."
  ".kanban-task-id")

(def StoreCoords
  "Everything needed to name one agent's store directory."
  [:map {:closed false}
   [:agent-id :string]
   [:root :string]
   [:project-id {:optional true} [:maybe :string]]])

(def AgentId [:string {:min 1}])

(reg/register-all!
 {:hive-agent.transcript/store-coords StoreCoords})

;; =============================================================================
;; Path algebra
;; =============================================================================

(defn project-segment
  "Path segment for a project scope. Blank and nil collapse to
   `default-project-id`."
  [project-id]
  (let [s (some-> project-id str str/trim)]
    (if (or (nil? s) (empty? s)) default-project-id s)))

(defn store-dir
  "Directory holding one agent's store under the current layout."
  [{:keys [root project-id agent-id]}]
  (str root "/" (project-segment project-id) "/" agent-id))

(defn legacy-root
  "Directory holding the legacy per-agent Datahike stores."
  [root]
  (str root "/" legacy-segment))

(defn legacy-store-dir
  "Directory of one agent's legacy Datahike store."
  [root agent-id]
  (str (legacy-root root) "/" agent-id))

(defn reserved-project-id?
  "True when `project-id` resolves to the segment the legacy tree occupies, so
   `store-dir` for it would be indistinguishable from `legacy-store-dir`."
  [project-id]
  (= legacy-segment (project-segment project-id)))

(defn store-id
  "Stable UUID naming one agent's store — the `:id` a konserve-backed
   Datahike config keys by. UTF-8 is pinned: the identity may not depend on
   the platform's default charset."
  ^java.util.UUID [agent-id]
  (java.util.UUID/nameUUIDFromBytes
   (.getBytes (str "transcript-" agent-id) "UTF-8")))

(defn datahike-file-cfg
  "Datahike config for one agent's store rooted at `dir`."
  [agent-id dir]
  {:store              {:backend :file
                        :id      (store-id agent-id)
                        :path    dir}
   :schema-flexibility :write})

(m/=> project-segment [:=> [:cat [:maybe :any]] [:string {:min 1}]])
(m/=> store-dir [:=> [:cat StoreCoords] [:string {:min 1}]])
(m/=> legacy-root [:=> [:cat :string] [:string {:min 1}]])
(m/=> legacy-store-dir [:=> [:cat :string AgentId] [:string {:min 1}]])
(m/=> reserved-project-id? [:=> [:cat [:maybe :any]] :boolean])
(m/=> store-id [:=> [:cat AgentId] [:fn uuid?]])
(m/=> datahike-file-cfg [:=> [:cat AgentId :string] :map])
