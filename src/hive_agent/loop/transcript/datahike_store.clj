;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.datahike-store
  "Datahike ITranscriptStore implementation.

   Bitemporal time-travel via (d/history db) and (d/as-of db tx) —
   lets callers replay any transcript snapshot at an earlier point in
   time without rebuilding state. Ideal for debugging and fork/resume.

   Datahike is loaded via requiring-resolve so this ns compiles even
   when the runtime dep is absent (legacy deployments fall back to JSONL)."
  (:require [hive-agent.loop.transcript.store :as store]
            [hive-dsl.result :as r]
            [hive-agent.loop.transcript.layout :as layout]))
(defmacro ^:private attempt [& body]
  `(try (r/ok (do ~@body)) (catch Throwable t# (r/err :transcript-store/exception {:msg (.getMessage t#)}))))
(defn- value [res] (if (and (map? res) (contains? res :ok)) (:ok res) res))
(defn- ok? [res] (and (map? res) (contains? res :ok)))


;; =============================================================================
;; Lazy Datahike binding (dep is optional)
;; =============================================================================

(defn- d-resolve [sym]
  (try (requiring-resolve (symbol "datahike.api" (name sym)))
       (catch Throwable _ nil)))

(defn- datahike-available? []
  (some? (d-resolve 'connect)))

(defn- d-connect      [cfg]    ((d-resolve 'connect) cfg))
(defn- d-create       [cfg]    ((d-resolve 'create-database) cfg))
(defn- d-exists?      [cfg]    ((d-resolve 'database-exists?) cfg))
(defn- d-transact     [c tx]   ((d-resolve 'transact) c tx))
(defn- d-db           [c]      ((d-resolve 'db) c))
(defn- d-q            [q db & args] (apply (d-resolve 'q) q db args))
(defn- d-history      [db]     ((d-resolve 'history) db))
(defn- d-pull         [db p e] ((d-resolve 'pull) db p e))

;; =============================================================================
;; Query helpers
;; =============================================================================

(def ^:private entry-pull-pattern
  [:db/id
   :transcript/agent-id
   :transcript/turn
   :transcript/role
   :transcript/content
   :transcript/cost-usd
   :transcript/timestamp
   :transcript/thinking
   :transcript/tool-call-id
   :transcript/tool-name
   :transcript/tool-ok?
   :transcript/tool-duration-ms
   :transcript/kanban-task-id
   {:transcript/tool-calls [:tool-call/id
                            :tool-call/name
                            :tool-call/arguments
                            :tool-call/result]}
   {:transcript/parent-msg [:db/id]}])

(defn- pull-entries [db eids]
  (->> eids
       (map #(d-pull db entry-pull-pattern %))
       (sort-by :transcript/turn)
       vec))

(defn- q-all-for-agent [db agent-id]
  (d-q '[:find [?e ...]
         :in $ ?a
         :where [?e :transcript/agent-id ?a]]
       db agent-id))

(defn- q-turn-gt [db cursor-turn]
  (d-q '[:find [?e ...]
         :in $ ?t
         :where
         [?e :transcript/turn ?turn]
         [(> ?turn ?t)]]
       db cursor-turn))

(defn- q-time-range [db a b]
  (d-q '[:find [?e ...]
         :in $ ?a ?b
         :where
         [?e :transcript/timestamp ?ts]
         [(<= ?a ?ts)]
         [(<= ?ts ?b)]]
       db a b))

;; =============================================================================
;; Record
;; =============================================================================

(defrecord DatahikeTranscriptStore [conn agent-id cfg]
  store/ITranscriptStore

  (append-entry! [_this entry]
    (attempt
     (let [tx-result (d-transact conn [entry])]
       (assoc entry :db/tx (:tx-data tx-result)))))

  (transcript-since [_this cursor]
    (attempt
     (let [db    (d-db conn)
           eids  (q-turn-gt db (long (or (:turn cursor) 0)))]
       (pull-entries db eids))))

  (query-by-agent [_this aid]
    (attempt
     (let [db   (d-db conn)
           eids (q-all-for-agent db aid)]
       (pull-entries db eids))))

  (query-by-time-range [_this start-ms end-ms]
    (attempt
     (let [db   (d-db conn)
           eids (q-time-range db start-ms end-ms)]
       (pull-entries db eids))))

  (fork-from-cursor [_this cursor]
    (attempt
     (->DatahikeTranscriptStore conn agent-id
                                (assoc cfg ::fork-cursor cursor))))

  (close! [_this]
    (attempt
     (when-let [release (d-resolve 'release)]
       (release conn))
     {:closed? true})))

;; =============================================================================
;; Factory
;; =============================================================================

(defn make-store
  "Create a DatahikeTranscriptStore.

   opts (first match wins for the store location):
     :agent-id   string (required)
     :db-cfg     explicit Datahike config map
     :dir        explicit directory
     :root       partition root; path = <root>/<project-id>/<agent-id>
     :project-id project segment (default \"global\")

   With none of :db-cfg/:dir/:root the store lands under
   /tmp/hive-transcripts/datahike/<agent-id>."
  [{:keys [agent-id db-cfg dir root project-id]}]
  (if-not (datahike-available?)
    (r/err :transcript-store/datahike-unavailable
            {:hint "Add org.replikativ/datahike to deps.edn"})
    (attempt
     (let [path (or dir
                    (when root
                      (layout/store-dir {:root       root
                                         :project-id project-id
                                         :agent-id   agent-id}))
                    (str "/tmp/hive-transcripts/datahike/" agent-id))
           cfg  (or db-cfg (layout/datahike-file-cfg agent-id path))]
       (when-not (d-exists? cfg)
         (d-create cfg))
       ;; Transacted on EVERY open, not only on create: the schema only grows
       ;; (additive attributes), and an existing :write-flexibility DB must
       ;; learn the new idents before an entry carrying them can land.
       ;; Re-asserting an unchanged attribute is a no-op.
       (let [conn (d-connect cfg)]
         (d-transact conn store/transcript-schema)
         (->DatahikeTranscriptStore conn agent-id cfg))))))
