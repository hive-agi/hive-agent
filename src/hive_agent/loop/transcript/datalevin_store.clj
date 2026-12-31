;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.datalevin-store
  "Datalevin ITranscriptStore implementation.

   LMDB-backed datalog store — faster writes than Datahike for append-
   heavy workloads (every agent turn appends). No bitemporal travel,
   but (d/q) over the shared schema yields identical read semantics.

   Datalevin is loaded via requiring-resolve; if the dep is missing the
   factory returns a Result/fail so callers can fall back to :jsonl-legacy."
  (:require [hive-agent.loop.transcript.store :as store]
            [hive-dsl.result :as r]
            [hive-agent.loop.transcript.layout :as layout]
            [clojure.java.io :as io]
            [malli.core :as m]))
(defmacro ^:private attempt [& body]
  `(try (r/ok (do ~@body)) (catch Throwable t# (r/err :transcript-store/exception {:msg (.getMessage t#)}))))
(defn- value [res] (if (and (map? res) (contains? res :ok)) (:ok res) res))
(defn- ok? [res] (and (map? res) (contains? res :ok)))


;; =============================================================================
;; Lazy Datalevin binding
;; =============================================================================

(defn- dl-resolve [sym]
  (try (requiring-resolve (symbol "datalevin.core" (name sym)))
       (catch Throwable _ nil)))

(defn- datalevin-available? []
  (some? (dl-resolve 'get-conn)))

(defn- dl-get-conn [dir schema] ((dl-resolve 'get-conn) dir schema))
(defn- dl-transact! [c tx]     ((dl-resolve 'transact!) c tx))
(defn- dl-db        [c]        ((dl-resolve 'db) c))
(defn- dl-q         [q db & args] (apply (dl-resolve 'q) q db args))
(defn- dl-pull      [db p e]   ((dl-resolve 'pull) db p e))
(defn- dl-close     [c]        ((dl-resolve 'close) c))

;; =============================================================================
;; Connection refcounting
;;
;; Datalevin caches ONE connection per directory, process-wide. Several stores
;; over the same dir therefore share a connection, and an unguarded close on
;; any of them closes it for all of them.
;; =============================================================================

(defn make-registry
  "A registry of open transcript connections: at most ONE per canonical
   directory per process, shared by every writer and reader of that dir.

   Opening a Datalevin env a second time for a path that is already open
   (e.g. the same dir spelled differently) makes Datalevin run DBI-opening
   write transactions on the live env outside the writer's lock, which
   segfaulted the serving JVM in `mdb_txn_commit`. Every open therefore goes
   through `acquire-conn!`, which opens only when no holder has the dir.

   `open-fn` (fn [path schema]) -> conn; `close-fn` (fn [conn])."
  ([] (make-registry (fn [path schema] (dl-get-conn path schema))
                     (fn [conn] (dl-close conn))))
  ([open-fn close-fn]
   {:entries (atom {}) :open-fn open-fn :close-fn close-fn}))

(defonce ^:private default-registry
  (make-registry))

(defn- canonical-key [path]
  (.getCanonicalPath (io/file (str path))))

(defn acquire-conn!
  "The connection for `path`, opened through the registry's `open-fn` only
   when no holder has that canonical dir open; otherwise the held one, with
   one more holder recorded."
  [{:keys [entries open-fn]} path schema]
  (let [k (canonical-key path)]
    (locking entries
      (if-let [conn (get-in @entries [k :conn])]
        (do (swap! entries update-in [k :refs] inc)
            conn)
        (let [conn (open-fn path schema)]
          (swap! entries assoc k {:conn conn :refs 1})
          conn)))))

(defn release-conn!
  "Drop one holder of `path`. The LAST holder closes the connection through
   the registry's `close-fn`; returns true exactly then."
  [{:keys [entries close-fn]} path]
  (let [k (canonical-key path)]
    (locking entries
      (let [{:keys [conn refs]} (get @entries k)]
        (cond
          (nil? conn) false
          (> (long refs) 1) (do (swap! entries update-in [k :refs] dec) false)
          :else (do (swap! entries dissoc k)
                    (close-fn conn)
                    true))))))

(defn open-handle-count
  "Live holders of the connection on `path` in `registry` (default: the
   process registry). Diagnostic."
  ([path] (open-handle-count default-registry path))
  ([registry path]
   (get-in @(:entries registry) [(canonical-key path) :refs] 0)))

(def ConnRegistry
  "A registry built by `make-registry`."
  [:map [:entries :any] [:open-fn fn?] [:close-fn fn?]])

(m/=> make-registry [:function
                     [:=> [:cat] ConnRegistry]
                     [:=> [:cat fn? fn?] ConnRegistry]])

(m/=> acquire-conn! [:=> [:cat ConnRegistry :any :any] :any])

(m/=> release-conn! [:=> [:cat ConnRegistry :any] :boolean])

(m/=> open-handle-count [:function
                         [:=> [:cat :any] :int]
                         [:=> [:cat ConnRegistry :any] :int]])

;; =============================================================================
;; Query helpers (mirror datahike impl)
;; =============================================================================

(def ^:private entry-pull-pattern
  [:db/id
   :transcript/agent-id
   :transcript/project-id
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
   :transcript/vec-storage-id
   :transcript/embedding-status
   :transcript/embedding-attempts
   {:transcript/tool-calls [:tool-call/id
                            :tool-call/name
                            :tool-call/arguments
                            :tool-call/result]}
   {:transcript/parent-msg [:db/id]}])

(defn- pull-entries [db eids]
  (->> eids
       (map #(dl-pull db entry-pull-pattern %))
       (sort-by :transcript/turn)
       vec))

(defn- q-all-for-agent [db agent-id]
  (dl-q '[:find [?e ...]
          :in $ ?a
          :where [?e :transcript/agent-id ?a]]
        db agent-id))

(defn- q-turn-gt [db cursor-turn]
  (dl-q '[:find [?e ...]
          :in $ ?t
          :where
          [?e :transcript/turn ?turn]
          [(> ?turn ?t)]]
        db cursor-turn))

(defn- q-time-range [db a b]
  (dl-q '[:find [?e ...]
          :in $ ?a ?b
          :where
          [?e :transcript/timestamp ?ts]
          [(<= ?a ?ts)]
          [(<= ?ts ?b)]]
        db a b))

;; =============================================================================
;; Datalevin schema (flat map form Datalevin expects)
;; =============================================================================

(defn- ->datalevin-schema
  "Convert store/transcript-schema (Datahike-style vector of maps) into
   Datalevin's map form: {attr {:db/valueType :db/cardinality ...}}."
  [schema]
  (reduce (fn [acc {:db/keys [ident valueType cardinality index doc]}]
            (assoc acc ident (cond-> {:db/valueType valueType
                                      :db/cardinality cardinality}
                               index (assoc :db/index true)
                               doc   (assoc :db/doc doc))))
          {}
          schema))

;; =============================================================================
;; Record
;; =============================================================================

;; The card marker is written by hive-agent.loop.transcript.card-marker from
;; the handlers' append path, for this store and every other kind with a
;; location on disk.

(defrecord DatalevinTranscriptStore [conn agent-id dir closed? registry]
  store/ITranscriptStore

  (append-entry! [_this entry]
    (attempt
     (dl-transact! conn [entry])
     entry))

  (transcript-since [_this cursor]
    (attempt
     (let [db   (dl-db conn)
           eids (q-turn-gt db (long (or (:turn cursor) 0)))]
       (pull-entries db eids))))

  (query-by-agent [_this aid]
    (attempt
     (let [db   (dl-db conn)
           eids (q-all-for-agent db aid)]
       (pull-entries db eids))))

  (query-by-time-range [_this start-ms end-ms]
    (attempt
     (let [db   (dl-db conn)
           eids (q-time-range db start-ms end-ms)]
       (pull-entries db eids))))

  (fork-from-cursor [_this _cursor]
    (r/err :transcript-store/unsupported
           {:op     :fork-from-cursor
            :reason (str "DatalevinTranscriptStore has no branch semantics; "
                         "scope reads with transcript-since, or use Datahike "
                         "for as-of forking.")}))

  (close! [_this]
    (attempt
     (if-not (compare-and-set! closed? false true)
       {:closed? true :released? false :already-closed? true}
       {:closed? true :released? (release-conn! registry dir)}))))

;; =============================================================================
;; Factory
;; =============================================================================

(defn make-store
  "Create a DatalevinTranscriptStore.

   opts:
     :agent-id   string (required) — partitions the LMDB dir per-agent.
     :project-id string (optional, default \"global\") — partitions the LMDB dir
                 per-project ABOVE the per-agent partition. Path shape:
                 <root>/<project-id>/<agent-id>/.
     :root       string (optional) — filesystem root for partitions. Falls back
                 to hive-agent.config/resolve-transcript-datalevin-root.
     :dir        string (optional) — explicit LMDB directory. Overrides
                 :root + :project-id partitioning. Use ONLY for tests or
                 explicit single-shard deployments.

     :registry   (optional) — connection registry from `make-registry`;
                 defaults to the process registry. Tests inject their own.

   Each store counts as one holder of the directory's shared connection
   (one per canonical dir per process, see `make-registry`);
   `close!` closes that connection only for the last holder, and is
   idempotent per store."
  [{:keys [agent-id dir root project-id registry]}]
  (if-not (datalevin-available?)
    (r/err :transcript-store/datalevin-unavailable
            {:hint "Add datalevin/datalevin to deps.edn"})
    (attempt
     (let [rt     (or root
                      (try
                        ((requiring-resolve 'hive-agent.config/resolve-transcript-datalevin-root))
                        (catch Throwable _ "/tmp/hive-transcripts/datalevin")))
           path   (or dir (layout/store-dir {:root       rt
                                             :project-id project-id
                                             :agent-id   agent-id}))
           schema (->datalevin-schema store/transcript-schema)
           reg    (or registry default-registry)
           conn   (acquire-conn! reg path schema)]
       (->DatalevinTranscriptStore conn agent-id path (atom false) reg)))))

(def ^:const default-pending-limit
  "Default cap on per-call `pending-entries` batch size. Bounds heap
   exposure when pending rows accumulate (e.g. handler unregistered)
   so the sweeper degrades to a stalled queue instead of OOM. Override
   via the `:limit` opt or `:limit nil` to disable."
  500)

(defn pending-entries
  "Return entries with `:transcript/embedding-status :pending` and timestamp
   older than `older-than-ms`. Used by the SplitTranscriptStore sweeper to
   re-emit `:transcript/embed-pending` for stuck rows.

   Opts:
     :older-than-ms — pending-row staleness floor (default 30000).
     :max-attempts  — entries whose `:transcript/embedding-attempts`
                      has reached this are skipped (default 5).
     :limit         — cap result count (default `default-pending-limit`).
                      Pass `nil` (explicit) to disable. Bounds heap blast
                      radius when handlers are missing — never load all
                      pending rows in a single call.

   Selection order is by entity id (datalog `:find`), not timestamp —
   the limit takes the first N eids the index returns, which is stable
   per Datalevin but not strictly oldest-first. Good enough for sweeper
   re-emit which is best-effort."
  [^DatalevinTranscriptStore store {:keys [older-than-ms max-attempts limit]
                                    :or   {older-than-ms 30000
                                           max-attempts  5
                                           limit         default-pending-limit}}]
  (attempt
   (let [db        (dl-db (.conn store))
         threshold (- (System/currentTimeMillis) (long older-than-ms))
         eids      (dl-q '[:find [?e ...]
                            :in $ ?status ?ts-cutoff ?max-attempts
                            :where
                            [?e :transcript/embedding-status ?status]
                            [?e :transcript/timestamp ?ts]
                            [(<= ?ts ?ts-cutoff)]
                            (or-join [?e ?max-attempts]
                                     (and [?e :transcript/embedding-attempts ?a]
                                          [(< ?a ?max-attempts)])
                                     (not-join [?e]
                                               [?e :transcript/embedding-attempts]))]
                          db :pending threshold (long max-attempts))
         capped    (if limit (take (long limit) eids) eids)]
     (vec (map #(dl-pull db entry-pull-pattern %) capped)))))

(defn flip-embedding-status!
  "Datalevin-only mutation: locate the entity by `:transcript/vec-storage-id` and
   transact a status flip. Used by the SplitTranscriptStore embed-fx layer
   when the vector-index upsert succeeds (status :ready) or fails (:failed).

   `attempts` (optional) — when set, also bumps :transcript/embedding-attempts.

   Returns Result<{:flipped? bool :vec-storage-id ...}>."
  [^DatalevinTranscriptStore store vec-storage-id status & {:keys [attempts]}]
  (attempt
   (let [db   (dl-db (.conn store))
         eid  (first (dl-q '[:find [?e ...]
                              :in $ ?vid
                              :where [?e :transcript/vec-storage-id ?vid]]
                            db (str vec-storage-id)))]
     (if-not eid
       {:flipped? false :vec-storage-id vec-storage-id :reason :not-found}
       (do (dl-transact! (.conn store)
                         (cond-> [{:db/id eid
                                   :transcript/embedding-status status}]
                           attempts (conj {:db/id eid
                                           :transcript/embedding-attempts (long attempts)})))
           {:flipped? true :vec-storage-id vec-storage-id :status status})))))