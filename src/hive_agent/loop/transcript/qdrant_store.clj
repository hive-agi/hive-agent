;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.qdrant-store
  "QdrantTranscriptStore — ITranscriptStore + ITranscriptIndex impl backed
   by `hive-qdrant.store/QdrantMemoryStore`.

   CPPB role: Boundary. Translates the canonical :transcript/* schema into
   qdrant's `:id :type :content :tags :metadata :embedding` entry shape and
   threads requests through the `IMemoryStore` protocol.

   Used by `SplitTranscriptStore` as the vector index half of the split
   storage pair (Datalevin = structural source-of-truth, Qdrant = derived
   semantic index). Stand-alone use is supported but intentionally minimal:
   structural queries (`query-by-agent`, `transcript-since`,
   `query-by-time-range`) work via qdrant payload-filter scrolls but lose
   the `:transcript/tool-calls` ref structure (qdrant payloads are flat).
   Prefer the split store for full fidelity.

   DIP: the embedding function is injected at construction (`:embed-fn`) so
   this namespace depends on a function value, not on hive-mcp's embedding
   service. Callers wire the dependency via `make-store`."
  (:require [hive-dsl.result :as r]
            [hive-qdrant.store :as qstore]
            [hive-agent.loop.transcript.store :as tstore]
            [taoensso.timbre :as log]
            [hive-spi.memory.ports :as proto]))

(defmacro ^:private attempt [& body]
  `(try (r/ok (do ~@body))
        (catch Throwable t#
          (r/err :transcript-store/exception {:msg (.getMessage t#)}))))

;; =============================================================================
;; L1 Calculations — pure projection helpers
;; =============================================================================

(defn entry->qdrant-entry
  "Project a canonical :transcript/* entry into the qdrant `IMemoryStore`
   entry shape. Pure.

   Keeps :transcript/tool-calls in the metadata as a vec of `{:name :args}`
   (not as refs — qdrant payload is flat).

   Required: :transcript/vec-storage-id (caller-generated uuid). Used as
   the qdrant point id — that's THIS adapter's translation between the
   neutral schema attr and the vendor's primary key.
   Embedding is OPTIONAL on this projection; if absent, the store call must
   compute one before `add-entry!` (the embed fn is configured per-store)."
  [{:keys [:transcript/vec-storage-id
           :transcript/agent-id
           :transcript/project-id
           :transcript/turn
           :transcript/role
           :transcript/content
           :transcript/cost-usd
           :transcript/timestamp
           :transcript/tool-calls
           :transcript/embedding-status]
    :as   _entry}
   embedding]
  (let [tool-call-names (mapv :tool-call/name (or tool-calls []))
        flat-tool-calls (mapv (fn [tc]
                                {:name      (:tool-call/name tc)
                                 :arguments (:tool-call/arguments tc)
                                 :result    (:tool-call/result tc)})
                              (or tool-calls []))]
    (cond-> {:id      vec-storage-id
             :type    "transcript-turn"
             :content (or content "")
             :tags    (vec (concat
                             (when agent-id   [(str "agent:" agent-id)])
                             (when project-id [(str "project:" project-id)])
                             (when role       [(str "role:"   (name role))])
                             (mapv #(str "tool:" %) tool-call-names)))
             :metadata {:agent-id         (str agent-id)
                        :project-id       (str (or project-id "global"))
                        :turn             (long (or turn 0))
                        :role             (some-> role name)
                        :timestamp        (long (or timestamp 0))
                        :cost-usd         (double (or cost-usd 0.0))
                        :tool-calls       flat-tool-calls
                        :embedding-status (some-> embedding-status name)}}
      embedding (assoc :embedding embedding))))

(defn- qdrant-entry->transcript
  "Decode a qdrant entry back into a :transcript/* shape. Inverse of
   `entry->qdrant-entry`. Pure. Drops :score if present (callers attach it
   after this projection)."
  [{:keys [id metadata content]}]
  (let [{:keys [agent-id project-id turn role timestamp cost-usd
                tool-calls embedding-status]} (or metadata {})]
    {:transcript/vec-storage-id   id
     :transcript/agent-id         (str agent-id)
     :transcript/project-id       (str (or project-id "global"))
     :transcript/turn             (long (or turn 0))
     :transcript/role             (some-> role keyword)
     :transcript/content          (str (or content ""))
     :transcript/cost-usd         (double (or cost-usd 0.0))
     :transcript/timestamp        (long (or timestamp 0))
     :transcript/embedding-status (some-> embedding-status keyword)
     :transcript/tool-calls       (mapv (fn [tc]
                                          {:tool-call/name      (str (:name tc))
                                           :tool-call/arguments (str (:arguments tc))
                                           :tool-call/result    (str (:result tc))})
                                        (or tool-calls []))}))

(defn- search-result->hit
  "Decode a `search-similar` result row + attach :score. Pure."
  [{:keys [score payload id]}]
  (let [decoded (qdrant-entry->transcript {:id       id
                                           :content  (:content payload)
                                           :metadata (dissoc payload :content)})]
    (assoc decoded :score (double (or score 0.0)))))

;; =============================================================================
;; L2 Boundary — store record
;; =============================================================================

(defn- ensure-embedding!
  "If `entry` lacks `:embedding`, compute via `embed-fn` over its content.
   Returns the entry with `:embedding`. Throws if `embed-fn` returns nil
   (caller catches via `attempt`)."
  [embed-fn qdrant-entry]
  (if (:embedding qdrant-entry)
    qdrant-entry
    (let [v (embed-fn (:content qdrant-entry))]
      (when (or (nil? v) (zero? (count v)))
        (throw (ex-info "embed-fn returned empty vector"
                        {:content-len (count (str (:content qdrant-entry)))})))
      (assoc qdrant-entry :embedding v))))

(defrecord QdrantTranscriptStore [memory-store embed-fn collection-name agent-id]
  tstore/ITranscriptStore

  (append-entry! [_this entry]
    (attempt
     (when-not (:transcript/vec-storage-id entry)
       (throw (ex-info ":transcript/vec-storage-id required for QdrantTranscriptStore append"
                       {:entry-keys (keys entry)})))
     (let [qe (ensure-embedding! embed-fn (entry->qdrant-entry entry nil))
           id (proto/add-entry! memory-store qe)]
       (assoc entry :transcript/vec-storage-id (str id)))))

  (transcript-since [_this {:keys [turn] :or {turn -1}}]
    (attempt
     (let [results (proto/query-entries memory-store
                                        {:limit 10000
                                         :must-keyword {:agent-id [(str agent-id)]}})]
       (->> results
            (mapv qdrant-entry->transcript)
            (filterv #(> (:transcript/turn %) (long turn)))
            (sort-by :transcript/turn)
            vec))))

  (query-by-agent [_this aid]
    (attempt
     (let [results (proto/query-entries memory-store
                                        {:limit 10000
                                         :must-keyword {:agent-id [(str aid)]}})]
       (->> results
            (mapv qdrant-entry->transcript)
            (sort-by :transcript/turn)
            vec))))

  (query-by-time-range [_this start-ms end-ms]
    (attempt
     (let [results (proto/query-entries memory-store
                                        {:limit 10000
                                         :must-keyword {:agent-id [(str agent-id)]}})]
       (->> results
            (mapv qdrant-entry->transcript)
            (filterv (fn [e]
                       (let [ts (:transcript/timestamp e)]
                         (and (<= (long start-ms) ts)
                              (<= ts (long end-ms))))))
            (sort-by :transcript/timestamp)
            vec))))

  (fork-from-cursor [_this _cursor]
    (r/err :transcript-store/unsupported
           {:op       :fork-from-cursor
            :reason   "QdrantTranscriptStore does not support forking; use Datalevin/Datahike for branch-tree semantics."}))

  (close! [_this]
    (attempt
     (proto/disconnect! memory-store)
     {:closed? true}))

  tstore/ITranscriptIndex

  (semantic-search [_this {:keys [query agent-id project-id time-range role limit]
                            :or   {limit 20}}]
    (attempt
     (let [embedding (embed-fn query)
           must-kw   (cond-> {}
                       agent-id   (assoc :agent-id   [(str agent-id)])
                       project-id (assoc :project-id [(str project-id)])
                       role       (assoc :role       [(name role)]))
           ;; hive-qdrant.store/search-similar takes {:limit :embedding}; payload
           ;; filtering at search time isn't yet wired, so we over-fetch and
           ;; client-side filter — same approach `find-duplicate` uses for
           ;; types.
           {:keys [results]} (proto/search-similar memory-store query
                                                   {:limit (max (* 4 limit) 100)
                                                    :embedding embedding})
           hits      (mapv search-result->hit results)
           matches?  (fn [h]
                       (and (or (nil? agent-id)
                                (= (str agent-id) (:transcript/agent-id h)))
                            (or (nil? project-id)
                                (= (str project-id) (:transcript/project-id h)))
                            (or (nil? role)
                                (= (some-> role keyword) (:transcript/role h)))
                            (or (nil? time-range)
                                (let [[s e] time-range
                                      ts    (:transcript/timestamp h)]
                                  (and (<= (long s) ts) (<= ts (long e)))))))]
       (vec (take limit (filter matches? hits)))))))

;; =============================================================================
;; Factory
;; =============================================================================

(defn make-store
  "Construct a QdrantTranscriptStore.

   Required opts:
     :agent-id   string (used as default scope for query-by-agent / etc.)
     :embed-fn   (fn [text] vec-of-floats) — DIP: injected by caller. Wire
                 to hive-mcp.embeddings.service/embed-for-collection at the
                 call site (factory.clj does this).

   Optional:
     :collection-name string  — default \"hive_agent_transcripts\"
     :host            string  — qdrant host (default from hive-qdrant config)
     :port            long    — qdrant port
     :vector-size     long    — dimension (must match embed-fn output)
     :distance        keyword — :cosine (default) | :dot | :euclid
     :connect?        bool    — when true (default), opens the client on
                                construction. Set false in tests."
  [{:keys [agent-id embed-fn collection-name host port vector-size distance connect?]
    :or   {collection-name "hive_agent_transcripts"
           connect?        true
           distance        :cosine}}]
  (cond
    (nil? agent-id)
    (r/err :transcript-store/missing-agent-id {:opt :agent-id})

    (nil? embed-fn)
    (r/err :transcript-store/missing-embed-fn
           {:hint "QdrantTranscriptStore requires :embed-fn for vector indexing — wire to hive-mcp.embeddings.service at the factory call site."})

    :else
    (try
      (let [cfg            (cond-> {:collection-name collection-name
                                    :distance        distance}
                             host        (assoc :host host)
                             port        (assoc :port port)
                             vector-size (assoc :vector-size vector-size))
            mem-store      (qstore/create-store cfg)]
        (when connect?
          (proto/connect! mem-store cfg))
        (r/ok (->QdrantTranscriptStore mem-store embed-fn collection-name (str agent-id))))
      (catch Throwable t
        (log/warn "QdrantTranscriptStore creation failed:" (ex-message t))
        (r/err :transcript-store/qdrant-unavailable
               {:msg (ex-message t)
                :hint "Ensure hive-qdrant is on classpath and the qdrant server is reachable."})))))
