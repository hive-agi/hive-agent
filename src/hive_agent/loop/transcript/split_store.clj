;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.split-store
  "SplitTranscriptStore — composes a structural ITranscriptStore (Datalevin)
   with an ITranscriptIndex (Qdrant) into a single external ITranscriptStore +
   ITranscriptIndex surface.

   CPPB role: Pipeline. Coordinates the split-write protocol and delegates
   reads to the appropriate half:

     append-entry! → Datalevin tx (sync, COMMIT POINT, :embedding-status :pending)
                     → emit `:transcript/embed-pending` event (async embed+upsert)

     query-by-agent / transcript-since / query-by-time-range / fork-from-cursor
                     → delegate to structural store (full fidelity, fast).

     semantic-search → delegate to index store (qdrant). The index returns
                     hits with `:transcript/*` shape + `:score` already
                     populated; enrichment from structural is opt-in via
                     `:enrich? true` in opts.

   Atomicity: structural is source-of-truth; the index is a derived view
   that may temporarily lag (`:pending`) or fail (`:failed`). The sweeper
   re-emits `:transcript/embed-pending` for stuck rows — see sweeper.clj.

   DIP: the embedding hop is owned by the event slice (`:fx/embed-text` +
   `:fx/qdrant-upsert`). When the event bridge is unavailable (e.g. early
   bootstrap, tests), pass `:on-pending` as a synchronous callback that
   completes the Qdrant upsert inline. The split store itself never imports
   hive-events — it only fires a callback that the wiring layer attaches."
  (:require [hive-agent.loop.transcript.store :as tstore]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log])
  (:import [java.util UUID]))

(defmacro ^:private attempt [& body]
  `(try (r/ok (do ~@body))
        (catch Throwable t#
          (r/err :transcript-store/exception {:msg (.getMessage t#)}))))

;; =============================================================================
;; L1 Calculations — pure
;; =============================================================================

(defn- new-vec-storage-id [] (str (UUID/randomUUID)))

(defn- annotate-for-split
  "Pure: ensure the entry carries the split-watermark fields. Idempotent —
   if `:transcript/vec-storage-id` is already present, it's preserved.
   The id is backend-neutral; the index adapter (qdrant/milvus/...) is
   responsible for using it as the primary key in its own store."
  [entry]
  (cond-> entry
    (nil? (:transcript/vec-storage-id     entry)) (assoc :transcript/vec-storage-id     (new-vec-storage-id))
    (nil? (:transcript/embedding-status   entry)) (assoc :transcript/embedding-status   :pending)
    (nil? (:transcript/embedding-attempts entry)) (assoc :transcript/embedding-attempts 0)))

(defn- on-pending-noop
  "Default `:on-pending` callback: log + drop. Suitable when the event
   slice handles `:transcript/embed-pending` for us."
  [entry]
  (log/debug "SplitTranscriptStore append-entry! :pending"
             {:agent-id       (:transcript/agent-id entry)
              :turn           (:transcript/turn entry)
              :vec-storage-id (:transcript/vec-storage-id entry)})
  (r/ok entry))

;; =============================================================================
;; L2 Boundary — store record
;; =============================================================================

(defrecord SplitTranscriptStore [structural index on-pending]
  tstore/ITranscriptStore

  (append-entry! [_this entry]
    (let [annotated  (annotate-for-split entry)
          structural-result (tstore/append-entry! structural annotated)]
      (if (r/ok? structural-result)
        (do
          ;; Fire-and-forget embed+upsert. Failures here MUST NOT roll back
          ;; the structural commit — the entry stays :pending and the
          ;; sweeper retries.
          (try ((or on-pending on-pending-noop) annotated)
               (catch Throwable t
                 (log/warn "SplitTranscriptStore on-pending callback threw:"
                           (ex-message t))))
          (r/ok annotated))
        structural-result)))

  (transcript-since   [_this cursor]      (tstore/transcript-since    structural cursor))
  (query-by-agent     [_this agent-id]    (tstore/query-by-agent      structural agent-id))
  (query-by-time-range [_this start end]  (tstore/query-by-time-range structural start end))

  (fork-from-cursor [_this cursor]
    (tstore/fork-from-cursor structural cursor))

  (close! [_this]
    (let [s-close (try (tstore/close! structural) (catch Throwable _ nil))
          i-close (try (tstore/close! index)      (catch Throwable _ nil))]
      (r/ok {:closed?    true
             :structural s-close
             :index      i-close})))

  tstore/ITranscriptIndex

  (semantic-search [_this opts]
    (if (satisfies? tstore/ITranscriptIndex index)
      (tstore/semantic-search index opts)
      (r/err :transcript-store/index-unavailable
             {:hint   "SplitTranscriptStore was built without an ITranscriptIndex."}))))

;; =============================================================================
;; Public coordination ops (sweeper / event-fx use these)
;; =============================================================================

(defn structural-store
  "Return the structural half. Used by the sweeper to scan :pending rows."
  [^SplitTranscriptStore split]
  (:structural split))

(defn index-store
  "Return the index half. Used by event fx to upsert vectors directly."
  [^SplitTranscriptStore split]
  (:index split))

;; =============================================================================
;; Factory
;; =============================================================================

(defn make-store
  "Compose a SplitTranscriptStore.

   Required opts:
     :structural   IT̃ranscriptStore — typically a DatalevinTranscriptStore.
     :index        ITranscriptIndex (and ideally ITranscriptStore) — typically
                   a QdrantTranscriptStore. The split DOES NOT call the
                   index's `append-entry!` itself — the embed-then-upsert
                   path is owned by the event slice (`:on-pending` callback).

   Optional:
     :on-pending   (fn [entry] Result) — called after the structural commit
                   succeeds. Default = `on-pending-noop` (assumes the event
                   slice picks it up). For inline / synchronous deployments,
                   pass a callback that drives `(append-entry! index entry)`
                   directly."
  [{:keys [structural index on-pending]}]
  (cond
    (nil? structural)
    (r/err :transcript-store/missing-structural
           {:hint "SplitTranscriptStore requires a structural ITranscriptStore (typically Datalevin)."})

    (nil? index)
    (r/err :transcript-store/missing-index
           {:hint "SplitTranscriptStore requires an ITranscriptIndex (typically Qdrant)."})

    :else
    (r/ok (->SplitTranscriptStore structural index on-pending))))
