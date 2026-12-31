;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.store
  "ITranscriptStore protocol — Dependency Inversion boundary for transcript persistence.

   Smell #13 fix: loop/core.clj hard-coded the JSONL writer as the only sink.
   This protocol lets any backend (Datahike, Datalevin, JSONL legacy, in-mem stub)
   plug in behind a single interface. run-agent takes an ITranscriptStore dep.

   Schema (normalized across all backends):
     :transcript/agent-id        string (indexed)
     :transcript/turn            long
     :transcript/role            keyword (:user | :assistant | :tool | :system)
     :transcript/content         string
     :transcript/cost-usd        double
     :transcript/timestamp       long (epoch ms)
     :transcript/tool-calls      ref, cardinality many
     :tool-call/name             string
     :tool-call/arguments        string (raw JSON for full fidelity)
     :tool-call/result           string
     :transcript/parent-msg      ref (self — thread tree for fork/resume)
     :transcript/kg-extracted-from ref (into KG node, optional)

   Contract:
     (append-entry! store entry)        → entry with :db/id (idempotent for same turn+agent)
     (transcript-since store cursor)    → vector of entries after cursor (:turn threshold)
     (query-by-agent store agent-id)    → vector of entries for agent, ordered by turn
     (query-by-time-range store a b)    → vector of entries where a ≤ timestamp ≤ b
     (fork-from-cursor store cursor)    → new store scoped to a branch at cursor
     (close! store)                     → release resources, returns {:closed? true}"
  (:require [clojure.string :as str]
            [hive-agent.loop.transcript.entry :as entry]
            [hive-dsl.result :as r]))
(defmacro ^:private attempt [& body]
  `(try (r/ok (do ~@body)) (catch Throwable t# (r/err :transcript-store/exception {:msg (.getMessage t#)}))))
(defn- value [res] (if (and (map? res) (contains? res :ok)) (:ok res) res))
(defn- ok? [res] (and (map? res) (contains? res :ok)))


;; =============================================================================
;; Schema (shared datalog shape for Datahike/Datalevin)
;; =============================================================================

(def transcript-schema
  "Datalog schema applied to both Datahike and Datalevin backends.
   Keeps the two impls on-wire compatible so test suites can round-trip
   identical data between them.

   Split-store extension (2026-05-08): :embedding-status, :embedding-attempts,
   and :vec-storage-id support the SplitTranscriptStore that pairs Datalevin
   (structural source-of-truth) with any vector index backend (qdrant,
   milvus, future). The :vec-storage-id attr is intentionally backend-
   neutral — only the adapter ns (e.g. qdrant_store.clj) translates to/from
   a vendor-specific id.
   Vanilla single-store backends ignore these — they only matter when the
   :split-qdrant-datalevin factory arm is selected."
  [{:db/ident       :transcript/agent-id
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         "Unique agent session identifier"}
   {:db/ident       :transcript/project-id
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         "Project scope this entry belongs to (default: \"global\")"}
   {:db/ident       :transcript/turn
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         "Monotonic turn counter within agent session"}
   {:db/ident       :transcript/role
    :db/valueType   :db.type/keyword
    :db/cardinality :db.cardinality/one
    :db/doc         ":user | :assistant | :tool | :system"}
   {:db/ident       :transcript/content
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/doc         "Message body (may be truncated to 10k)"}
   {:db/ident       :transcript/cost-usd
    :db/valueType   :db.type/double
    :db/cardinality :db.cardinality/one}
   {:db/ident       :transcript/timestamp
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         "Epoch millis when entry was recorded"}
   {:db/ident       :transcript/tool-calls
    :db/valueType   :db.type/ref
    :db/cardinality :db.cardinality/many
    :db/doc         "Refs to :tool-call entities invoked in this entry"}
   {:db/ident       :tool-call/name
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident       :tool-call/arguments
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/doc         "Raw JSON payload — stored as string for full fidelity"}
   {:db/ident       :tool-call/result
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident       :tool-call/id
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/doc         "Provider call id (tool_use id / call_…) — pairs the call with its tool-result row (additive 2026-09-30)"}
   {:db/ident       :transcript/thinking
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/doc         "Readable reasoning the provider returned with this assistant turn (Anthropic thinking, Responses summary, reasoning_content); bounded, encrypted blocks never stored (additive 2026-09-30)"}
   {:db/ident       :transcript/tool-call-id
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/doc         "On a :tool row: the call id this result answers (additive 2026-09-30)"}
   {:db/ident       :transcript/tool-name
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/doc         "On a :tool row: the tool that produced this result (additive 2026-09-30)"}
   {:db/ident       :transcript/tool-ok?
    :db/valueType   :db.type/boolean
    :db/cardinality :db.cardinality/one
    :db/doc         "On a :tool row: false when the result is the bridge's Error: shape (additive 2026-09-30)"}
   {:db/ident       :transcript/tool-duration-ms
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/one
    :db/doc         "On a :tool row: wall time of the call in ms, when the bridge stamped it (additive 2026-09-30)"}
   {:db/ident       :transcript/kanban-task-id
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         "The kanban card the run that wrote this entry serves, when it serves one; a reader asks what was said about a card by it (additive 2026-12-06)"}
   {:db/ident       :transcript/parent-msg
    :db/valueType   :db.type/ref
    :db/cardinality :db.cardinality/one
    :db/doc         "Parent entry (thread tree for fork/resume)"}
   {:db/ident       :transcript/kg-extracted-from
    :db/valueType   :db.type/ref
    :db/cardinality :db.cardinality/one
    :db/doc         "Optional pointer into KG node derived from this entry"}
   {:db/ident       :transcript/embedding-status
    :db/valueType   :db.type/keyword
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         "SplitTranscriptStore watermark: :pending | :ready | :failed. Only meaningful when split index is wired; nil otherwise."}
   {:db/ident       :transcript/embedding-attempts
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/one
    :db/doc         "Count of embedding attempts (sweeper increments on retry)."}
   {:db/ident       :transcript/vec-storage-id
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one
    :db/index       true
    :db/doc         "UUID linking this entry to its point in the vector-index half of a SplitTranscriptStore. Backend-neutral: any ITranscriptIndex impl owns the lookup semantics."}])

;; =============================================================================
;; Protocol (DIP boundary)
;; =============================================================================

(defprotocol ITranscriptStore
  "Persistence boundary for agent transcripts.

   Implementations MUST satisfy the contract exercised by
   hive-agent.loop.transcript.store-property-test/protocol-suite."

  (append-entry! [store entry]
    "Append a single entry map. Returns Result<entry>.
     Entry keys: :transcript/agent-id :transcript/turn :transcript/role
                 :transcript/content :transcript/cost-usd :transcript/timestamp
                 [:transcript/tool-calls] [:transcript/parent-msg]")

  (transcript-since [store cursor]
    "Return vector of entries with :transcript/turn > (:turn cursor).
     Ordered by turn ascending. Returns Result<vector>.")

  (query-by-agent [store agent-id]
    "Return all entries for agent-id ordered by turn. Returns Result<vector>.")

  (query-by-time-range [store start-ms end-ms]
    "Return entries where start-ms ≤ :transcript/timestamp ≤ end-ms.
     Returns Result<vector>.")

  (fork-from-cursor [store cursor]
    "Create a branch store whose root is the entry at cursor.
     Used for resume/replay. Returns Result<ITranscriptStore>.")

  (close! [store]
    "Release any backing resources. Returns Result<{:closed? true}>."))

(defprotocol ITranscriptIndex
  "Semantic-search boundary for transcripts (sibling to ITranscriptStore per ISP).

   Backends that index transcript content for vector retrieval implement this.
   Pure structural backends (Datalevin/Datahike/JSONL) do NOT — they only
   implement ITranscriptStore. The SplitTranscriptStore composes a structural
   ITranscriptStore with an ITranscriptIndex into one external surface."

  (semantic-search [index opts]
    "Vector-rank transcript entries against a natural-language query.

     opts:
       :query        string  — required, the search text.
       :agent-id     string? — optional payload filter.
       :project-id   string? — optional payload filter.
       :time-range   [start-ms end-ms]? — optional payload filter.
       :role         keyword? — optional payload filter (:user|:assistant|:tool|:system).
       :limit        long?   — default 20.

     Returns Result<vector> where each hit is an enriched entry map
     (:transcript/* keys + :score double) — index implementations enrich
     by joining payload back to the canonical structural entry."))

;; =============================================================================
;; Entry Normalization
;; =============================================================================

(defn normalize-entry
  "Translate a loose message map {:role :content :tool_calls ...} into the
   canonical :transcript/* namespaced schema. Pure but for the timestamp.

   Additive fields (2026-09-30), each written only when present on MSG:
     :thinking      → :transcript/thinking (bounded)
     :tool-call-id  → :transcript/tool-call-id
     :tool-name     → :transcript/tool-name
     :ok?           → :transcript/tool-ok?
     :duration-ms   → :transcript/tool-duration-ms
   and per tool call :tool-call/id. Tool-call arguments pass through
   `entry/redact-arguments` (secret keys masked, bounded).

   Additive (2026-12-06): opts :kanban-task-id (or the same key on MSG)
   -> :transcript/kanban-task-id, the card the writing run serves. Absent,
   the entry carries no card, exactly as before.

   Additive (2026-12-06): opts :timestamp (or :timestamp on MSG), epoch ms,
   is the entry's time when given (an ingest replays recorded lines);
   absent, the clock is read as before."
  [msg {:keys [agent-id turn cost-usd kanban-task-id timestamp] :or {turn 0 cost-usd 0.0}}]
  (let [role        (some-> (:role msg) (name) keyword)
        raw-calls   (or (:tool_calls msg) [])
        content-str (str (or (:content msg) ""))
        trimmed     (subs content-str 0 (min 10000 (count content-str)))
        tool-ents   (mapv (fn [tc]
                            (cond-> {:tool-call/name      (str (or (get-in tc [:function :name])
                                                                   (:name tc)
                                                                   "unknown"))
                                     :tool-call/arguments (or (entry/redact-arguments
                                                               (or (get-in tc [:function :arguments])
                                                                   (:arguments tc) ""))
                                                              "")
                                     :tool-call/result    (str (or (:result tc) ""))}
                              (:id tc) (assoc :tool-call/id (str (:id tc)))))
                          raw-calls)
        thinking    (entry/bounded (:thinking msg) entry/max-thinking-chars)
        card        (some-> (or kanban-task-id (:kanban-task-id msg)) str)]
    (cond-> {:transcript/agent-id  (str agent-id)
             :transcript/turn      (long turn)
             :transcript/role      (or role :unknown)
             :transcript/content   trimmed
             :transcript/timestamp (let [ts (or timestamp (:timestamp msg))]
                                     (if (number? ts) (long ts) (System/currentTimeMillis)))}
      ;; nil cost-usd is an UNPRICED call (hive-agent.cost/usd): the entry
      ;; carries no cost rather than a 0.0 a digest would sum as free.
      (number? cost-usd)             (assoc :transcript/cost-usd (double cost-usd))
      (seq tool-ents)                (assoc :transcript/tool-calls tool-ents)
      (not (str/blank? thinking))    (assoc :transcript/thinking thinking)
      (:tool-call-id msg)            (assoc :transcript/tool-call-id (str (:tool-call-id msg)))
      (:tool-name msg)               (assoc :transcript/tool-name (str (:tool-name msg)))
      (boolean? (:ok? msg))          (assoc :transcript/tool-ok? (:ok? msg))
      (number? (:duration-ms msg))   (assoc :transcript/tool-duration-ms (long (:duration-ms msg)))
      (not (str/blank? card))        (assoc :transcript/kanban-task-id card))))

;; =============================================================================
;; Factory (resolved via hive-agent.config)
;; =============================================================================

(defn make-store
  "Factory dispatch on backend keyword. Called by config/resolve-transcript-store.

   backends:
     :datahike                — Datahike store (bitemporal, history/as-of)
     :datalevin               — Datalevin LMDB-backed (fast, append-heavy)
     :jsonl-legacy            — JSONL file (back-compat fallback)
     :split-qdrant-datalevin  — SplitTranscriptStore: Datalevin (structural) +
                                hive-qdrant (semantic index). opts must include
                                :embed-fn for the qdrant half. Other opts
                                (root, project-id, collection-name, …) flow
                                through to each half."
  [backend opts]
  (case backend
    :datahike     ((requiring-resolve 'hive-agent.loop.transcript.datahike-store/make-store)  opts)
    :datalevin    ((requiring-resolve 'hive-agent.loop.transcript.datalevin-store/make-store) opts)
    :jsonl-legacy ((requiring-resolve 'hive-agent.loop.transcript.jsonl-writer/make-store)    opts)

    :split-qdrant-datalevin
    (let [dl-make (requiring-resolve 'hive-agent.loop.transcript.datalevin-store/make-store)
          q-make  (requiring-resolve 'hive-agent.loop.transcript.qdrant-store/make-store)
          sp-make (requiring-resolve 'hive-agent.loop.transcript.split-store/make-store)
          dl-r    (dl-make opts)]
      (if-not (r/ok? dl-r)
        dl-r
        (let [q-r (q-make opts)]
          (if-not (r/ok? q-r)
            q-r
            (sp-make {:structural (:ok dl-r)
                      :index      (:ok q-r)
                      :on-pending (:on-pending opts)})))))

    (r/err :transcript-store/unknown-backend
            {:backend backend
             :valid   [:datahike :datalevin :jsonl-legacy :split-qdrant-datalevin]})))

;; =============================================================================
;; Convenience: wrap a raw LLM message through normalize → append-entry!
;; =============================================================================

(defn record-message!
  "High-level record helper: normalize a raw LLM message and append it.
   Used by loop/core.clj so callers never build transcript/* maps by hand."
  [store msg opts]
  (append-entry! store (normalize-entry msg opts)))