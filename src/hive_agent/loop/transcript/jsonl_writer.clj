;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.jsonl-writer
  "Legacy JSONL file adapter for transcript persistence.

   Retrofitted in smell #13 refactor to implement ITranscriptStore so it
   sits behind the same DIP boundary as the datahike / datalevin backends.
   Selected via (config/resolve-transcript-store) when backend = :jsonl-legacy.

   Also retains the original ISidechainTranscript impl for back-compat with
   hive-contracts.agent.ports during the migration window.

   CC-parity: mirrors Claude Code's recordSidechainTranscript pattern —
   fire-and-forget append, one JSONL per agent, read-back for fork/resume."
  (:require [hive-contracts.agent.ports :as proto]
            [hive-agent.loop.transcript.domain :as domain]
            [hive-agent.loop.transcript.store :as store]
            [hive-dsl.result :as r]
            [clojure.data.json :as json]
            [clojure.java.io :as io])
  (:import [java.io File]))

(defmacro ^:private attempt [& body]
  `(try (r/ok (do ~@body)) (catch Throwable t# (r/err :transcript-store/exception {:msg (.getMessage t#)}))))
(defn- value [res] (if (and (map? res) (contains? res :ok)) (:ok res) res))
(defn- ok? [res] (and (map? res) (contains? res :ok)))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const transcript-dir "/tmp/hive-transcripts")

;; =============================================================================
;; File I/O Helpers
;; =============================================================================

(defn- ensure-transcript-dir!
  "Create the transcript directory if it doesn't exist."
  []
  (.mkdirs (File. transcript-dir)))

(defn- jsonl-path
  "Return the JSONL file path for a given agent-id."
  [agent-id]
  (str transcript-dir "/" agent-id ".jsonl"))

(defn- append-jsonl!
  "Append a single JSON line to the JSONL file.
   Synchronous — no buffering, each call is a complete write."
  [path entry]
  (spit path (str (domain/serialize-entry entry) "\n") :append true))

(defn- read-jsonl
  "Read all entries from a JSONL file. Returns vector of maps.
   Returns empty vector if file doesn't exist."
  [path]
  (let [f (File. ^String path)]
    (if (.exists f)
      (with-open [rdr (io/reader f)]
        (mapv domain/parse-jsonl-line (line-seq rdr)))
      [])))

;; =============================================================================
;; Normalized-entry helpers (ITranscriptStore uses :transcript/* schema)
;; =============================================================================

(defn- entry->jsonl-map
  "Translate a normalized :transcript/* entry into the flat JSONL shape
   the legacy writer/reader has used since v0.5.0."
  [entry]
  (cond-> {:role       (some-> (:transcript/role entry) name)
           :content    (:transcript/content entry)
           :turn       (:transcript/turn entry)
           :timestamp  (:transcript/timestamp entry)
           :cost-usd   (:transcript/cost-usd entry)
           :tool-calls (count (:transcript/tool-calls entry []))
           :tool-names (mapv :tool-call/name (:transcript/tool-calls entry []))
           :agent-id   (:transcript/agent-id entry)}
    ;; Additive (2026-09-30); old lines simply lack these keys.
    (:transcript/thinking entry)         (assoc :thinking (:transcript/thinking entry))
    (:transcript/tool-call-id entry)     (assoc :tool-call-id (:transcript/tool-call-id entry))
    (:transcript/tool-name entry)        (assoc :tool-name (:transcript/tool-name entry))
    (some? (:transcript/tool-ok? entry)) (assoc :tool-ok (:transcript/tool-ok? entry))
    (:transcript/tool-duration-ms entry) (assoc :tool-duration-ms (:transcript/tool-duration-ms entry))))

(defn- jsonl-map->entry
  "Inverse of entry->jsonl-map — parse a legacy line into the normalized
   :transcript/* shape so reads through ITranscriptStore return a schema
   identical to the datalog backends."
  [m]
  (cond-> {:transcript/agent-id  (:agent-id m)
           :transcript/turn      (or (:turn m) 0)
           :transcript/role      (some-> (:role m) keyword)
           :transcript/content   (or (:content m) "")
           :transcript/cost-usd  (or (:cost-usd m) 0.0)
           :transcript/timestamp (or (:timestamp m) 0)}
    (seq (:tool-names m))
    (assoc :transcript/tool-calls
           (mapv #(hash-map :tool-call/name %
                            :tool-call/arguments ""
                            :tool-call/result "")
                 (:tool-names m)))
    (:thinking m)          (assoc :transcript/thinking (:thinking m))
    (:tool-call-id m)      (assoc :transcript/tool-call-id (:tool-call-id m))
    (:tool-name m)         (assoc :transcript/tool-name (:tool-name m))
    (some? (:tool-ok m))   (assoc :transcript/tool-ok? (:tool-ok m))
    (:tool-duration-ms m)  (assoc :transcript/tool-duration-ms (:tool-duration-ms m))))

(defn- turn-gt [entries cursor-turn]
  (->> entries
       (filterv #(> (long (or (:transcript/turn %) 0)) (long cursor-turn)))
       (sort-by :transcript/turn)
       vec))

(defn- within-range [entries a b]
  (->> entries
       (filterv #(<= (long a) (long (or (:transcript/timestamp %) 0)) (long b)))
       (sort-by :transcript/timestamp)
       vec))

;; =============================================================================
;; JsonlTranscriptStore — ITranscriptStore impl (smell #13 retrofit)
;; =============================================================================

(defrecord JsonlTranscriptStore [agent-id path]
  store/ITranscriptStore

  (append-entry! [_this entry]
    (attempt
     (append-jsonl! path (entry->jsonl-map entry))
     entry))

  (transcript-since [_this cursor]
    (attempt
     (let [entries (mapv jsonl-map->entry (read-jsonl path))]
       (turn-gt entries (long (or (:turn cursor) 0))))))

  (query-by-agent [_this aid]
    (attempt
     (->> (read-jsonl path)
          (mapv jsonl-map->entry)
          (filterv #(= aid (:transcript/agent-id %)))
          (sort-by :transcript/turn)
          vec)))

  (query-by-time-range [_this a b]
    (attempt
     (-> (read-jsonl path)
         (->> (mapv jsonl-map->entry))
         (within-range a b))))

  (fork-from-cursor [_this cursor]
    ;; JSONL is append-only — a fork is a new file derived from entries
    ;; at or before the cursor. Simplest impl: return a new store writing
    ;; to a fork path and seeded with the pre-cursor history.
    (attempt
     (let [cursor-turn (long (or (:turn cursor) 0))
           src         (read-jsonl path)
           fork-path   (str path ".fork-" cursor-turn)
           kept        (filterv #(<= (long (or (:turn %) 0)) cursor-turn) src)]
       (ensure-transcript-dir!)
       (doseq [e kept]
         (spit fork-path (str (json/write-str e) "\n") :append true))
       (->JsonlTranscriptStore agent-id fork-path))))

  (close! [_this]
    ;; No persistent handle — writes are synchronous spits.
    (r/ok {:closed? true})))

(defn make-store
  "Factory used by store/make-store when backend = :jsonl-legacy."
  [{:keys [agent-id]}]
  (ensure-transcript-dir!)
  (r/ok (->JsonlTranscriptStore agent-id (jsonl-path agent-id))))

;; =============================================================================
;; Back-compat: JsonlSidechainTranscript (hive-mcp ISidechainTranscript)
;; =============================================================================

(defrecord JsonlSidechainTranscript
           [agent-id          ;; string — unique agent session ID
            path              ;; string — JSONL file path
            turn-atom         ;; atom int — current turn counter (set by caller)
            entry-count-atom] ;; atom int — total entries written

  proto/ISidechainTranscript

  (transcript-path [_this]
    path)

  (flush-transcript! [_this]
    ;; No-op: spit is synchronous, writes are already flushed to disk.
    {:flushed? true :entries @entry-count-atom})

  (transcript-since [_this cursor]
    (let [entries (read-jsonl path)]
      (domain/entries-since-cursor entries cursor))))

(defn make-jsonl-transcript
  "Create a legacy ISidechainTranscript. Prefer (store/make-store :jsonl-legacy ...)
   for new code — this exists only for hive-mcp compat during migration."
  [agent-id]
  (ensure-transcript-dir!)
  (->JsonlSidechainTranscript
   agent-id
   (jsonl-path agent-id)
   (atom 0)
   (atom 0)))

;; =============================================================================
;; Append API (called from loop/core.clj record-transcript!)
;; =============================================================================

(defn append-transcript-entry!
  "Legacy append helper retained for callers that still hold a
   JsonlSidechainTranscript. New code should use store/record-message!
   through the ITranscriptStore boundary instead."
  [transcript msg opts]
  (let [entry (domain/format-entry msg opts)]
    (append-jsonl! (:path transcript) entry)
    (swap! (:entry-count-atom transcript) inc)
    entry))

(defn set-turn!
  "Update the current turn counter on the sidechain transcript."
  [transcript turn]
  (reset! (:turn-atom transcript) turn))
