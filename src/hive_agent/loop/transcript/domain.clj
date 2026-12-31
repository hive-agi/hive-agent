;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.domain
  "Pure domain functions for transcript processing.

   No I/O, no side effects — all functions are referentially transparent.
   Used by the JSONL writer adapter and available for direct use in tests."
  (:require [clojure.data.json :as json]
            [hive-agent.loop.transcript.entry :as entry]
            [clojure.string :as str]))

;; =============================================================================
;; Entry Formatting (Pure)
;; =============================================================================

(defn format-entry
  "Format a message map into a JSONL-ready transcript entry.

   Arguments:
     msg  — message map {:role str :content str :tool_calls [...] ...}
     opts — {:turn int :cost-usd double}

   Returns: entry map with schema:
     {:role str :content str :turn int :timestamp long
      :tool-calls int :tool-names [str ...] :cost-usd double}

   v0.7.0: Added :tool-names — records which tools were called (not just count).
   Previously only the count was stored, making it impossible to debug what
   tools the model actually used (e.g., endless read_file/bash but zero file_write)."
  [msg {:keys [turn cost-usd] :or {turn 0 cost-usd 0.0}}]
  (let [content-str (str (or (:content msg) ""))
        raw-calls   (or (:tool_calls msg) [])
        tool-calls  (count raw-calls)
        tool-names  (mapv #(or (get-in % [:function :name]) "unknown") raw-calls)]
    (cond-> {:role       (or (:role msg) "unknown")
             :content    (subs content-str 0 (min 10000 (count content-str)))
             :turn       turn
             :timestamp  (System/currentTimeMillis)
             :tool-calls tool-calls
             :cost-usd   (or cost-usd 0.0)}
      (seq tool-names) (assoc :tool-names tool-names)
      ;; Additive (2026-09-30): reasoning and redacted tool-call arguments.
      (entry/thinking-of msg) (assoc :thinking (entry/thinking-of msg))
      (seq raw-calls)         (assoc :tool-call-summaries (entry/tool-call-summaries msg))
      (:tool_call_id msg)     (assoc :tool-call-id (str (:tool_call_id msg))
                                     :tool-ok (entry/tool-ok? (:content msg))))))

;; =============================================================================
;; Filtering (Pure)
;; =============================================================================

(defn should-record?
  "Determine whether a message should be recorded in the transcript.
   Filters out noise: nil messages, missing role, empty content with no tool calls."
  [msg]
  (boolean
   (and (some? msg)
        (some? (:role msg))
        (or (not (str/blank? (str (:content msg))))
            (seq (:tool_calls msg))))))

(defn entries-since-cursor
  "Filter entries to only those after the given cursor position.
   Pure filter — no I/O.

   Arguments:
     entries — vector of entry maps with :turn key
     cursor  — {:turn int} threshold

   Returns: vector of entries with :turn > cursor's :turn"
  [entries cursor]
  (let [turn-threshold (or (:turn cursor) 0)]
    (filterv #(> (:turn % 0) turn-threshold) entries)))

;; =============================================================================
;; Serialization (Pure)
;; =============================================================================

(defn parse-jsonl-line
  "Parse a single JSONL line string into a map.
   Returns: map with keyword keys."
  [line]
  (json/read-str line :key-fn keyword))

(defn serialize-entry
  "Serialize an entry map to a JSONL line string (no trailing newline)."
  [entry]
  (json/write-str entry))
