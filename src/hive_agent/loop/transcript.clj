;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript
  "JSONL sidechain transcript persistence — backward-compatible facade.

   Re-exports from:
   - hive-agent.loop.transcript.domain       (pure functions)
   - hive-agent.loop.transcript.jsonl-writer  (effectful adapter)

   Existing callers (loop/core.clj, loop/agentic.clj) need no changes."
  (:require [hive-agent.loop.transcript.domain :as domain]
            [hive-agent.loop.transcript.jsonl-writer :as writer]))

;; =============================================================================
;; Re-exports from domain (pure)
;; =============================================================================

(def format-entry
  "Format a message map into a JSONL-ready transcript entry. (Pure)"
  domain/format-entry)

(def should-record?
  "Determine whether a message should be recorded. (Pure)"
  domain/should-record?)

(def entries-since-cursor
  "Filter entries to only those after cursor position. (Pure)"
  domain/entries-since-cursor)

(def parse-jsonl-line
  "Parse a single JSONL line string into a map. (Pure)"
  domain/parse-jsonl-line)

(def serialize-entry
  "Serialize an entry map to a JSONL line string. (Pure)"
  domain/serialize-entry)

;; =============================================================================
;; Re-exports from writer (effectful)
;; =============================================================================

(def transcript-dir
  "Directory for JSONL transcript files."
  writer/transcript-dir)

(def make-jsonl-transcript
  "Create a new JSONL sidechain transcript for an agent-id."
  writer/make-jsonl-transcript)

(def append-transcript-entry!
  "Append a message to the JSONL sidechain transcript."
  writer/append-transcript-entry!)

(def set-turn!
  "Update the current turn counter on the sidechain transcript."
  writer/set-turn!)
