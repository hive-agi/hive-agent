;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.task-label
  "The short name of a task: the one line of a brief that says what the work
   is, cut to a bound.

   A brief often OPENS with standing rules (\"RULE ZERO: never push\") that
   every ling of a wave shares. Labelled by its first line, each ling of the
   wave then carries the same rule as its name, and the coordinator cannot
   tell them apart. So the label is the first line that is not such a
   preamble; a brief made only of preamble keeps its first line.

   What counts as preamble is data (`preamble-patterns`): a new spelling is
   one more entry. Stratum: Pure."
  (:require [clojure.string :as str]))

(def max-chars
  "Longest label, before the ellipsis that marks a cut."
  160)

(def preamble-patterns
  "A line matching any of these, after its leading markup is dropped, states
   a standing rule rather than the work. Kept NARROW on purpose: a pattern
   that also matches a task title relabels that task by its next line, which
   is worse than a rule slipping through. So a numbered rule, a `Rules:`
   heading, a shouted admonition word followed by a colon or bang, and a
   SHOUTED imperative (\"NEVER git push\") count; `Never-started sense: ...`,
   `Do not regress #12: ...` and `Note: flaky test ...` are titles."
  [#"(?i)^rule\s+(zero|one|two|three|#?\d+)\b"
   #"(?i)^rules?\s*:"
   #"^(IMPORTANT|WARNING|CAUTION|REMINDER|GUARD)\s*[:!]"
   #"^(NEVER|ALWAYS|DO NOT|MUST NOT|YOU MUST)\s"])

(defn preamble?
  "Is `line` a standing rule? Leading markdown markup (quote, emphasis,
   heading, bullet) is ignored. Pure."
  ([line] (preamble? preamble-patterns line))
  ([patterns line]
   (let [s (str/replace (str line) #"^[\s>*_`#-]+" "")]
     (boolean (some #(re-find % s) patterns)))))

(defn subject-line
  "The line of `task` that names the work: its first non-blank line that is
   not a `preamble?`, else its first non-blank line, else \"\". Trimmed. Pure."
  ([task] (subject-line preamble-patterns task))
  ([patterns task]
   (let [lines (->> (str/split-lines (str task)) (map str/trim) (remove str/blank?))]
     (or (first (remove #(preamble? patterns %) lines))
         (first lines)
         ""))))

(defn cut
  "`s` at most `n` characters, an ellipsis marking a cut. Pure."
  [s n]
  (let [s (str s)]
    (if (<= (count s) n) s (str (subs s 0 n) "…"))))

(defn label
  "The label of `task`: its `subject-line`, at most `n` (default `max-chars`)
   characters. Pure."
  ([task] (label task max-chars))
  ([task n] (cut (subject-line task) n)))
