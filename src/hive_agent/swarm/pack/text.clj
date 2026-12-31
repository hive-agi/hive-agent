;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.pack.text
  "The one message a lead sends up about its pack: the counts, a line for every
   child that needs a reader, then the completed ones, then what the pack does
   not know. Only completed children are left out when it is too long, and only
   what a ling wrote is shortened. Pure."
  (:require [clojure.string :as str]
            [hive-agent.swarm.pack.ends :as ends]
            [malli.core :as m]))

(def default-max-chars
  "Length the text is cut to. A pack in trouble can be longer."
  4000)

(def ^:private words-chars 200)

(def ^:private words-caps
  "Lengths of the words of a ling to try, widest first, when the children that
   may not be left out do not fit."
  [words-chars 60 0])

(def ^:private left-out-chars
  "Room kept for the line that says how many children were left out."
  60)

(def ^:private memory-id "\\d{14}-[0-9a-f]{8}")

(def ^:private report-id-re
  (re-pattern (str "(?i)\\breport\\b[^.\\n]{0,40}?(" memory-id ")")))

(def ^:private cut-id-re
  "An id cut in the middle, at the end of a text."
  #"(?<![0-9a-f-])\d{8,14}(?:-[0-9a-f]{0,7})?$")

(defn- one-line [s]
  (str/trim (str/replace (str s) #"\s+" " ")))

(defn- head-of
  "The first `n` characters of `s`, one less when that would halve a letter that
   takes two (an emoji)."
  [n s]
  (let [n (if (and (pos? n) (Character/isHighSurrogate (.charAt ^String s (dec n)))) (dec n) n)]
    (subs s 0 n)))

(defn clip
  "`s` on one line, cut to `cap` characters, or nil when nothing is left. No id
   is cut in the middle, and the id of a report the cut would lose is put back."
  [cap s]
  (let [s (one-line s)]
    (if (<= (count s) cap)
      (not-empty s)
      (let [kept  (str/trimr (str/replace (head-of (max 0 (dec cap)) s) cut-id-re ""))
            lost  (remove #(str/includes? kept %) (distinct (map second (re-seq report-id-re s))))
            parts (cond-> []
                    (seq kept) (conj (str kept "…"))
                    (seq lost) (conj (str "report " (str/join ", " (take 2 lost)))))]
        (not-empty (str/join " " parts))))))

(defn- line
  "The line of `row`, the words of the ling cut to `cap`."
  [cap {:keys [agent outcome turns card facts words]}]
  (let [why (concat facts (some-> (clip cap words) vector))]
    (str "- " agent ": " (name outcome)
         (when turns (str ", " turns " turns"))
         (when card (str ", card " card))
         (when (seq why) (str ": " (str/join "; " why))))))

(defn- length [lines]
  (transduce (map (comp inc count)) + 0 lines))

(defn- kept-lines
  "A line for every one of `rows`, with the longest words that fit `room`."
  [rows room]
  (let [tries (map (fn [cap] (mapv #(line cap %) rows)) words-caps)]
    (or (first (filter #(<= (length %) room) tries))
        (last tries))))

(defn- completed-lines
  "As many of the completed `rows` as fit `room`, and how many were left out."
  [rows room]
  (let [lines (mapv #(line words-chars %) rows)]
    (if (<= (length lines) room)
      lines
      (let [ends (rest (reductions + 0 (map (comp inc count) lines)))
            kept (count (take-while #(<= % (- room left-out-chars)) ends))]
        (conj (subvec lines 0 kept)
              (str "(" (- (count lines) kept) " more completed left out)"))))))

(defn- turns-words [{:keys [used unknown]}]
  (str (if used (str used " turns used") "Turns used: unknown")
       (when (and used (pos? unknown)) (str ", not known for " unknown))
       "."))

(defn- headline [{:keys [lead incomplete]} rows turns]
  (let [n      (count rows)
        counts (frequencies (map :outcome rows))]
    (str "Pack of " lead ": "
         (cond
           (pos? n)         (str n (if (= 1 n) " child: " " children: ")
                                 (str/join ", " (keep #(when-let [c (counts %)] (str c " " (name %))) ends/outcomes))
                                 ". " (turns-words turns))
           (seq incomplete) "no child found in the sources that answered."
           :else            "no children recorded."))))

(defn- incomplete-line [incomplete]
  (when (seq incomplete)
    (str "INCOMPLETE: " (str/join ", " incomplete) ". Children or their ends can be missing here.")))

(defn text
  "The message about `rows`, in their order, with `turns` used in all. A row that
   is :kept is never left out."
  [{:keys [max-chars note incomplete] :as facts} rows turns]
  (let [head  (into [(headline facts rows turns)] (some-> (incomplete-line incomplete) vector))
        foot  (when note [note])
        room  (- (or max-chars default-max-chars) (length head) (length foot))
        kept  (kept-lines (filter :kept rows) room)
        done  (completed-lines (remove :kept rows) (- room (length kept)))]
    (str/join "\n" (concat head kept done foot))))

(m/=> clip [:=> [:cat [:int {:min 0}] [:maybe :string]] [:maybe :string]])
(m/=> text [:=> [:cat [:map [:lead :string]] [:sequential :map] :map] :string])
