;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.vitals
  "A run's VITALS: whether it is making progress, read off what it did.

   A turn count says how long a run has gone; it says nothing about whether
   the run is getting anywhere. Fifty turns of distinct reads and edits is a
   run that should go on; fifty turns of the same failing call is a run that
   should not have reached twenty. The :vitals budget judge
   (hive-agent.loop.budget) decides on THIS, not on the number.

   One record per model turn, built from the response and the results of its
   tool calls:

     {:calls  [[name arguments] ...]   the calls the turn made
      :failed n                        how many of them failed
      :writes n                        how many look like a change to the world
      :text?  bool}                    whether the turn said anything

   Both kernels build the same records. bb-ling steps them over each response
   (tool results ride as metadata, hive-agent.loop.repeat-break/tool-results);
   loop.core rebuilds them from its message history (`from-messages`). The log
   is a bounded fold, so either way the judge reads the same value.

   `measure` reduces a window of records to numbers; `diagnose` reads the
   numbers as one of three states:

     :vitals/live     distinct work, few failures, no call dominating
     :vitals/stuck    a loop: one call dominating, mostly failures, or no
                      tool calls at all
     :vitals/unclear  neither; a coordinator should look

   Thresholds are data (`default-thresholds`), overridable per budget.

   Stratification: L0 vocabulary, L1 calculations. No I/O, no atoms. Runs
   under the JVM, babashka and cljs."
  (:require [clojure.string :as str]
            [hive-agent.loop.repeat-break :as rb]))

;; =============================================================================
;; L0: vocabulary
;; =============================================================================

(def max-log
  "Records a log keeps. A judge reads at most one lease of them."
  256)

(def empty-log [])

(def write-tool-words
  "Fragments of tool names that read as a change to the world rather than a
   look at it. Matched as lower-case substrings."
  ["write" "edit" "replace" "splice" "insert" "patch" "apply" "commit"
   "create" "delete" "rename" "refactor" "stage" "push" "move"])

(def default-thresholds
  "What each diagnosis requires. Ratios are 0..1.

     :min-turns         fewer records than this is always :unclear
     :stuck-repeat      a single call this share of all calls is a loop
     :stuck-repeat-min  ... and it must repeat at least this many times
     :stuck-failure     this share of calls failing is a loop
     :stuck-novelty     distinct/total calls below this is a loop
     :live-novelty      distinct/total at or above this can be live
     :live-novelty-w    ... relaxed to this when the run is writing
     :live-failure      failure share below this can be live"
  {:min-turns        5
   :stuck-repeat     0.5
   :stuck-repeat-min 4
   :stuck-failure    0.7
   :stuck-novelty    0.25
   :live-novelty     0.5
   :live-novelty-w   0.35
   :live-failure     0.4})

;; =============================================================================
;; L1: records
;; =============================================================================

(defn write-tool?
  "True when the tool `tool-name` reads as a write. Pure."
  [tool-name]
  (let [n (str/lower-case (str tool-name))]
    (boolean (some #(str/includes? n %) write-tool-words))))

(defn- call-of [{:keys [function]}]
  [(:name function) (:arguments function)])

(defn record-of
  "The vitals record of one turn: `response` (an assistant message, with
   :tool_calls) and `results` (its {:role \"tool\"} result messages). Pure."
  [response results]
  (let [tcs    (:tool_calls response)
        by-id  (into {} (map (juxt :tool_call_id identity)) results)
        failed (count (filter (fn [c] (some-> (get by-id (:id c)) rb/failed-result?)) tcs))
        calls  (mapv call-of tcs)]
    {:calls  calls
     :failed failed
     :writes (count (filter (comp write-tool? first) calls))
     :text?  (not (str/blank? (str (:content response))))}))

(defn from-response
  "The record of `response`, reading its tool results off the metadata the
   llm-fn attached (repeat-break/with-tool-results). Pure."
  [response]
  (record-of response (rb/tool-results response)))

(defn- bound [v]
  (if (> (count v) max-log) (subvec v (- (count v) max-log)) v))

(defn step
  "`log` with the record of `response` appended, bounded to `max-log`. Pure."
  [log response]
  (bound (conj (vec log) (from-response response))))

(defn from-messages
  "Records rebuilt from an OpenAI-shaped message history: each assistant
   message paired with the tool messages that answer its calls. Pure."
  [messages]
  (let [by-id (group-by :tool_call_id (filter #(= "tool" (:role %)) messages))]
    (bound
     (->> messages
          (filter #(= "assistant" (:role %)))
          (mapv (fn [m] (record-of m (mapcat #(get by-id (:id %)) (:tool_calls m)))))))))

(defn window
  "The last `n` records of `log`. Pure."
  [log n]
  (let [v (vec log) c (count v) n (max 0 (long n))]
    (if (> c n) (subvec v (- c n)) v)))

;; =============================================================================
;; L1: measure + diagnose
;; =============================================================================

(defn- ratio [a b] (if (pos? b) (double (/ a b)) 0.0))

(defn- pct [x] (long (Math/round (* 100.0 (double x)))))

(defn measure
  "Numbers over `records`. Pure.

     :turns :calls :distinct :failed :writes :text-turns
     :novelty       distinct / calls
     :failure-rate  failed / calls
     :top-call      the most repeated [name arguments], :top-count its count
     :repeat-share  top-count / calls"
  [records]
  (let [calls    (mapcat :calls records)
        n        (count calls)
        freqs    (frequencies calls)
        [top tc] (when (seq freqs) (apply max-key val freqs))
        failed   (reduce + 0 (map :failed records))]
    {:turns        (count records)
     :calls        n
     :distinct     (count freqs)
     :failed       failed
     :writes       (reduce + 0 (map :writes records))
     :text-turns   (count (filter :text? records))
     :novelty      (ratio (count freqs) n)
     :failure-rate (ratio failed n)
     :top-call     top
     :top-count    (or tc 0)
     :repeat-share (ratio (or tc 0) n)}))

(defn- stuck-reasons [m t]
  (cond-> []
    (and (>= (:top-count m) (:stuck-repeat-min t))
         (>= (:repeat-share m) (:stuck-repeat t)))
    (conj (str "one call is " (pct (:repeat-share m)) "% of all calls ("
               (first (:top-call m)) " x" (:top-count m) ")"))

    (and (pos? (:calls m)) (>= (:failure-rate m) (:stuck-failure t)))
    (conj (str (pct (:failure-rate m)) "% of calls failed"))

    (and (>= (:calls m) (:min-turns t)) (< (:novelty m) (:stuck-novelty t)))
    (conj (str "only " (:distinct m) " distinct calls of " (:calls m)))

    (zero? (:calls m))
    (conj "no tool calls in the window")))

(defn diagnose
  "Read `m` (a `measure` result) as {:state :vitals/live|stuck|unclear
   :reasons [str]} under `thresholds` (merged over the defaults). Pure."
  ([m] (diagnose m nil))
  ([m thresholds]
   (let [t       (merge default-thresholds thresholds)
         stuck   (stuck-reasons m t)
         novelty (if (pos? (:writes m)) (:live-novelty-w t) (:live-novelty t))]
     (cond
       (< (:turns m) (:min-turns t))
       {:state :vitals/unclear :too-few? true
        :reasons [(str "only " (:turns m) " turns to read")]}

       (seq stuck)
       {:state :vitals/stuck :reasons stuck}

       (and (>= (:novelty m) novelty) (< (:failure-rate m) (:live-failure t)))
       {:state   :vitals/live
        :reasons [(str (:distinct m) " distinct calls of " (:calls m) ", "
                       (pct (:failure-rate m)) "% failed"
                       (when (pos? (:writes m)) (str ", " (:writes m) " writes")))]}

       :else
       {:state   :vitals/unclear
        :reasons [(str "novelty " (pct (:novelty m)) "%, "
                       (pct (:failure-rate m)) "% failed")]}))))

(defn read-vitals
  "Measure + diagnose the last `n` records of `log` in one value, what a
   kernel hands a judge as the request's :vitals. Pure."
  ([log n] (read-vitals log n nil))
  ([log n thresholds]
   (let [m (measure (window log n))]
     (assoc m :diagnosis (diagnose m thresholds)))))

(defn summarize
  "One line a judge's rationale or a hivemind question can carry. Pure."
  [{:keys [turns diagnosis]}]
  (str (name (:state diagnosis)) " over " turns " turns: "
       (str/join "; " (:reasons diagnosis))))
