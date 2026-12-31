;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.repeat-break-trifecta-test
  "Trifecta (golden + property + mutation) for the repeat-break fold
   `repeat-break/streak`, the pure detection behind the bb loop's guard.

   The contract pinned here: the streak counts the TRAILING run of
   responses whose tool calls all failed with the very same calls (tool,
   arguments) and the very same error. A response with no call, a call that
   worked, a fixed argument or a different error starts over. The kernel
   carries the same fold incrementally (`repeat-break/step`), so the guard
   trips at the same turn the fold names, and the threshold gate
   (`tripped?`) is armed only by a positive number."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.loop.repeat-break :as rb]))

;; =============================================================================
;; Response builders
;; =============================================================================

(defn- response
  "A text-less response making `calls` ([[tool args result-content] ...]),
   each call's result riding as metadata the way provider->llm-fn attaches
   it."
  [calls]
  (let [ids (map #(str "c" %) (range))]
    (rb/with-tool-results
     {:tool_calls (mapv (fn [id [tool args _]]
                          {:id id :function {:name tool :arguments args}})
                        ids calls)}
     (mapv (fn [id [_ _ content]] {:role "tool" :tool_call_id id :content content})
           ids calls))))

(def ^:private text-reply {:content "thinking out loud"})

(defn- fail [tool args err] (response [[tool args (str "Error: " err)]]))
(defn- ok   [tool args]     (response [[tool args "fine"]]))

(def ^:private bash-ls-timeout (fail "bash" "{\"command\":\"ls\"}" "Timed out"))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-call
  "One tool call from a small alphabet, so repeats are common."
  (gen/tuple (gen/elements ["bash" "read_file"])
             (gen/elements ["{}" "{\"path\":\"a\"}"])
             (gen/elements ["Error: Timed out" "Error: not found" "ok"])))

(def gen-response
  (gen/frequency [[1 (gen/return text-reply)]
                  [6 (gen/fmap response (gen/vector gen-call 1 2))]]))

(def gen-history
  "A turn history, oldest first, biased to end on a run of one failure."
  (gen/let [prefix (gen/vector gen-response 0 6)
            tail   (gen/vector gen-call 1 1)
            n      (gen/choose 0 5)]
    (into prefix (repeat n (response tail)))))

;; =============================================================================
;; Reference model and mutants
;; =============================================================================

(defn- trailing-run
  "Reference model: the length of the trailing run of equal, non-nil
   failure signatures in `history`."
  [history]
  (let [sigs (reverse (map rb/failure-signature history))
        s    (first sigs)]
    (if (nil? s) 0 (count (take-while #(= s %) sigs)))))

(defn- fold-with
  "A streak fold over a mutated step `f`."
  [f]
  (fn [history] (reduce f rb/empty-streak history)))

(defn- calls-of
  [r]
  (mapv (fn [{:keys [function]}] [(:name function) (:arguments function)]) (:tool_calls r)))

(def ^:private any-failure-counts
  "Mutant: every failing response extends the streak, identical or not."
  (fold-with (fn [s r]
               (if-let [sig (rb/failure-signature r)]
                 {:signature sig :count (inc (:count s))}
                 rb/empty-streak))))

(def ^:private never-resets
  "Mutant: a working call or a text reply does not end the streak."
  (fold-with (fn [s r]
               (let [sig (rb/failure-signature r)]
                 (cond (nil? sig)             s
                       (= sig (:signature s)) (update s :count inc)
                       :else                  {:signature sig :count 1})))))

(def ^:private error-blind
  "Mutant: the signature ignores the error text, so a call that now fails
   differently still counts as a repeat."
  (fold-with (fn [s r]
               (if (rb/failure-signature r)
                 (let [sig (calls-of r)]
                   (if (= sig (:signature s))
                     (update s :count inc)
                     {:signature sig :count 1}))
                 rb/empty-streak))))

(def ^:private args-blind
  "Mutant: the signature ignores arguments, so a retry with a fix counts."
  (fold-with (fn [s r]
               (if-let [sig (rb/failure-signature r)]
                 (let [sig' (mapv (fn [[t _ e]] [t e]) sig)]
                   (if (= sig' (:signature s))
                     (update s :count inc)
                     {:signature sig' :count 1}))
                 rb/empty-streak))))

(def ^:private partial-failure-counts
  "Mutant: a response counts when ANY of its calls failed."
  (fold-with (fn [s r]
               (let [res   (into {} (map (juxt :tool_call_id :content)) (rb/tool-results r))
                     sig   (vec (for [{:keys [id function]} (:tool_calls r)
                                      :let [c (get res id)]
                                      :when (str/starts-with? (str c) rb/failure-prefix)]
                                  [(:name function) (:arguments function) c]))]
                 (cond (empty? sig)           rb/empty-streak
                       (= sig (:signature s)) (update s :count inc)
                       :else                  {:signature sig :count 1})))))

;; =============================================================================
;; Trifecta: repeat-break/streak
;; =============================================================================

(defn- streak-sound?
  "Invariants of any streak: a count, no signature exactly when the count is
   zero, and a signature made only of failures."
  [{:keys [signature count]}]
  (and (nat-int? count)
       (= (zero? count) (nil? signature))
       (every? (fn [[_ _ err]] (str/starts-with? (str err) rb/failure-prefix)) signature)))

(deftrifecta repeat-break-streak
  hive-agent.loop.repeat-break/streak
  {:golden-path "test/golden/loop/repeat-break-streak.edn"
   :cases       {:empty-history       []
                 :one-failure         [bash-ls-timeout]
                 :three-identical     [bash-ls-timeout bash-ls-timeout bash-ls-timeout]
                 :text-ends-streak    [bash-ls-timeout bash-ls-timeout text-reply]
                 :success-ends-streak [bash-ls-timeout bash-ls-timeout (ok "bash" "{\"command\":\"ls\"}")]
                 :fixed-args-restart  [bash-ls-timeout bash-ls-timeout
                                       (fail "bash" "{\"command\":\"ls -a\"}" "Timed out")]
                 :new-error-restart   [bash-ls-timeout bash-ls-timeout
                                       (fail "bash" "{\"command\":\"ls\"}" "Permission denied")]
                 :partial-failure     [(response [["bash" "{}" "Error: boom"] ["read_file" "{}" "fine"]])
                                       (response [["bash" "{}" "Error: boom"] ["read_file" "{}" "fine"]])]
                 :two-calls-all-fail  [(response [["bash" "{}" "Error: boom"] ["read_file" "{}" "Error: gone"]])
                                       (response [["bash" "{}" "Error: boom"] ["read_file" "{}" "Error: gone"]])]
                 :rebuilds-after-gap  [bash-ls-timeout text-reply bash-ls-timeout bash-ls-timeout]}
   :xf          (fn [s] {:count (:count s) :tool (rb/tool s) :signature (:signature s)})
   :gen         gen-history
   :pred        streak-sound?
   :num-tests   300
   :mutations   [["any failure counts"         any-failure-counts]
                 ["never resets on success"    never-resets]
                 ["ignores the error text"     error-blind]
                 ["ignores the arguments"      args-blind]
                 ["partial failure counts"     partial-failure-counts]]})

;; =============================================================================
;; Properties beyond the trifecta
;; =============================================================================

(defspec streak-is-the-trailing-identical-failure-run 300
  (prop/for-all [h gen-history]
    (= (trailing-run h) (:count (rb/streak h)))))

(defspec incremental-step-reaches-the-fold 300
  (prop/for-all [h gen-history]
    (let [prefixes (map #(subvec h 0 %) (range (inc (count h))))]
      (= (map rb/streak prefixes)
         (reductions rb/step rb/empty-streak h)))))

(defspec tripped-only-when-armed-and-reached 300
  (prop/for-all [h gen-history
                 threshold (gen/one-of [(gen/return nil) (gen/choose -1 6)])]
    (let [s (rb/streak h)]
      (= (rb/tripped? threshold s)
         (boolean (and threshold (pos? threshold) (>= (:count s) threshold)))))))

(deftest blocked-data-names-the-tool-and-count
  (testing "the one :blocked shout's data, read off the fold"
    (is (= {:reason :repeat-break :tool "bash" :count 3}
           (rb/blocked-data (rb/streak [bash-ls-timeout bash-ls-timeout bash-ls-timeout])))))
  (testing "0 disables the guard, whatever the streak"
    (is (false? (rb/tripped? 0 (rb/streak (repeat 10 bash-ls-timeout))))))
  (testing "the default threshold is 3"
    (is (= 3 rb/default-threshold))
    (is (rb/tripped? rb/default-threshold (rb/streak (repeat 3 bash-ls-timeout))))
    (is (not (rb/tripped? rb/default-threshold (rb/streak (repeat 2 bash-ls-timeout)))))))
