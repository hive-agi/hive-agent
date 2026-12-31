;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.pleas-test
  "The :block/pleas emitter: who hears an open plea and when (`audience`), how
   often (`due`), what it reads (`render`), and the emitter over fake ports. No
   host: a plain atom stands in for its ask table."
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [hive-agent.addon]
            [hive-agent.sixth-sense.pleas :as pleas]))

(def t0 1000000)
(def life 900000)

(defn- at
  "The instant `share` (a ratio) of the plea's life has passed."
  [share]
  (long (+ t0 (* life share))))

(def plea
  {:ask-id     "ask-1"
   :kind       :budget/turn-request
   :agent-id   "grandchild"
   :parent-id  "parent"
   :timestamp  t0
   :expires-at (+ t0 life)
   :question   "TURN BUDGET REQUEST from a running agent."
   :request    {:turns 40 :minutes 30 :reason "tests are half green"
                :progress "3 of 5 namespaces done"}})

(def chain
  {"grandchild" "parent"
   "parent"     "lead"
   "lead"       "coordinator:7-hive"})

;; =============================================================================
;; audience
;; =============================================================================

(deftest a-plea-climbs-one-ancestor-per-equal-share-of-its-life
  (are [share ids] (= ids (pleas/audience plea chain (at share)))
    0      #{"parent"}
    33/100 #{"parent"}
    1/3    #{"parent" "lead"}
    66/100 #{"parent" "lead"}
    2/3    #{"parent" "lead" "coordinator:7"}
    99/100 #{"parent" "lead" "coordinator:7"}
    1      #{}
    2      #{}))

(deftest the-entrys-own-parent-is-the-first-ancestor
  (testing "with no registry row at all"
    (is (= #{"parent"} (pleas/audience plea {} (at 99/100))))
    (is (= #{"parent"} (pleas/audience plea nil (at 0)))))
  (testing "the registry answers only when the entry names no parent"
    (is (= #{"parent"} (pleas/audience (dissoc plea :parent-id) chain (at 0)))))
  (testing "nobody is known"
    (is (= #{} (pleas/audience (dissoc plea :parent-id) {} (at 0))))))

(deftest an-addressed-plea-reaches-that-id-at-once
  (is (= #{"parent" "coordinator:9"}
         (pleas/audience (assoc plea :to "coordinator:9") chain (at 0))))
  (is (= #{"coordinator:9"}
         (pleas/audience (-> plea (dissoc :parent-id) (assoc :to "coordinator:9")) {} (at 0)))))

(deftest a-plea-with-no-known-span-stays-with-the-parent
  (is (= #{"parent"} (pleas/audience (dissoc plea :expires-at) chain (at 5))))
  (is (= #{"parent"} (pleas/audience (dissoc plea :timestamp) chain (at 1/2)))))

(deftest a-corrupt-parent-chain-ends-and-never-names-the-asker
  (is (= [["parent"]] (pleas/chain plea {"parent" "grandchild" "grandchild" "parent"})))
  (is (= #{"parent" "lead"}
         (set (flatten (pleas/chain plea {"parent" "lead" "lead" "parent"})))))
  (is (= [] (pleas/chain (assoc plea :parent-id "grandchild") {}))))

(deftest a-parent-that-resumed-under-a-new-name-hears-its-childs-plea
  (let [resumed (assoc chain "parent-wg1" "lead")]
    (is (= #{"parent" "parent-wg1"} (pleas/audience plea resumed (at 0))))
    (is (= #{"parent" "parent-wg1" "lead"} (pleas/audience plea resumed (at 1/3)))
        "the two runs are one step of the climb")
    (is (= #{"parent"} (pleas/audience plea (assoc chain "parent-wg1" "someone-else") (at 0)))
        "a name alone makes no successor")))

;; =============================================================================
;; due
;; =============================================================================

(deftest a-plea-is-shown-once-new-and-once-late
  (let [p        (assoc plea :caller "parent")
        due?     (fn [shown share] (= [p] (pleas/due shown [p] (at share))))
        after    (fn [share] (pleas/mark {} [p] (at share)))]
    (testing "never shown"
      (is (due? {} 0))
      (is (due? {} 9/10)))
    (testing "shown early: silent until a third of its life is left"
      (is (not (due? (after 0) 0)))
      (is (not (due? (after 0) 66/100)))
      (is (due? (after 0) 2/3))
      (is (due? (after 0) 9/10)))
    (testing "shown late: never again"
      (is (not (due? (after 2/3) 67/100)))
      (is (not (due? (after 2/3) 99/100))))
    (testing "another caller's view does not count"
      (is (= 1 (count (pleas/due (after 0) [(assoc p :caller "lead")] (at 0))))))))

(deftest the-shown-table-is-bounded-and-forgets-the-oldest
  (let [rows  (map (fn [i] (assoc plea :caller "parent" :ask-id i))
                   (range (+ 5 pleas/max-shown)))
        shown (reduce (fn [m [i p]] (pleas/mark m [p] (+ t0 i))) {} (map-indexed vector rows))]
    (is (= pleas/max-shown (count shown)))
    (is (not (contains? shown ["parent" 4])))
    (is (contains? shown ["parent" 5]))))

;; =============================================================================
;; render
;; =============================================================================

(deftest a-plea-reads-as-one-line-and-the-reply-command-is-said-once
  (is (= [(str "ask-1 grandchild asks 40 turns + 30 min | motive: tests are half green"
               " | progress: 3 of 5 namespaces done | 900s left")
          pleas/reply-command]
         (str/split-lines (pleas/render [plea] (at 0)))))
  (is (= 3 (count (str/split-lines (pleas/render [plea (assoc plea :ask-id "ask-2")] (at 0))))))
  (is (str/starts-with? pleas/reply-command "reply: swarm ss reply to=<ask-id> message="))
  (is (nil? (pleas/render [] t0))))

(deftest render-asks-for-what-the-request-names
  (are [request text] (str/includes? (pleas/render [(assoc plea :request request)] t0) text)
    {:turns 40}              " asks 40 turns | "
    {:minutes 30}            " asks 30 min | "
    {:turns 0 :minutes 30}   " asks 30 min | "
    {}                       " asks more budget | "))

(deftest render-cuts-long-text-and-keeps-it-on-one-line
  (let [line (first (str/split-lines
                     (pleas/render [(assoc plea :request
                                           {:turns 1
                                            :reason   (str "a\nb " (apply str (repeat 300 "r")))
                                            :progress (apply str (repeat 300 "p"))})]
                                   t0)))]
    (is (str/includes? line "motive: a b rrr"))
    (is (= (- pleas/max-motive-chars 4) (count (re-find #"r{20,}" line))))
    (is (= pleas/max-progress-chars (count (re-find #"p{20,}" line))))))

(deftest render-falls-back-to-the-question-when-the-entry-has-no-request
  (let [line (first (str/split-lines
                     (pleas/render [(-> plea (dissoc :request)
                                        (assoc :question (apply str (repeat 500 "q"))))] t0)))]
    (is (str/starts-with? line "ask-1 grandchild asks more budget | motive: qqq"))
    (is (= pleas/max-motive-chars (count (re-find #"q{20,}" line))))))

;; =============================================================================
;; emit over fake ports
;; =============================================================================

(defn- ports
  "Fake ports over an ask table; `clock` is an atom of ms."
  [asks clock]
  {:asks    (constantly (atom asks))
   :parents (constantly {"child" "parent-ling" "parent-ling" "coordinator:7"})
   :now-ms  #(deref clock)
   :shown   (atom {})})

(def child-plea (assoc (dissoc plea :ask-id) :agent-id "child" :parent-id "parent-ling"))

(deftest parent-ling-then-coordinator-and-never-a-stranger
  (let [clock (atom t0)
        p     (ports {"ask-1" child-plea} clock)
        hear  (fn [id] (pleas/emit p {:tool-name "memory" :cues #{} :caller-id id}))]
    (testing "the parent ling hears it at once, and only once"
      (is (str/starts-with? (hear "parent-ling") "ask-1 child asks 40 turns"))
      (is (nil? (hear "parent-ling"))))
    (testing "the coordinator hears it only after half its life went unanswered"
      (is (nil? (hear "coordinator:7")))
      (reset! clock (at 1/2))
      (is (some? (hear "coordinator:7-hive")))
      (is (nil? (hear "coordinator:7")) "both spellings are one reader"))
    (testing "both are reminded once near the end"
      (reset! clock (at 3/4))
      (is (some? (hear "parent-ling")))
      (is (some? (hear "coordinator:7")))
      (is (nil? (hear "parent-ling")))
      (is (nil? (hear "coordinator:7"))))
    (testing "a stranger, the asker and an unnamed caller never hear it"
      (doseq [id ["coordinator:8" "coordinator" "other-ling" "child" nil ""]]
        (is (nil? (hear id)) (pr-str id))))))

(deftest only-turn-budget-asks-are-pleas
  (is (nil? (pleas/emit (ports {"q" (assoc child-plea :kind :question)
                                "r" (dissoc child-plea :kind)} (atom t0))
                        {:caller-id "parent-ling"}))))

(deftest a-crowded-block-keeps-its-reply-command-and-carries-the-rest-next-time
  (let [n    (+ 2 pleas/max-pleas)
        long-text (apply str (repeat 500 "x"))
        asks (into {} (for [i (range n)]
                        [(str "ask-" i) (-> child-plea
                                            (update :expires-at + i)
                                            (assoc :request {:turns 1 :reason long-text
                                                             :progress long-text}))]))
        p    (ports asks (atom t0))
        hear #(pleas/emit p {:caller-id "parent-ling"})
        a    (hear)
        b    (hear)]
    (is (= (inc pleas/max-pleas) (count (str/split-lines a))))
    (is (str/ends-with? a pleas/reply-command))
    (is (< (count a) 4000) "under the host's per-body cap")
    (is (= 3 (count (str/split-lines b))))
    (is (nil? (hear)))))

(deftest concurrent-responses-of-one-caller-carry-a-plea-once
  (let [p    (ports {"ask-1" child-plea} (atom t0))
        gate (promise)
        runs (mapv (fn [_] (future @gate (pleas/emit p {:caller-id "parent-ling"}))) (range 16))]
    (deliver gate true)
    (is (= 1 (count (keep deref runs))))))

(deftest with-no-open-plea-the-emitter-reads-the-ask-table-once-and-stops
  (let [derefs (atom 0)
        refuse (fn [& _] (throw (ex-info "must not be read" {})))
        table  (reify clojure.lang.IDeref (deref [_] (swap! derefs inc) {}))
        touched (atom [])]
    (is (nil? (pleas/emit {:asks    (constantly table)
                           :parents #(do (swap! touched conj :parents) (refuse))
                           :now-ms  #(do (swap! touched conj :now) (refuse))
                           :shown   nil}
                          {:caller-id "parent-ling"})))
    (is (= 1 @derefs))
    (is (= [] @touched))))

(deftest a-failing-port-costs-only-the-block
  (let [boom (fn [] (throw (ex-info "down" {})))
        p    (ports {"ask-1" child-plea} (atom t0))]
    (is (nil? (pleas/emit (assoc p :asks boom) {:caller-id "parent-ling"})))
    (is (nil? (pleas/emit (assoc p :asks (constantly nil)) {:caller-id "parent-ling"})))
    (is (nil? (pleas/emit (assoc p :parents boom) {:caller-id "parent-ling"})))))

;; =============================================================================
;; addon
;; =============================================================================

(deftest addon-registers-the-pleas-block-with-the-host
  (is (some #(= ['hive-agent.sixth-sense.pleas/pleas-block :block/pleas] %)
            @#'hive-agent.addon/extension-specs))
  (is (= #'pleas/pleas-block
         (:block/pleas (#'hive-agent.addon/resolve-extensions)))))
