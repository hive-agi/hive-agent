;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.budget.hivemind-judge-test
  "The :hivemind judge reads a free-text `ss reply` by its leading verb."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.hivemind-judge :as judge]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.swarm.hivemind.conversation :as conv]))

(def ^:private ask {:source :agent :turns 40 :reason "survey done" :progress "3 of 5 steps"})

(defn- answering [ans]
  (fn [env] (conv/deliver-response! (:ask-id env) ans)))

(defn- verdict [b ans]
  (budget/safe-adjudicate (assoc b :ask-fn (answering ans)) ask))

(def ^:private roomy (budget/initial {:max-turns 20 :judge :hivemind}))

(def ^:private full (assoc roomy :granted (:hard-cap roomy)))

(def ^:private spent (assoc roomy :granted (:ceiling roomy) :hard-cap (:ceiling roomy)))

(def ^:private timed (assoc roomy :time (tb/lease 1000 600000) :clock-fn (constantly 1000)))

(def ^:private cases
  [["bare grant" roomy "grant 30" :verdict/granted 30]
   ["bare grant, capitalised with a stop" roomy "Grant 10." :verdict/granted 10]
   ["reason full of negation words" roomy
    "grant 25 -- skip step 4, no more surveys, stop and commit NOW; do not escalate"
    :verdict/granted 25]
   ["partial grant below the ask" roomy "grant 20 -- less than asked, skip step 4"
    :verdict/granted 20]
   ["a supervisor's grant grows the hard cap" roomy
    "grant 150 -- solid survey, but 40 turns with nothing committed, stop surveying NOW"
    :verdict/granted 150]
   ["also when the cap is spent" full "grant 5" :verdict/granted 5]
   ["the ceiling clamps it" roomy "grant 900" :verdict/granted 380]
   ["no room left under the ceiling" spent "grant 5" :verdict/denied nil]
   ["a bare yes gives what was asked" roomy "yes" :verdict/granted 40]
   ["no" roomy "no" :verdict/denied nil]
   ["minutes without a clock give what was asked" roomy "grant 30m" :verdict/granted 40]
   ["turns named after filler" roomy "grant 12 more" :verdict/granted 12]
   ["split without a number" roomy "split -- three modules, three helpers" :verdict/granted 25]
   ["split with a number" roomy "split 8" :verdict/granted 8]
   ["explicit deny with a reason naming a grant" roomy
    "deny -- looping; grant nothing more" :verdict/denied nil]])

(deftest the-leading-verb-decides-and-the-reason-is-free
  (conv/clear-pending!)
  (doseq [[label b answer variant turns] cases]
    (testing label
      (let [v (verdict b answer)]
        (is (= variant (:adt/variant v)))
        (is (= :hivemind (:judge v)) "answered by the swarm, not by the policy fallback")
        (when turns (is (= turns (:turns v)))))))
  (is (zero? (conv/pending-count))))

(deftest a-grant-of-minutes-extends-the-clock-and-not-the-turns
  (doseq [[answer turns minutes] [["grant 30m" 0 30]
                                  ["grant 30 min" 0 30]
                                  ["grant 1.5h -- long build" 0 90]
                                  ["grant 20 45m" 20 45]
                                  ["grant 20 turns and 45 minutes" 20 45]
                                  ["grant 20" 20 nil]]]
    (testing answer
      (let [v (verdict timed answer)]
        (is (= :verdict/granted (:adt/variant v)))
        (is (= turns (:turns v)))
        (is (= minutes (:minutes v))))))
  (testing "a bare yes gives the minutes that were asked"
    (let [v (judge/answer->verdict timed {:turns 0 :minutes 15} (judge/parse-answer "yes"))]
      (is (= [0 15] [(:turns v) (:minutes v)])))))

(deftest a-headline-is-the-ask-in-one-line
  (is (= "40 more turns: survey done" (judge/headline ask)))
  (is (= "4 more minutes: a slow build" (judge/headline {:turns 0 :minutes 4 :reason " a slow build\n"})))
  (is (= "5 more turns and 4 more minutes" (judge/headline {:turns 5 :minutes 4})))
  (testing "a long reason is cut and its lines are joined"
    (let [h (judge/headline {:turns 5 :reason (apply str (repeat 100 "one\n  two "))})]
      (is (str/starts-with? h "5 more turns: one two one two"))
      (is (= (+ judge/max-headline-reason (count "5 more turns: ")) (count h))))))

(deftest a-kill-is-a-denial-that-ends-the-run-now
  (is (true? (:verdict/kill? (verdict roomy "kill -- wrong branch"))))
  (is (nil? (:verdict/kill? (verdict roomy "no -- enough")))))

(deftest a-split-says-so
  (is (true? (:verdict/split? (verdict roomy "split 10")))))

(deftest a-spent-ceiling-names-the-moves-left
  (is (re-find #"smaller cards or a fresh run" (:rationale (verdict spent "grant 5")))))
