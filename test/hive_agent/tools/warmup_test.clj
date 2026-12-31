(ns hive-agent.tools.warmup-test
  "The typed `warming-up` answer a delegated hive-mcp call gives during a
   restart is RETRIED, not handed to the ling as an error.

   Stubs only: the delegate is a fn, the sleep is recorded, nothing sleeps."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [hive-agent.tools.warmup :as warmup]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private delegation-warming
  "The delegation answer hive-mcp's executor gives during warm-up."
  {:success    false
   :error      "hive-mcp is warming up (3 s elapsed); retry in 5 s"
   :warming-up {:error      "warming-up"
                :retry-in-s 5
                :elapsed-ms 3000
                :message    "hive-mcp is warming up (3 s elapsed); retry in 5 s"}})

(def ^:private mcp-content-warming
  [{:type    "text"
    :isError true
    :text    (json/write-str {:error "warming-up" :retry-in-s 2})}])

(deftest the-payload-is-recognised-by-shape-not-prose
  (is (= "warming-up" (:error (warmup/payload delegation-warming))))
  (is (true? (warmup/warming-up? delegation-warming)))
  (testing "the MCP text content a wire client sees is the same answer"
    (is (= 2 (:retry-in-s (warmup/payload {:content mcp-content-warming})))))
  (testing "anything else is not a warming-up answer"
    (is (nil? (warmup/payload {:success true :result "ok"})))
    (is (nil? (warmup/payload {:success false :error "Unknown tool: x"})))
    (is (nil? (warmup/payload "a string")))
    (is (nil? (warmup/payload {:text "{\"error\":\"refused\"}"})))))

(deftest the-retry-delay-comes-from-the-payload-and-is-clamped
  (is (= 5 (warmup/retry-in-s delegation-warming)))
  (is (= 5000 (warmup/retry-delay-ms delegation-warming)))
  (is (= 1 (warmup/retry-in-s {:warming-up {:error "warming-up" :retry-in-s 0}}))
      "never below one second")
  (is (= 30 (warmup/retry-in-s {:warming-up {:error "warming-up" :retry-in-s 9999}}))
      "never above the single-delay cap")
  (is (= 5 (warmup/retry-in-s {:warming-up {:error "warming-up"}}))
      "a payload with no retry-in-s gets the default"))

(deftest a-warming-answer-is-retried-until-the-server-serves
  (let [attempts (atom 0)
        slept    (atom [])
        r (warmup/call-with-warmup-retry
           {:sleep-fn #(swap! slept conj %)
            :now-fn (let [t (atom 0)] #(swap! t + 1000))}
           (fn []
             (if (< (swap! attempts inc) 3)
               delegation-warming
               {:success true :result "served"})))]
    (is (= {:success true :result "served"} r))
    (is (= 3 @attempts))
    (is (= [5000 5000] @slept) "each retry waited what the payload asked for")))

(deftest a-real-answer-costs-one-attempt-and-no-sleep
  (doseq [answer [{:success true :result "ok"}
                  {:success false :error "Unknown tool: x"}
                  {:success false :error "REFUSED by the hive guard"}
                  nil]]
    (let [attempts (atom 0)
          slept    (atom [])]
      (is (= answer
             (warmup/call-with-warmup-retry
              {:sleep-fn #(swap! slept conj %)}
              (fn [] (swap! attempts inc) answer))))
      (is (= 1 @attempts))
      (is (empty? @slept)))))

(deftest the-retry-stops-at-max-attempts-and-returns-the-typed-answer
  (let [attempts (atom 0)
        slept    (atom [])
        r (warmup/call-with-warmup-retry
           {:max-attempts 3 :sleep-fn #(swap! slept conj %)}
           (fn [] (swap! attempts inc) delegation-warming))]
    (is (= 3 @attempts))
    (is (= 2 (count @slept)))
    (is (= delegation-warming r) "the caller still sees the retry guidance")))

(deftest the-retry-never-sleeps-past-its-budget
  (let [attempts (atom 0)
        slept    (atom [])
        ;; each clock read advances 3 s, so the FIRST payload's 5 s delay would
        ;; already carry 3 s + 5 s past the 4 s budget
        now      (let [t (atom 0)] #(swap! t + 3000))
        r (warmup/call-with-warmup-retry
           {:budget-ms 4000 :max-attempts 10
            :sleep-fn #(swap! slept conj %) :now-fn now}
           (fn [] (swap! attempts inc) delegation-warming))]
    (is (empty? @slept) "a 5 s sleep would pass the 4 s budget: not taken")
    (is (= 1 @attempts) "no retry was started, so no attempt was spent on it")
    (is (= delegation-warming r) "the caller still sees the retry guidance")))

(deftest the-contracts-generate
  (is (m/validate warmup/RetryOpts {:max-attempts 3 :budget-ms 1000}))
  (is (m/validate [:map [:error [:= "warming-up"]] [:retry-in-s :int]]
                  (warmup/payload delegation-warming))))
