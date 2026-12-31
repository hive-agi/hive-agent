;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.session-registry-live-test
  "an earlier bug report: the session registry's 2 h TTL evicted a
   working lead ling (\"Killed by session-registry\"). A live (non-terminal)
   loop is never evicted: not by age, not by capacity, not on lookup. Only
   terminal loops are reclaimed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.session-registry :as sreg]))

(defn- registry [terminal aborted & {:as opts}]
  (sreg/make-session-registry
   (merge {:terminal?-fn #(contains? @terminal %)
           :abort-fn     #(swap! aborted conj %)
           :release-fn   (fn [_] nil)
           :name         (str "live-test-" (System/nanoTime))}
          opts)))

(deftest a-live-loop-outlives-the-ttl
  (let [terminal (atom #{})
        aborted  (atom [])
        reg      (registry terminal aborted :ttl-ms 1 :grace-ms 1)]
    (sreg/register! reg "lead" ::lead)
    (Thread/sleep 20)
    (testing "a later spawn's register! does not evict or abort it"
      (sreg/register! reg "child" ::child)
      (is (= [] @aborted))
      (is (= ::lead (sreg/find-session reg "lead"))))
    (testing "a lookup past the ttl still finds it"
      (Thread/sleep 20)
      (is (= ::lead (sreg/find-session reg "lead"))))
    (testing "once terminal it is reclaimed"
      (swap! terminal conj ::lead)
      (Thread/sleep 20)
      (sreg/reconcile! reg)
      (is (nil? (sreg/find-session reg "lead")))
      (is (= [] @aborted) "a terminal loop is dropped, never aborted"))))

(deftest capacity-never-evicts-a-live-loop
  (let [terminal (atom #{})
        aborted  (atom [])
        reg      (registry terminal aborted :max-entries 2)]
    (doseq [i (range 4)] (sreg/register! reg (str "l" i) (keyword (str "loop" i))))
    (is (= [] @aborted) "no live loop is aborted to make room")
    (is (= 4 (sreg/session-count reg)))
    (is (every? #(sreg/find-session reg (str "l" %)) (range 4)))
    (testing "a terminal loop is still the one that makes room"
      (swap! terminal conj :loop0)
      (sreg/register! reg "l4" :loop4)
      (is (nil? (sreg/find-session reg "l0")))
      (is (= :loop4 (sreg/find-session reg "l4")))
      (is (= [] @aborted)))))
