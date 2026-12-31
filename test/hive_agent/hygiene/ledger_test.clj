(ns hive-agent.hygiene.ledger-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.hygiene.ledger :as sut]))

(def config
  {:idle-gap-ms 5000
   :wrap-stale-context-tokens 10000
   :wrap-stale-active-ms 30000})

(deftest record-appends-and-creates
  (let [e1     {:session "s1" :kind :memory-write :at 100}
        e2     {:session "s1" :kind :wrap :at 200}
        e3     {:session "s2" :kind :context :at 150}
        ledger (reduce (partial sut/record config) {} [e1 e2 e3])]
    (is (= (count (get ledger "s1")) 2)
        "s1 has 2 events (memory-write then wrap)")
    (is (= (count (get ledger "s2")) 1)
        "s2 has 1 event (context)")
    (is (= (:kind (first (get ledger "s1"))) :memory-write)
        "first s1 event is memory-write")
    (is (= (:kind (second (get ledger "s1"))) :wrap)
        "second s1 event is wrap")
    (is (= (:kind (first (get ledger "s2"))) :context)
        "first s2 event is context")))

(deftest active-ms-idle-gap-excluded
  (let [events [{:session "s" :kind :memory-write :at 0}
                {:session "s" :kind :memory-write :at 3000}
                {:session "s" :kind :kg-edge :at 9000}
                {:session "s" :kind :wrap :at 10000}]]
    (testing "gap of 9000 (> idle-gap-ms 5000) excluded"
      (is (= (sut/active-ms config events) (+ 3000 1000))
          "sum: gap 0-3000=3000 (<=5000), gap 3000-9000=6000 (>5000 excluded), gap 9000-10000=1000 (<=5000) => 4000"))
    (testing "gap exactly equal to idle-gap-ms is included"
      (let [events2 [{:session "s" :kind :memory-write :at 0}
                     {:session "s" :kind :wrap :at 5000}]]
        (is (= (sut/active-ms config events2) 5000)
            "gap of 5000 exactly equals idle-gap-ms and is counted")))
    (testing "single element returns 0"
      (is (= (sut/active-ms config [{:session "s" :kind :wrap :at 100}]) 0)
          "single event -> 0"))
    (testing "empty returns 0"
      (is (= (sut/active-ms config []) 0)
          "empty -> 0"))))

(deftest wrapped-since-compaction-test
  (testing "no compaction => true"
    (is (sut/wrapped-since-compaction? [{:session "s" :kind :wrap :at 100}])
        "no compaction returns true"))
  (testing "wrap between two compactions => true"
    (let [events [{:session "s" :kind :compaction :at 100}
                  {:session "s" :kind :wrap :at 150}
                  {:session "s" :kind :compaction :at 200}]]
      (is (sut/wrapped-since-compaction? events)
          "wrap at 150 is between P=100 and C=200, so true")))
  (testing "no wrap between two compactions => false"
    (let [events [{:session "s" :kind :compaction :at 100}
                  {:session "s" :kind :memory-write :at 150}
                  {:session "s" :kind :compaction :at 200}]]
      (is (not (sut/wrapped-since-compaction? events))
          "no wrap between 100 and 200 => false")))
  (testing "wrap only after the latest compaction => false"
    (let [events [{:session "s" :kind :compaction :at 100}
                  {:session "s" :kind :compaction :at 200}
                  {:session "s" :kind :wrap :at 250}]]
      (is (not (sut/wrapped-since-compaction? events))
          "wrap at 250 is after C=200, not <= C, so false")))
  (testing "single compaction with a wrap before it => true"
    (let [events [{:session "s" :kind :wrap :at 50}
                  {:session "s" :kind :compaction :at 100}]]
      (is (sut/wrapped-since-compaction? events)
          "C=100, P=-inf, wrap at 50 satisfies -inf < 50 <= 100 => true"))))

(deftest wrap-stale-test
  (testing "stale by tokens"
    (let [events [{:session "s" :kind :wrap :at 0}
                  {:session "s" :kind :context :at 100 :tokens 15000}]]
      (is (sut/wrap-stale? config events)
          "15000 tokens >= 10000 wrap-stale-context-tokens => stale")))
  (testing "stale by active-time"
    (let [events (into [{:session "s" :kind :wrap :at 0}]
                       (for [i (range 1 18)]
                         {:session "s" :kind :memory-write :at (* i 2000)}))]
      (is (sut/wrap-stale? config events)
          "16 gaps of 2000ms each = 32000ms active-ms >= 30000 => stale")))
  (testing "not stale right after a wrap (no events after it)"
    (let [events [{:session "s" :kind :wrap :at 100}]]
      (is (not (sut/wrap-stale? config events))
          "only a wrap event, no events after it => false")))
  (testing "empty vector not stale"
    (is (not (sut/wrap-stale? config []))
        "empty vector => false")))

(deftest summary-known-session
  (let [events [{:session "s1" :kind :memory-write :at 100}
                 {:session "s1" :kind :wrap :at 200}
                 {:session "s1" :kind :compaction :at 300}
                 {:session "s1" :kind :memory-write :at 1000}]]
    (is (= (sut/summary config {"s1" events} "s1" 2000)
           {:session "s1"
            :events 4
            :counts {:memory-write 2, :wrap 1, :compaction 1}
            :last-wrap-at 200
            :last-compaction-at 300
            :since-last-wrap-ms 1800
            :active-ms (+ 100 100 700)  ;; 100-200=100, 200-300=100, 300-1000=700 (all <=5000)
            :wrap-stale? false
            :wrapped-since-compaction? true})  ;; wrap at 200 <= the only compaction at 300
        "known session summary matches")))

(deftest summary-unknown-session
  (is (= (sut/summary config {} "unknown" 1000)
         {:session "unknown"
          :events 0
          :counts {}
          :last-wrap-at nil
          :last-compaction-at nil
          :since-last-wrap-ms nil
          :active-ms 0
          :wrap-stale? false
          :wrapped-since-compaction? true})
      "unknown session returns defaults with wrapped-since-compaction? true"))
