(ns hive-agent.router.health-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.router.health :as sut]))

(def config
  {:window-ms  60000
   :thresholds {:rate-limited 2 :error 3 :never-started 1}})

(def now 100000)

(deftest below-threshold-is-healthy
  (let [events [{:provider "p1" :model "m1" :class :rate-limited :at 90000}]]
    (is (= #{} (sut/unhealthy config now events))
        "a single rate-limited with threshold 2 is healthy")))

(deftest at-threshold-is-unhealthy
  (let [events [{:provider "p1" :model "m1" :class :rate-limited :at 90000}
                {:provider "p1" :model "m1" :class :rate-limited :at 95000}]]
    (is (= #{["p1" "m1"]} (sut/unhealthy config now events))
        "two rate-limited events at threshold 2 are unhealthy")))

(deftest event-older-than-window-does-not-count
  (let [old-now      100000
        events       [{:provider "p1" :model "m1" :class :rate-limited :at 30000}
                      {:provider "p1" :model "m1" :class :rate-limited :at 95000}]]
    (is (= #{} (sut/unhealthy config old-now events))
        "at=30000 is before cutoff=40000, so only 1 event counts, below threshold")))

(deftest event-at-window-edge-does-not-count
  (let [events [{:provider "p1" :model "m1" :class :rate-limited :at 40000}
                {:provider "p1" :model "m1" :class :rate-limited :at 40000}
                {:provider "p1" :model "m1" :class :error :at 95000}]]
    (is (= #{} (sut/unhealthy config now events))
        "at=40000 is exactly (= now - window-ms) and does not count; only the error, which needs 3")))

(deftest ok-clears-trouble
  (let [events [{:provider "p1" :model "m1" :class :rate-limited :at 45000}
                {:provider "p1" :model "m1" :class :rate-limited :at 50000}
                {:provider "p1" :model "m1" :class :ok :at 55000}
                {:provider "p1" :model "m1" :class :rate-limited :at 95000}]]
    (is (= #{} (sut/unhealthy config now events))
        "first two rate-limited are cleared by :ok at 55000; only one remains, below threshold 2")))

(deftest trouble-after-ok-counts-again
  (let [events [{:provider "p1" :model "m1" :class :rate-limited :at 45000}
                {:provider "p1" :model "m1" :class :ok :at 50000}
                {:provider "p1" :model "m1" :class :rate-limited :at 90000}
                {:provider "p1" :model "m1" :class :rate-limited :at 95000}]]
    (is (= #{["p1" "m1"]} (sut/unhealthy config now events))
        "two rate-limited after the :ok cross threshold 2")))

(deftest two-pairs-judged-independently
  (let [events [{:provider "p1" :model "m1" :class :rate-limited :at 90000}
                {:provider "p1" :model "m1" :class :rate-limited :at 95000}
                {:provider "p2" :model "m2" :class :rate-limited :at 90000}]]
    (is (= #{["p1" "m1"]} (sut/unhealthy config now events))
        "p1/m1 has 2 rate-limited (unhealthy), p2/m2 has 1 (healthy)")))

(deftest class-not-in-thresholds-never-marks
  (let [events [{:provider "p1" :model "m1" :class :never-started :at 90000}
                {:provider "p1" :model "m1" :class :never-started :at 95000}]
        cfg    {:window-ms 60000 :thresholds {:rate-limited 2}}]
    (is (= #{} (sut/unhealthy cfg now events))
        "never-started has threshold 2 but is absent from cfg thresholds; no marking")))

(deftest prune-drops-old-events-and-keeps-order
  (let [events [{:provider "p1" :model "m1" :class :rate-limited :at 30000}
                {:provider "p1" :model "m1" :class :ok :at 50000}
                {:provider "p1" :model "m1" :class :rate-limited :at 90000}
                {:provider "p2" :model "m2" :class :error :at 96000}]]
    (is (= [{:provider "p1" :model "m1" :class :ok :at 50000}
            {:provider "p1" :model "m1" :class :rate-limited :at 90000}
            {:provider "p2" :model "m2" :class :error :at 96000}]
           (sut/prune config now events))
        "first event (at=30000, before cutoff=40000) dropped; order preserved")))

(deftest empty-events-returns-empty-set
  (is (= #{} (sut/unhealthy config now []))
      "empty events gives #{}"))

(deftest prune-empty-returns-empty-vector
  (is (= [] (sut/prune config now []))
      "prune on empty returns []"))

(deftest never-started-threshold-reached-marks-unhealthy
  (let [cfg    {:window-ms 60000 :thresholds {:never-started 1}}
        events [{:provider "p1" :model "m1" :class :never-started :at 90000}]]
    (is (= #{["p1" "m1"]} (sut/unhealthy cfg now events))
        "never-started with threshold 1 is unhealthy")))
