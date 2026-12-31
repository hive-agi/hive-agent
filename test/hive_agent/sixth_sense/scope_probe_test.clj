(ns hive-agent.sixth-sense.scope-probe-test
  "The two systemd answers kept apart: the bus-liveness probe (TTL-cached)
   and whether systemd-run knows --expand-environment=no (a version read,
   cached for the process). Counting fake readers and probes; no
   with-redefs, no subprocess."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.scope-probe :as probe]))

(deftest the-version-is-read-from-the-first-line
  (is (= 259 (probe/parse-systemd-version "systemd 259 (259.9-0ubuntu0.1)\n+PAM +AUDIT")))
  (is (= 249 (probe/parse-systemd-version "systemd 249 (249.11-0ubuntu3)")))
  (is (nil? (probe/parse-systemd-version "")))
  (is (nil? (probe/parse-systemd-version nil)))
  (is (nil? (probe/parse-systemd-version "bash: systemd-run: command not found"))))

(deftest the-option-exists-since-254
  (is (true? (probe/expand-option-answer 254)))
  (is (true? (probe/expand-option-answer 259)))
  (is (false? (probe/expand-option-answer 253)))
  (is (nil? (probe/expand-option-answer nil))))

(defn- counting-reader [answers]
  (let [reads (atom 0)]
    [reads (fn [] (let [i (dec (swap! reads inc))]
                    (nth answers (min i (dec (count answers))))))]))

(deftest a-known-version-is-read-once-for-the-process
  (let [[reads read] (counting-reader [259])
        h (probe/option-holder read)]
    (dotimes [_ 10] (is (true? (probe/expand-option-known? h))))
    (is (= 1 @reads)))
  (testing "an old systemd-run is a definite no, also read once"
    (let [[reads read] (counting-reader [249])
          h (probe/option-holder read)]
      (dotimes [_ 3] (is (false? (probe/expand-option-known? h))))
      (is (= 1 @reads)))))

(deftest an-unreadable-version-is-no-for-that-call-only
  (let [[reads read] (counting-reader [nil 259])
        h (probe/option-holder read)]
    (is (false? (probe/expand-option-known? h)))
    (is (true? (probe/expand-option-known? h)) "asked again, then cached")
    (is (true? (probe/expand-option-known? h)))
    (is (= 2 @reads)))
  (is (false? (probe/expand-option-known? (probe/option-holder #(throw (ex-info "x" {})))))))

(deftest a-liveness-failure-does-not-change-the-option-answer
  (let [[_ read] (counting-reader [259])
        option   (probe/option-holder read)
        live     (probe/capability-holder (constantly false) (constantly 0))]
    (is (true? (probe/expand-option-known? option)))
    (is (false? (probe/scope-capable? live)) "the bus is down")
    (probe/forget-capability! live)
    (is (false? (probe/scope-capable? live)))
    (is (true? (probe/expand-option-known? option)) "still known: the binary did not change")))

(deftest the-process-holders-are-distinct
  (is (not (identical? (:state probe/default-capability) (:state probe/default-expand-option)))))
