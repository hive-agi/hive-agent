(ns hive-agent.llm.concurrency-gate-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.concurrency-gate :as gate]))

(deftest parse-cap-accepts-only-positive-integers
  (is (= 4 (gate/parse-cap 4)))
  (is (= 6 (gate/parse-cap " 6 ")))
  (doseq [v [nil 0 -1 "" "x" "2.5" 2.5 :k]]
    (is (nil? (gate/parse-cap v)) (pr-str v))))

(deftest no-cap-means-no-gate
  (is (nil? (gate/gate ::off nil)))
  (let [release (gate/acquire! nil nil "X" (fn [_] (throw (ex-info "never" {}))))]
    (is (fn? release))
    (release)))

(deftest a-full-gate-announces-the-wait-then-admits-on-release
  (let [sem     (gate/gate ::full 1)
        noticed (promise)
        first-r (gate/acquire! sem 1 "ChatGPT" #(deliver noticed %))
        second  (future (gate/acquire! sem 1 "ChatGPT" #(deliver noticed %)))
        note    (deref noticed 2000 ::timeout)]
    (is (= :llm/queued (:reason note)) "the waiting call says why before it blocks")
    (is (= 1 (:cap note)))
    (is (not (realized? second)) "the second call waits for a slot")
    (first-r)
    (first-r)
    (let [second-r (deref second 2000 ::timeout)]
      (is (fn? second-r) "admitted once the first slot is released")
      (second-r))
    (testing "a release is idempotent: the gate never grows past its cap"
      (is (= 1 (.availablePermits ^java.util.concurrent.Semaphore sem))))))

(deftest a-changed-cap-replaces-the-gate
  (let [a (gate/gate ::resize 2)]
    (is (identical? a (gate/gate ::resize 2)))
    (is (not (identical? a (gate/gate ::resize 3))))))
