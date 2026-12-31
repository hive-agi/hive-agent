(ns hive-agent.loop.hooks-trifecta-test
  "Trifecta (unit + property + golden) tests for hive-agent.loop.hooks."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.core.async :as async]
            [hive-agent.loop.hooks :as hooks]))

;; =============================================================================
;; aborted?
;; =============================================================================

(deftest aborted-nil-flag-test
  (testing "aborted? returns falsy for nil abort-flag"
    (is (not (hooks/aborted? nil)))))

(deftest aborted-unset-test
  (testing "aborted? returns falsy when flag is set to false"
    (is (not (hooks/aborted? (atom false))))))

(deftest aborted-set-test
  (testing "aborted? returns truthy when flag is set to true"
    (is (hooks/aborted? (atom true)))))

(defspec aborted-totality 100
  (prop/for-all [v gen/boolean]
    (= v (boolean (hooks/aborted? (atom v))))))

;; =============================================================================
;; drain-message-queue
;; =============================================================================

(deftest drain-nil-queue-test
  (testing "drain-message-queue returns [] for nil queue"
    (is (= [] (hooks/drain-message-queue nil)))))

(deftest drain-empty-queue-test
  (testing "drain-message-queue returns [] for empty channel"
    (let [ch (async/chan 10)]
      (is (= [] (hooks/drain-message-queue ch))))))

(deftest drain-reads-all-test
  (testing "drain-message-queue reads all pending messages"
    (let [ch (async/chan 10)]
      (async/>!! ch "a")
      (async/>!! ch "b")
      (async/>!! ch "c")
      (is (= ["a" "b" "c"] (hooks/drain-message-queue ch))))))

(defspec drain-is-vector 50
  (prop/for-all [msgs (gen/vector gen/string-alphanumeric 0 10)]
    (let [ch (async/chan 20)]
      (doseq [m msgs] (async/>!! ch m))
      (let [drained (hooks/drain-message-queue ch)]
        (and (vector? drained)
             (= (count msgs) (count drained))
             (= msgs drained))))))

;; =============================================================================
;; record-transcript!
;; =============================================================================

(deftest record-transcript-nil-log-test
  (testing "record-transcript! no-ops when log is nil"
    (is (nil? (hooks/record-transcript! nil {:role "user" :content "x"})))))

(deftest record-transcript-appends-test
  (testing "record-transcript! appends to atom vec"
    (let [log (atom [])]
      (hooks/record-transcript! log {:role "user" :content "a"})
      (hooks/record-transcript! log {:role "assistant" :content "b"})
      (is (= [{:role "user" :content "a"}
              {:role "assistant" :content "b"}]
             @log)))))

(defspec record-transcript-preserves-count 50
  (prop/for-all [n (gen/choose 0 20)]
    (let [log (atom [])]
      (doseq [i (range n)]
        (hooks/record-transcript! log {:role "user" :content (str i)}))
      (= n (count @log)))))

;; =============================================================================
;; accumulate-cost!
;; =============================================================================

(deftest accumulate-cost-nil-atom-test
  (testing "accumulate-cost! no-ops when cost-atom is nil"
    (is (nil? (hooks/accumulate-cost! nil {:content "x"})))))

(deftest accumulate-cost-invariants-test
  (testing "accumulate-cost! preserves non-negative total-cost-usd invariant"
    (let [cost-atom (atom {:total-cost-usd 0.0 :prompt-tokens 0 :completion-tokens 0
                          :cache-creation-tokens 0 :cache-read-tokens 0})
          response {:usage {:prompt_tokens 10 :completion_tokens 5
                            :total_cost_usd 0.001}}]
      (hooks/accumulate-cost! cost-atom response)
      (is (>= (:total-cost-usd @cost-atom) 0.0))
      (is (>= (:prompt-tokens @cost-atom) 0)))))

;; =============================================================================
;; Golden: aborted? table + drain shape
;; =============================================================================

(deftest aborted-golden-test
  (testing "aborted? truth table — uses `and` → falsy is nil/false"
    (is (not (hooks/aborted? nil)))
    (is (not (hooks/aborted? (atom false))))
    (is (not (hooks/aborted? (atom nil))))
    (is (hooks/aborted? (atom true)))))
