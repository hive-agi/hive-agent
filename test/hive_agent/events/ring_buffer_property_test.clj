(ns hive-agent.events.ring-buffer-property-test
  "Property + unit tests for hive-agent.events.ring-buffer.

   Covers:
   - capacity bound is monotonic (size never exceeds capacity)
   - dropped count = total appends - size when overflow
   - FIFO eviction (oldest-first when full)
   - agent-id isolation"
  (:require [clojure.test                    :refer [deftest is testing use-fixtures]]
            [clojure.test.check              :as tc]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators   :as gen]
            [clojure.test.check.properties   :as prop]
            [hive-agent.events.ring-buffer   :as rb]))

(use-fixtures :each
  (fn [t]
    (rb/clear-all!)
    (try (t) (finally (rb/clear-all!)))))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-agent-id
  (gen/elements ["agent-a" "agent-b" "agent-c" "agent-d"]))

(def gen-event-id
  (gen/elements [:loop/turn-started
                 :loop/outcome-finalized
                 :llm/request-started
                 :llm/response-received
                 :tools/execution-requested
                 :tools/execution-completed
                 :transcript/entry-recorded
                 :budget/cost-accumulated]))

(def gen-payload
  (gen/hash-map
   :agent-id gen-agent-id
   :turn     gen/nat
   :seq      gen/nat))

(def gen-event
  (gen/fmap (fn [[id p]] [id p]) (gen/tuple gen-event-id gen-payload)))

;; =============================================================================
;; Unit smoke tests (deterministic)
;; =============================================================================

(deftest append-stamps-recorded-at
  (testing "append! injects :event/recorded-at into payload"
    (let [[_id payload] (rb/append! "a1" [:loop/turn-started {:agent-id "a1"
                                                              :turn 1
                                                              :strategy :default}])]
      (is (instance? java.time.Instant (:event/recorded-at payload)))
      (is (= "a1" (:agent-id payload))))))

(deftest tail-default-and-custom
  (testing "tail returns last-n entries"
    (dotimes [i 10]
      (rb/append! "a1" [:loop/turn-started {:turn i}]))
    (let [t5 (rb/tail "a1" 5)
          all (rb/dump "a1")]
      (is (= 5 (count t5)))
      (is (= 10 (count all)))
      (is (= [5 6 7 8 9] (mapv #(get-in % [1 :turn]) t5))))))

(deftest stats-shape
  (testing "stats returns size/capacity/dropped/first-ts/last-ts"
    (rb/append! "a1" [:loop/turn-started {:turn 1}])
    (let [s (rb/stats "a1")]
      (is (= 1 (:size s)))
      (is (= 0 (:dropped s)))
      (is (some? (:capacity s)))
      (is (instance? java.time.Instant (:first-ts s)))
      (is (instance? java.time.Instant (:last-ts s))))))

(deftest stats-nil-for-unknown
  (is (nil? (rb/stats "no-such-agent"))))

(deftest clear-and-clear-all
  (rb/append! "a1" [:loop/turn-started {:turn 1}])
  (rb/append! "a2" [:loop/turn-started {:turn 1}])
  (rb/clear! "a1")
  (is (= [] (rb/dump "a1")))
  (is (= 1 (count (rb/dump "a2"))))
  (rb/clear-all!)
  (is (= [] (rb/dump "a2")))
  (is (= #{} (rb/known-agents))))

;; =============================================================================
;; Property: capacity bound is monotonic
;; =============================================================================

(defspec prop-capacity-bound-monotonic 50
  (prop/for-all [events (gen/vector gen-event 0 200)]
    (rb/clear-all!)
    (doseq [[id p] events]
      (rb/append! (or (:agent-id p) "default") [id p]))
    (let [cap (rb/capacity)]
      (every? (fn [aid]
                (<= (count (rb/dump aid)) cap))
              (rb/known-agents)))))

;; =============================================================================
;; Property: dropped + size = total when overflow
;; =============================================================================

(defspec prop-dropped-plus-size-eq-total 50
  (prop/for-all [events (gen/vector gen-event 0 100)]
    (rb/clear-all!)
    (let [grouped (group-by (fn [[_ p]] (or (:agent-id p) "default")) events)]
      (doseq [[aid evts] grouped, [id p] evts]
        (rb/append! aid [id p]))
      (every? (fn [[aid evts]]
                (let [s (rb/stats aid)]
                  (= (count evts) (+ (:size s) (:dropped s)))))
              grouped))))

;; =============================================================================
;; Property: FIFO eviction (oldest dropped first when full)
;; =============================================================================

(deftest fifo-eviction-respects-capacity-bound
  (testing "when capacity is exceeded, oldest entries are dropped first"
    (let [cap (rb/capacity)
          n   (+ cap 10)]
      (dotimes [i n]
        (rb/append! "fifo" [:loop/turn-started {:seq i}]))
      (let [s   (rb/stats "fifo")
            all (rb/dump "fifo")
            seqs (mapv #(get-in % [1 :seq]) all)]
        (is (= cap (:size s)))
        (is (= 10 (:dropped s)))
        ;; the first remaining entry should be seq=10 (entries 0..9 evicted)
        (is (= 10 (first seqs)))
        (is (= (dec n) (last seqs)))
        ;; Strictly monotonic
        (is (= seqs (sort seqs)))))))

;; =============================================================================
;; Property: agent-id isolation
;; =============================================================================

(defspec prop-agent-id-isolation 30
  (prop/for-all [events (gen/vector gen-event 1 50)]
    (rb/clear-all!)
    (doseq [[id p] events]
      (rb/append! (or (:agent-id p) "default") [id p]))
    (let [agents (rb/known-agents)
          per-agent-counts (into {} (for [a agents] [a (count (rb/dump a))]))
          expected (-> (group-by (fn [[_ p]] (or (:agent-id p) "default")) events)
                       (->> (map (fn [[a evts]] [a (min (rb/capacity) (count evts))]))
                            (into {})))]
      (= per-agent-counts expected))))

(deftest isolation-explicit
  (testing "two agents do not see each other's events"
    (rb/append! "x" [:loop/turn-started {:turn 1}])
    (rb/append! "x" [:loop/turn-started {:turn 2}])
    (rb/append! "y" [:loop/turn-started {:turn 99}])
    (is (= 2 (count (rb/dump "x"))))
    (is (= 1 (count (rb/dump "y"))))
    (is (= [1 2] (mapv #(get-in % [1 :turn]) (rb/dump "x"))))
    (is (= [99] (mapv #(get-in % [1 :turn]) (rb/dump "y"))))))

(deftest invalid-input-is-noop
  (testing "nil agent-id and bad event-v don't throw"
    (is (nil? (rb/append! nil [:loop/turn-started {}])))
    (is (nil? (rb/append! "z" nil)))
    (is (nil? (rb/append! "z" [])))
    (is (= [] (rb/dump "no-buffer-here")))))
