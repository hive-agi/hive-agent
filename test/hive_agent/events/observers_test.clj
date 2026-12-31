(ns hive-agent.events.observers-test
  "Tests for hive-agent.events.observers — opt-in ring buffer recorder."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive.events :as ev]
            [hive-agent.events.core :as events]
            [hive-agent.events.observers   :as obs]
            [hive-agent.events.ring-buffer :as rb]
            [hive-agent.loop.transcript.handlers :as th]
            [hive-agent.test-support :as support]
            [hive.events.router :as router]))

(use-fixtures :each
  (fn [t]
    (rb/clear-all!)
    (when (obs/enabled?) (obs/disable! :all))
    (try
      (t)
      (finally
        (rb/clear-all!)
        (when (obs/enabled?) (obs/disable! :all))))))

;; =============================================================================
;; Enable/disable lifecycle
;; =============================================================================

(deftest enable-then-emit-then-tail
  (testing "enable! :all + emit collects events to the ring buffer"
    (obs/enable! :all)
    (events/emit! (events/turn-started {:agent-id "agent-x"
                                        :turn 1
                                        :strategy :default}))
    (events/emit! (events/turn-started {:agent-id "agent-x"
                                        :turn 2
                                        :strategy :default}))
    (let [t (rb/tail "agent-x" 10)]
      (is (= 2 (count t)))
      (is (= [1 2] (mapv #(get-in % [1 :turn]) t))))))

(deftest disable-removes-appendings
  (testing "disable! :all stops further appends"
    (obs/enable! :all)
    (events/emit! (events/turn-started {:agent-id "a" :turn 1 :strategy :default}))
    (obs/disable! :all)
    (events/emit! (events/turn-started {:agent-id "a" :turn 2 :strategy :default}))
    (is (= 1 (count (rb/dump "a"))))
    (is (false? (obs/enabled?)))))

(deftest enabled?-flag-reflects-state
  (is (false? (obs/enabled?)))
  (obs/enable! :all)
  (is (true? (obs/enabled?)))
  (obs/disable! :all)
  (is (false? (obs/enabled?))))

;; =============================================================================
;; Multi-agent isolation
;; =============================================================================

(deftest multi-agent-isolation-with-set-filter
  (testing "filter set restricts observer to listed agent-ids"
    (obs/enable! #{"agent-x"})
    (events/emit! (events/turn-started {:agent-id "agent-x" :turn 1 :strategy :default}))
    (events/emit! (events/turn-started {:agent-id "agent-y" :turn 1 :strategy :default}))
    (events/emit! (events/turn-started {:agent-id "agent-x" :turn 2 :strategy :default}))
    (is (= 2 (count (rb/dump "agent-x"))))
    (is (= 0 (count (rb/dump "agent-y"))))))

(deftest all-filter-records-every-agent
  (obs/enable! :all)
  (events/emit! (events/turn-started {:agent-id "agent-x" :turn 1 :strategy :default}))
  (events/emit! (events/turn-started {:agent-id "agent-y" :turn 1 :strategy :default}))
  (is (= 1 (count (rb/dump "agent-x"))))
  (is (= 1 (count (rb/dump "agent-y")))))

;; =============================================================================
;; Composition with default handlers
;; =============================================================================

(deftest composes-with-default-transcript-handler
  (testing "observer preserves default :transcript/entry-recorded handler"
    (obs/enable! :all)
    (let [agent-id (str "txn-a-" (System/nanoTime))]
      (try
        ;; Sync legacy dispatch: the store side-effects land on this thread,
        ;; before the finally reap.
        (with-redefs [ev/dispatch     ev/dispatch-sync
                      router/dispatch router/dispatch-sync]
          ;; The default transcript handler returns {:legacy-dispatch [...]}.
          ;; Confirm the observer recorded the event AND the prior handler's
          ;; effect map is preserved by composition.
          (events/emit! (events/transcript-entry-recorded
                         {:agent-id agent-id
                          :role :user
                          :turn 0
                          :content "hi"}))
          (is (= 1 (count (rb/dump agent-id))))
          ;; Force a sync multi dispatch so we can inspect the effect map.
          (let [ctx (ev/dispatch-multi (events/transcript-entry-recorded
                                        {:agent-id agent-id
                                         :role :user
                                         :turn 1
                                         :content "next"}))]
            (is (contains? (:effects ctx) :legacy-dispatch))
            (is (= 2 (count (rb/dump agent-id))))))
        (finally
          (th/handle-transcript-close! {:agent-id agent-id})
          (support/cleanup-store! agent-id))))))

(deftest composes-with-default-llm-fallback-handler
  (testing "observer preserves :llm/model-fallback handler effects"
    (obs/enable! :all)
    (let [ctx (ev/dispatch-multi (events/llm-model-fallback
                                  {:agent-id "fallback-a"
                                   :turn 0
                                   :from "model-a"
                                   :to "model-b"
                                   :reason :transient-exhausted}))]
      (is (contains? (:effects ctx) :hivemind/shout))
      (is (= 1 (count (rb/dump "fallback-a")))))))

;; =============================================================================
;; Capacity bound end-to-end
;; =============================================================================

(deftest capacity-bound-respected-via-observer
  (testing "observer respects ring buffer capacity"
    (obs/enable! :all)
    (let [cap (rb/capacity)
          n   (+ cap 5)]
      (dotimes [i n]
        (events/emit! (events/turn-started {:agent-id "cap-a"
                                            :turn i
                                            :strategy :default})))
      (let [s (rb/stats "cap-a")]
        (is (= cap (:size s)))
        (is (= 5 (:dropped s)))
        (is (= n (+ (:size s) (:dropped s))))))))

;; =============================================================================
;; Re-enable changes filter
;; =============================================================================

(deftest re-enable-changes-filter
  (obs/enable! #{"a"})
  (events/emit! (events/turn-started {:agent-id "a" :turn 1 :strategy :default}))
  (events/emit! (events/turn-started {:agent-id "b" :turn 1 :strategy :default}))
  (is (= 1 (count (rb/dump "a"))))
  (is (= 0 (count (rb/dump "b"))))
  (obs/enable! :all)
  (events/emit! (events/turn-started {:agent-id "b" :turn 2 :strategy :default}))
  (is (= 1 (count (rb/dump "b")))))
