(ns hive-agent.loop.strategy-test
  "Unit tests for hive-agent.loop.strategy.

   Coverage:
     - :default response->event: 3 canonical response shapes
       (error, tool-calls, plain text) map to the right Event variants.
     - :default next-turn-event: increments :turn correctly for both
       the unset (:idle/:spawning) and set (:executing) cases.
     - Registry introspection: :default is always present; a custom
       strategy registered via defmethod shows up and does not leak
       into the :default method (OCP: closed to modification)."
  (:require [clojure.test           :refer [deftest testing is use-fixtures]]
            [hive-agent.state       :as s]
            [hive-agent.loop.strategy :as strat]
            [hive-dsl.adt           :as adt]))

;; =============================================================================
;; Fixture — scrub any test-scoped strategy methods between runs
;; =============================================================================

(def ^:private test-keys
  "Strategy keywords registered inside tests; removed in :each teardown."
  (atom #{}))

(defn- clear-test-methods!
  []
  (doseq [k @test-keys]
    (remove-method strat/response->event k)
    (remove-method strat/next-turn-event k))
  (reset! test-keys #{}))

(use-fixtures :each
  (fn [f]
    (try (f) (finally (clear-test-methods!)))))

(defn- register-test-strategy!
  [k response-fn]
  (swap! test-keys conj k)
  (defmethod strat/response->event k [state response]
    (response-fn state response)))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- exec-state
  ([] (exec-state :default))
  ([strategy] (s/agent-state :executing {:turn 1 :strategy strategy})))

(defn- event-variant [e]
  (adt/adt-variant e))

;; =============================================================================
;; :default response->event
;; =============================================================================

(deftest default-response-maps-error-to-fatal
  (testing "error response maps to :event/fatal with err map"
    (let [resp   {:error {:code 500 :message "boom"}}
          ev     (strat/response->event (exec-state) resp)]
      (is (s/event? ev))
      (is (= :event/fatal (event-variant ev)))
      (is (= {:code 500 :message "boom"} (:err ev)))))

  (testing "error-as-string is wrapped into {:message ...}"
    (let [ev (strat/response->event (exec-state) {:error "timeout"})]
      (is (= :event/fatal (event-variant ev)))
      (is (= {:message "timeout"} (:err ev))))))

(deftest default-response-maps-tool-calls-to-tool-response
  (let [calls [{:name "grep" :arguments "{}"}
               {:name "read" :arguments "{}"}]
        resp  {:content nil :tool_calls calls}
        ev    (strat/response->event (exec-state) resp)]
    (is (s/event? ev))
    (is (= :event/tool-response (event-variant ev)))
    (is (= calls (:tool-calls ev)))))

(deftest default-response-maps-plain-text-to-text-response
  (testing "non-empty text content with no tool calls"
    (let [ev (strat/response->event (exec-state)
                                    {:content "hello" :tool_calls nil})]
      (is (= :event/text-response (event-variant ev)))))

  (testing "empty string with no tool calls still terminates"
    (let [ev (strat/response->event (exec-state)
                                    {:content "" :tool_calls []})]
      (is (= :event/text-response (event-variant ev))))))

;; =============================================================================
;; strategy-of + fallback for states without :strategy
;; =============================================================================

(deftest strategy-of-defaults-when-missing
  (testing "states without :strategy read back as :default"
    (is (= :default (strat/strategy-of (s/agent-state :idle))))
    (is (= :default (strat/strategy-of (s/agent-state :merging
                                                      {:children #{}}))))))

(deftest non-executing-states-use-default-method
  (testing "response->event on :idle routes through :default"
    (let [ev (strat/response->event (s/agent-state :idle)
                                    {:content "hi"})]
      (is (= :event/text-response (event-variant ev))))))

;; =============================================================================
;; :default next-turn-event
;; =============================================================================

(deftest default-next-turn-event-increments
  (testing "increments :turn by 1"
    (let [ev (strat/next-turn-event (exec-state :default))]
      (is (= :event/turn-started (event-variant ev)))
      (is (= 2 (:turn ev)))))

  (testing "missing :turn coerced to 0 then incremented"
    (let [ev (strat/next-turn-event (s/agent-state :spawning {:parent :p}))]
      (is (= :event/turn-started (event-variant ev)))
      (is (= 1 (:turn ev))))))

;; =============================================================================
;; OCP — register custom strategy via defmethod, core untouched
;; =============================================================================

(deftest custom-strategy-dispatches-via-defmethod
  (register-test-strategy! ::consensus
                           (fn [_state _resp]
                             (s/event :event/peer-arrived {:peer :c1})))
  (let [state (exec-state ::consensus)
        ev    (strat/response->event state {:content "anything"})]
    (is (= :event/peer-arrived (event-variant ev)))
    (is (= :c1 (:peer ev)))))

(deftest custom-strategy-does-not-leak-to-default
  (register-test-strategy! ::exotic
                           (fn [_ _]
                             (s/event :event/abort)))
  (testing "different strategy key still dispatches to :default"
    (let [ev (strat/response->event (exec-state :default)
                                    {:content "x"})]
      (is (= :event/text-response (event-variant ev))))))

(deftest registry-introspection
  (is (contains? (strat/registered-strategies) :default))
  (is (strat/strategy-registered? :default))

  (register-test-strategy! ::probe (fn [_ _] (s/event :event/abort)))
  (is (contains? (strat/registered-strategies) ::probe))
  (is (strat/strategy-registered? ::probe))

  (clear-test-methods!)
  (is (not (strat/strategy-registered? ::probe))))
