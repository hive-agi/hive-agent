(ns hive-agent.loop.strategy-property-test
  "Property-based tests for hive-agent.loop.strategy.

   Properties:
     1. Totality:     response->event is total under :default — it never
                      throws and always returns a value satisfying
                      hive-agent.state/event?, for any response map.
     2. Composability: the Event returned by :default response->event is
                      legal input to hive-agent.state/transition from an
                      :executing state (no :illegal-transition for the
                      three canonical response shapes).
     3. Monotonicity: :default next-turn-event always strictly increases
                      (:turn state) by one."
  (:require [clojure.test                         :refer [deftest is]]
            [clojure.test.check.clojure-test      :refer [defspec]]
            [clojure.test.check.generators        :as gen]
            [clojure.test.check.properties        :as prop]
            [hive-agent.state                     :as s]
            [hive-agent.loop.strategy             :as strat]
            [hive-dsl.result                      :as r]))

;; =============================================================================
;; Generators
;; =============================================================================

(def ^:private gen-tool-call
  (gen/hash-map :name (gen/elements ["grep" "read" "write"])
                :arguments (gen/return "{}")))

(def ^:private gen-error-response
  (gen/fmap (fn [m] {:error m})
            (gen/hash-map :code (gen/choose 400 599)
                          :message gen/string-alphanumeric)))

(def ^:private gen-tool-response
  (gen/fmap (fn [calls]
              {:content nil :tool_calls calls})
            (gen/not-empty (gen/vector gen-tool-call 1 4))))

(def ^:private gen-text-response
  (gen/fmap (fn [s] {:content s :tool_calls []})
            gen/string-alphanumeric))

(def ^:private gen-response
  (gen/one-of [gen-error-response gen-tool-response gen-text-response]))

(def ^:private gen-exec-state
  (gen/fmap (fn [t] (s/agent-state :executing {:turn t :strategy :default}))
            (gen/fmap #(Math/abs ^long %) gen/small-integer)))

;; =============================================================================
;; Property 1 — Totality of :default response->event
;; =============================================================================

(defspec default-response-event-is-total 200
  (prop/for-all [state    gen-exec-state
                 response gen-response]
                (s/event? (strat/response->event state response))))

;; =============================================================================
;; Property 2 — Composes cleanly with state/transition from :executing
;; =============================================================================

(defspec default-response-event-composes-with-transition 200
  (prop/for-all [state    gen-exec-state
                 response gen-response]
                (let [ev  (strat/response->event state response)
                      res (s/transition state ev)]
                  ;; Either ok or — if err — it must NOT be :illegal-transition.
                  ;; The three response shapes we generate are all legal from
                  ;; :executing; any err here would indicate a strategy bug.
                  (or (r/ok? res)
                      (not= :illegal-transition (:error res))))))

;; =============================================================================
;; Property 3 — :default next-turn-event strictly increments :turn
;; =============================================================================

(defspec default-next-turn-event-increments 200
  (prop/for-all [state gen-exec-state]
                (let [ev (strat/next-turn-event state)]
                  (and (s/event? ev)
                       (= :event/turn-started (:adt/variant ev))
                       (= (inc (:turn state)) (:turn ev))))))
