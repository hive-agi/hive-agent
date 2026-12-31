(ns hive-agent.loop.strategy
  "Pluggable loop strategies (T4) — OCP dispatch via multimethod.

   A *strategy* names a family of turn behaviours selectable at spawn time
   and carried in `AgentState :executing {:strategy kw}`. The core loop is
   closed to modification: new strategies are pure additions (defmethod)
   in any namespace.

   ## Extension points

   Each strategy provides (at minimum) a `response->event` method: given
   the current `AgentState` and an LLM response map, produce the `Event`
   to feed into `hive-agent.state/transition`.

   Optionally, a strategy may override `next-turn-event` to change how
   the turn counter advances. The default increments `:turn` by one.

   Both multimethods dispatch on the `:strategy` keyword read off the
   state. States that do not carry a strategy (e.g. `:idle`, `:merging`)
   fall through to `:default`.

   ## Registering a strategy

       (defmethod response->event :consensus
         [_state response]
         ;; emit :event/peer-arrived whenever the model tags a peer, etc.
         ...)

   After registration, callers pass `:strategy :consensus` when entering
   the `:executing` state; no code in `hive-agent.loop.core` changes.

   ## Relationship to T3 / T6

   This ns depends only on `hive-agent.state` (pure ADT + transition).
   It is free of any hive-mcp coupling and has no ports — wiring into the
   big loop is the responsibility of `hive-agent.loop.core`.

   Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
   SPDX-License-Identifier: LicenseRef-MITNC-1.1"
  (:require [hive-agent.state :as s]))

;; =============================================================================
;; Dispatch helpers
;; =============================================================================

(def ^:const default-strategy
  "Fallback strategy key used whenever `state` carries no `:strategy`."
  :default)

(defn strategy-of
  "Return the strategy keyword for `state`, or `:default` when unset."
  [state]
  (or (:strategy state) default-strategy))

(defn- has-tool-calls?
  "True when the response carries a non-empty :tool_calls seq."
  [response]
  (boolean (seq (:tool_calls response))))

;; =============================================================================
;; response->event — strategy-specific LLM-response → Event mapping
;; =============================================================================

(defmulti response->event
  "Strategy hook: derive the next `Event` from the current `state` and
   the LLM `response` map.

   Dispatch value: `(strategy-of state)`.

   Contract:
     - Must return a value satisfying `hive-agent.state/event?`.
     - Must be pure and total (no throws). Illegal transitions are the
       responsibility of `hive-agent.state/transition`, not the strategy."
  (fn [state _response] (strategy-of state)))

(defmethod response->event :default
  [_state response]
  (cond
    (:error response)
    (s/event :event/fatal {:err (if (map? (:error response))
                                  (:error response)
                                  {:message (str (:error response))})})

    (has-tool-calls? response)
    (s/event :event/tool-response {:tool-calls (vec (:tool_calls response))})

    :else
    (s/event :event/text-response)))

;; =============================================================================
;; next-turn-event — strategy-specific turn advancement
;; =============================================================================

(defmulti next-turn-event
  "Strategy hook: produce the `:event/turn-started` Event used to drive
   the next iteration. Default implementation increments `:turn` by 1."
  strategy-of)

(defmethod next-turn-event :default
  [state]
  (s/event :event/turn-started {:turn (inc (or (:turn state) 0))}))

;; =============================================================================
;; Registry introspection
;; =============================================================================

(defn registered-strategies
  "Set of keywords for which a `response->event` method is registered.
   Always includes `:default`."
  []
  (-> response->event methods keys set))

(defn strategy-registered?
  "True when `k` has an explicit `response->event` method (i.e. is not
   served purely by the `:default` fallback)."
  [k]
  (contains? (methods response->event) k))
