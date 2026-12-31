(ns hive-agent.ports.executor
  "Executor port — single turn of an agent event loop.

   Smallest possible surface for running agent work. A persona that can
   execute turns composes this port; a persona that only reports or only
   merges does NOT need it.

   Port methods return hive-dsl.result Results (ok or err) — railway
   style; no exceptions cross the boundary. Implementations MUST NOT
   mutate `state` in place — return new state in the ok tuple.

   TODO(T5): persona spawn will validate that required ports are
   provided and satisfy? the protocols here."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def State
  "Opaque agent state map. Implementations pick the shape."
  [:map])

(def Event
  "An external stimulus (tool result, timer, upstream message, etc.)."
  [:map [:event/type keyword?]])

(def Action
  "An outgoing effect the persona wants the runtime to perform."
  [:map [:action/type keyword?]])

(def RunTurnOk
  "Successful turn result: next state plus actions to dispatch."
  [:tuple State [:vector Action]])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol Executor
  "Single-turn event executor.

   A persona that wants to react to events composes this port. Turn
   boundaries are explicit — each (run-turn) call is one atomic step."

  (run-turn [this state event]
    "Process one event against the current state.

     Preconditions:
       - state matches the persona's agreed state schema
       - event matches Event schema (has :event/type)

     Returns Result<[new-state actions]>:
       ok  -> [new-state vector-of-actions]
       err -> category keyword + context map

     Implementations MUST be pure wrt process state outside of `state`:
     side effects belong in the returned actions, not the fn body."))
