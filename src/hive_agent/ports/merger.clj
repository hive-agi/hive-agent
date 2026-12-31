(ns hive-agent.ports.merger
  "Merger port — fold a child persona's result into the parent state.

   Used by personas that spawn children (Spawner) AND need to reconcile
   their outputs. A persona that spawns fire-and-forget children does
   not compose this port.

   TODO(T5): merge semantics interact with CRDT wrappers in
   hive-agent.crdts.* — T7 lands the concrete implementations."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def ChildResult
  "Arbitrary child-produced payload. Implementations agree on shape."
  any?)

(def MergedState
  "The parent state after folding in the child result."
  [:map])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol Merger
  "Consume a child persona's result and produce updated parent state."

  (consume-child-result [this child-persona-id result]
    "Fold the child's result into parent state.

     Preconditions:
       - child-persona-id is a keyword matching a previously-spawned child
       - result is the unwrapped value the child produced (not itself
         a Result — the caller has already drained the rail)

     Returns Result<merged-state>:
       ok  -> new state reflecting the child's contribution
       err -> :merge/conflict, :merge/unknown-child, etc."))
