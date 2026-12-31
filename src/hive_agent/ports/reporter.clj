(ns hive-agent.ports.reporter
  "Reporter port — emit findings back to the orchestrator.

   Personas that produce structured findings (scout, critic, judge) compose
   this port. Personas that only consume do not.

   Implementations may batch internally; `flush-pending` forces a drain.

   TODO(T5): persona-level validation ensures :reporter port is present
   for any persona that declares :outputs."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def Finding
  "A single structured finding emitted upstream."
  [:map
   [:finding/type keyword?]
   [:finding/payload any?]])

(def Ack
  "Acknowledgement returned from emit-finding — at minimum a stable id."
  [:map [:ack/id any?]])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol Reporter
  "Emission of findings + flush of pending buffered findings."

  (emit-finding [this finding]
    "Submit one finding. Buffering is implementation-defined.

     Preconditions:
       - finding satisfies Finding schema

     Returns Result<ack> — the ack is meaningful to the caller runtime
     but opaque at the port layer.")

  (flush-pending [this]
    "Drain any buffered findings synchronously.

     Returns Result<count> where count is the number of findings drained.
     ok with 0 is legitimate (nothing pending)."))
