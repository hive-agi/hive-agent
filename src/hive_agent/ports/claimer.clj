(ns hive-agent.ports.claimer
  "Claimer port — atomic task-board claim/release for distributed work.

   Personas that pull work from a shared queue (worker lings, task-board
   consumers) compose this port. Claims are leases — they must be
   released, or a supervisor reaps them on timeout.

   TODO(T9): task-board implementation extends this protocol; claim
   record shape is finalized there."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def TaskId
  "Task identifier — impl chooses keyword vs string vs uuid."
  any?)

(def ClaimId
  "Claim handle returned from claim; passed to release."
  any?)

(def ClaimRecord
  "Claim metadata — at minimum carries the claim id and originating task."
  [:map
   [:claim/id any?]
   [:claim/task-id any?]])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol Claimer
  "Atomic claim / release against a task board.

   Contention resolution is impl-defined; the port only guarantees that
   `claim` either returns a valid claim-record (ok) or an err explaining
   why (e.g. :claim/contended, :claim/not-found)."

  (claim [this task-id]
    "Attempt to atomically claim a task.

     Preconditions:
       - task-id is known to the underlying board

     Returns Result<claim-record>:
       ok  -> ClaimRecord (:claim/id + :claim/task-id at minimum)
       err -> :claim/contended, :claim/not-found, :claim/expired, ...")

  (release [this claim-id reason]
    "Release a previously-held claim.

     Preconditions:
       - claim-id was returned from a prior (claim) ok-path
       - reason is a keyword (:done, :abandoned, :failed, etc.)

     Returns Result<nil>. Unknown/expired claim-id is not an error —
     release is idempotent by design."))
