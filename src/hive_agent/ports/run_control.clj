(ns hive-agent.ports.run-control
  "Run-control ports — host-neutral submit / await / observe / cancel / cleanup
   for ONE agent run, plus the coordinate that joins a run to its transcript.

   Leaf namespace: schemas and tiny protocols, no dependency on any hive-agent
   implementation and none on a host. An IAddon provider injects a run
   capability by implementing the leaves it can honour — five protocols rather
   than one god-port precisely so a provider that cannot cancel is not forced to
   pretend it can.

   Port methods return hive-dsl.result Results (ok or err) — railway style, no
   exceptions across the boundary, same as hive-agent.ports.executor.

   TWO INVARIANTS, binding on every implementation:

   1. FLUSH-BEFORE-TERMINAL. The transcript is committed and closed BEFORE a
      terminal state is published — cancellation and failure paths included.
      A caller that observes a terminal state and then asks
      `transcript-since(:run/final-cursor)` MUST get nothing new. If that races,
      it is a run-control bug, not a caller bug.

   2. READ-ONLY AGAINST THE TRANSCRIPT. Run-control performs no write op on
      ITranscriptStore. `fork-from-cursor` is a write, so :run/resume-from
      carries a bare cursor: a caller wanting a branch forks FIRST and submits
      under the resulting agent-id.

   There is deliberately NO streaming protocol. Tailing a run is a recipe over
   the two coordinates already here:

       (loop) observe-run -> RunStatus
              transcript-since (:run/cursor status)
       until  (terminal? status)

   Host-neutrality is a property of two facts OUTSIDE these shapes, and both
   need regression guards: transcript resolution is path-blind, and agent-id is
   CALLER-supplied. Nothing in RunSpec / RunHandle / RunStatus / RunOutcome
   gives a path, a cwd or a process handle anywhere to hide."
  (:require [malli.core :as m]))

;; =============================================================================
;; Coordinates
;; =============================================================================

(def AgentId
  "Transcript identity of a run — CALLER-supplied, and the same value the store
   files entries under as :transcript/agent-id."
  :string)

(def Cursor
  "The ONE comparable coordinate into a transcript. Backend-uniform: {:turn N}
   orders entries identically under every store backend, and transcript-since
   returns the entries whose :transcript/turn is strictly greater."
  [:map [:turn :int]])

(def TranscriptRef
  "Where a run's output is read, and from where."
  [:map
   [:agent-id AgentId]
   [:cursor Cursor]])

;; =============================================================================
;; Run shapes
;; =============================================================================

(def RunSpec
  "What to run.

   :run/resume-from is a BARE cursor, never a store: forking is a write op, and
   run-control is read-only against the transcript."
  [:map
   [:run/agent-id AgentId]
   [:run/task :string]
   [:run/adapter {:optional true} :keyword]
   [:run/resume-from {:optional true} Cursor]
   [:run/limits {:optional true} [:map [:max-turns {:optional true} :int]]]
   [:run/opts {:optional true} [:map]]])

(def RunState
  "Lifecycle of one run."
  [:enum :queued :running :succeeded :failed :cancelled])

(def terminal-states
  "States after which no further transcript entry appears for the run."
  #{:succeeded :failed :cancelled})

(def RunHandle
  "What submit! hands back: the run's identity and where to read it."
  [:map
   [:run/id :string]
   [:run/adapter :keyword]
   [:run/transcript-ref TranscriptRef]])

(def RunStatus
  "A point-in-time answer: what state, and how far the transcript has got."
  [:map
   [:run/state RunState]
   [:run/cursor Cursor]])

(def RunOutcome
  "A terminal answer. :run/final-cursor is the cursor the flush-before-terminal
   invariant is stated against; :run/error is present only for :failed.
   :run/answer is optional final public text of an observed successful run;
   it need not be copied into a durable checkpoint."
  (into RunStatus
        [[:run/final-cursor Cursor]
         [:run/answer {:optional true} :string]
         [:run/error {:optional true} [:map [:error/type :keyword]]]]))

(defn terminal?
  "True when `status` (a RunStatus or RunOutcome) has reached a state no further
   transcript entry follows."
  [status]
  (contains? terminal-states (:run/state status)))

;; =============================================================================
;; Ports — one capability each
;; =============================================================================

(defprotocol IRunSubmit
  (submit! [this run-spec]
    "Start the run described by `run-spec` (RunSpec). Non-blocking.
     Returns Result<RunHandle>. The handle's :run/transcript-ref names the
     agent-id the caller supplied and the cursor the run starts from."))

(defprotocol IRunContinue
  (continue! [this parent-handle run-spec]
    "Start one successor of an owned completed run in its native conversation.
     The caller supplies a fresh transcript identity and authorizes the parent.
     Return Result<RunHandle>. Never reopen the parent's transcript or replay a
     reserved successor. This is distinct from transcript cursor-based branching."))

(defprotocol IRunAwait
  (await-run [this handle timeout-ms]
    "Block until the run reaches a terminal state, or `timeout-ms` elapses.
     Returns Result<RunOutcome>.

     A timeout is an err, NOT a terminal outcome — the run is still going.
     On ok, flush-before-terminal holds: transcript-since on :run/final-cursor
     yields nothing new."))

(defprotocol IRunObserve
  (observe-run [this handle]
    "Non-blocking poll. Returns Result<RunStatus>. :run/cursor is the coordinate
     to pass to transcript-since to read what has appeared so far."))

(defprotocol IRunCancel
  (cancel! [this handle]
    "Request cancellation. Returns Result<RunStatus>.
     Cancellation is subject to flush-before-terminal: the transcript is closed
     before :cancelled is published. Cancelling an already-terminal run is not
     an error — it reports the state it found."))

(defprotocol IRunCleanup
  (cleanup! [this handle]
    "Release the HOST resources of a finished run — processes, temp dirs,
     in-memory registries. NEVER the transcript: the transcript outlives the
     run and is the evidence. Returns Result<nil>. Idempotent."))

;; =============================================================================
;; Validators — one definition, reused by implementations and their tests
;; =============================================================================

(def valid-run-spec? (m/validator RunSpec))
(def valid-run-handle? (m/validator RunHandle))
(def valid-run-status? (m/validator RunStatus))
(def valid-run-outcome? (m/validator RunOutcome))
