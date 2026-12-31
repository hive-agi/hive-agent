(ns hive-agent.state
  "AgentState + Event ADTs and pure transition function (T3).

   Replaces the scattered per-turn atoms used inside `hive-agent.loop.core`
   (abort-flag, cost-atom, transcript-log, constraints-atom, message-queue,
   recur-local repeat-count) with a single closed sum-type value.

   Contents:
     - AgentState  — 7 lifecycle variants
     - Event       — 9 input event variants
     - transition  — AgentState × Event -> Result<AgentState>
                     (pure, total; illegal transitions -> err Result)

   This ns is intentionally free of any hive-mcp dependency and does not
   touch loop/core.clj. Wiring is the responsibility of T4.

   Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
   SPDX-License-Identifier: LicenseRef-MITNC-1.1"
  (:require [hive-dsl.adt    :as adt :refer [defadt adt-case]]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; AgentState ADT — closed lifecycle of a single agent turn-driver
;; =============================================================================
;;
;; Lifecycle sketch (happy path):
;;
;;   :idle --spawn--> :spawning --turn-started--> :executing
;;        \---abort--> :done(aborted)
;;
;;   :executing --tool-response--> :executing      (stay, same turn)
;;              --text-response---> :done          (normal completion)
;;              --peer-arrived----> :awaiting-peers
;;              --max-turns------->  :done
;;              --constraint-hit--> :done
;;              --abort-----------> :done
;;              --fatal-----------> :error
;;
;;   :awaiting-peers --peer-result (last)--> :merging
;;   :merging        --text-response-------> :done
;;
;;   :done and :error are terminal.

(defadt AgentState
  "Closed lifecycle of an agent's loop state.

   Variants:
     :idle            — created, not yet started
     :spawning        — parent spawn handshake in flight
     :executing       — processing turn N with strategy K
     :awaiting-peers  — blocked waiting on peer personas
     :merging         — aggregating peer results
     :done            — terminal success
     :error           — terminal failure"
  :idle
  [:spawning       {:parent any?}]
  [:executing      {:turn int? :strategy keyword?}]
  [:awaiting-peers {:deps set?}]
  [:merging        {:children set?}]
  [:done           {:exit-code keyword? :result any?}]
  [:error          {:err map?}])

(def all-states
  "Set of all AgentState variant keywords."
  (:variants AgentState))

(def terminal-states
  "Variant keywords for terminal states."
  #{:done :error})

(defn terminal?
  "True if the given AgentState is terminal (no further transitions)."
  [s]
  (contains? terminal-states (adt/adt-variant s)))

(m/=> terminal?
  ;; Total: anything that is not a terminal AgentState answers false
  ;; (persona/spawn asks it of whatever :state a parent carries).
  [:=> [:cat [:or AgentStateMalli :any]] :boolean])

;; =============================================================================
;; Event ADT — inputs that drive the state machine
;; =============================================================================

(defadt Event
  "Input events to the AgentState transition function.

   Variants:
     :event/turn-started    — a new turn begins
     :event/tool-response   — model emitted tool calls, same turn continues
     :event/text-response   — model emitted terminal text (no tools)
     :event/peer-arrived    — a peer persona became visible
     :event/peer-result     — a peer returned its result
     :event/max-turns       — static turn limit reached
     :event/constraint-hit  — a dynamic constraint (budget, etc.) was hit
     :event/abort           — external abort signal
     :event/fatal           — unrecoverable error"
  [:event/turn-started   {:turn int?}]
  [:event/tool-response  {:tool-calls sequential?}]
  :event/text-response
  [:event/peer-arrived   {:peer any?}]
  [:event/peer-result    {:peer any? :result any?}]
  :event/max-turns
  [:event/constraint-hit {:constraint keyword?}]
  :event/abort
  [:event/fatal          {:err map?}])

(def all-events
  "Set of all Event variant keywords."
  (:variants Event))

;; =============================================================================
;; transition — pure AgentState × Event -> Result<AgentState>
;; =============================================================================

(defn- illegal
  "Build the standard :illegal-transition err Result."
  [state event]
  (r/err :illegal-transition
         {:from  (adt/adt-variant state)
          :event (adt/adt-variant event)
          :state state
          :event-value event}))

(defn- on-idle
  [state event]
  (adt-case Event event
    :event/turn-started    (r/ok (agent-state :spawning {:parent (:parent event)}))
    :event/abort           (r/ok (agent-state :done {:exit-code :aborted :result nil}))
    :event/fatal           (r/ok (agent-state :error {:err (:err event)}))
    :event/tool-response   (illegal state event)
    :event/text-response   (illegal state event)
    :event/peer-arrived    (illegal state event)
    :event/peer-result     (illegal state event)
    :event/max-turns       (illegal state event)
    :event/constraint-hit  (illegal state event)))

(defn- on-spawning
  [state event]
  (adt-case Event event
    :event/turn-started    (r/ok (agent-state :executing
                                              {:turn     (:turn event)
                                               :strategy :default}))
    :event/abort           (r/ok (agent-state :done {:exit-code :aborted :result nil}))
    :event/fatal           (r/ok (agent-state :error {:err (:err event)}))
    :event/tool-response   (illegal state event)
    :event/text-response   (illegal state event)
    :event/peer-arrived    (illegal state event)
    :event/peer-result     (illegal state event)
    :event/max-turns       (illegal state event)
    :event/constraint-hit  (illegal state event)))

(defn- on-executing
  [state event]
  (adt-case Event event
    :event/turn-started    (r/ok (agent-state :executing
                                              {:turn     (:turn event)
                                               :strategy (:strategy state)}))
    :event/tool-response   (r/ok state)
    :event/text-response   (r/ok (agent-state :done
                                              {:exit-code :completed
                                               :result    nil}))
    :event/peer-arrived    (r/ok (agent-state :awaiting-peers
                                              {:deps #{(:peer event)}}))
    :event/peer-result     (illegal state event)
    :event/max-turns       (r/ok (agent-state :done
                                              {:exit-code :max-turns
                                               :result    nil}))
    :event/constraint-hit  (r/ok (agent-state :done
                                              {:exit-code :constraint-hit
                                               :result    {:constraint (:constraint event)}}))
    :event/abort           (r/ok (agent-state :done {:exit-code :aborted :result nil}))
    :event/fatal           (r/ok (agent-state :error {:err (:err event)}))))

(defn- on-awaiting-peers
  [state event]
  (adt-case Event event
    :event/peer-arrived    (r/ok (agent-state :awaiting-peers
                                              {:deps (conj (:deps state) (:peer event))}))
    :event/peer-result     (let [remaining (disj (:deps state) (:peer event))]
                             (if (empty? remaining)
                               (r/ok (agent-state :merging
                                                  {:children #{(:peer event)}}))
                               (r/ok (agent-state :awaiting-peers
                                                  {:deps remaining}))))
    :event/abort           (r/ok (agent-state :done {:exit-code :aborted :result nil}))
    :event/fatal           (r/ok (agent-state :error {:err (:err event)}))
    :event/constraint-hit  (r/ok (agent-state :done
                                              {:exit-code :constraint-hit
                                               :result    {:constraint (:constraint event)}}))
    :event/max-turns       (r/ok (agent-state :done
                                              {:exit-code :max-turns
                                               :result    nil}))
    :event/turn-started    (illegal state event)
    :event/tool-response   (illegal state event)
    :event/text-response   (illegal state event)))

(defn- on-merging
  [state event]
  (adt-case Event event
    :event/peer-result     (r/ok (agent-state :merging
                                              {:children (conj (:children state)
                                                               (:peer event))}))
    :event/text-response   (r/ok (agent-state :done
                                              {:exit-code :completed
                                               :result    {:children (:children state)}}))
    :event/abort           (r/ok (agent-state :done {:exit-code :aborted :result nil}))
    :event/fatal           (r/ok (agent-state :error {:err (:err event)}))
    :event/turn-started    (illegal state event)
    :event/tool-response   (illegal state event)
    :event/peer-arrived    (illegal state event)
    :event/max-turns       (illegal state event)
    :event/constraint-hit  (illegal state event)))

(defn- on-terminal
  "All events in terminal states (:done, :error) are illegal."
  [state event]
  (illegal state event))

(defn transition
  "Pure state machine step.

     (transition state event) -> (result/ok state') | (result/err :illegal-transition ...)

   Never throws. Totality is enforced by `adt-case` exhaustiveness on both
   AgentState and Event at macro-expansion time. Illegal edges are modeled
   as err Results so callers can keep the state machine moving on a happy
   path without conditionals."
  [state event]
  {:pre [(agent-state? state) (event? event)]}
  (adt-case AgentState state
    :idle            (on-idle state event)
    :spawning        (on-spawning state event)
    :executing       (on-executing state event)
    :awaiting-peers  (on-awaiting-peers state event)
    :merging         (on-merging state event)
    :done            (on-terminal state event)
    :error           (on-terminal state event)))

(def ^:private TransitionResult
  "What `transition` returns: ok with the next AgentState, or the
   :illegal-transition err naming the edge."
  [:or
   [:map [:ok AgentStateMalli]]
   [:map
    [:error [:= :illegal-transition]]
    [:from keyword?]
    [:event keyword?]]])

(m/=> transition [:=> [:cat AgentStateMalli EventMalli] TransitionResult])

(defn initial
  "The default starting state — :idle with no data."
  []
  (agent-state :idle))

(m/=> initial [:=> [:cat] AgentStateMalli])
