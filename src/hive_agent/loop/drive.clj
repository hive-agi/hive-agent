;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.drive
  "The turns of a transparent run (hive-agent.loop.core/run-agent).

   Every iteration first settles the turn boundary: abort, constraints, the
   clock, an answer that ends the run, the turns. The lease is read from its
   atom each time, so what lands during a turn counts on the next one. Then it
   makes one model call: a working turn, or the run's last call, which offers no
   tools and whose answer is the report.

   RUN is what stays the same for a run: `init/init-loop-context`'s map, the
   caller's hooks, :strategy, :budget*, :clock and :finalize. ST is what a turn
   changes: {:messages :turn :calls :streak :final}, :final naming what ran out
   (:turns or :time) once the next call is the last. A step answers
   {:exit [outcome log-line]} or {:go-on st}."
  (:require [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.boundary :as boundary]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.constraints.dispatch :as constraints]
            [hive-agent.loop.events.bridge :as loop-events]
            [hive-agent.loop.exits :as exits]
            [hive-agent.loop.io :as io]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.loop.session.lifecycle :as session]
            [hive-agent.loop.strategy :as strategy]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.turn :as turn]
            [hive-agent.loop.turn.dispatch :as turn-dispatch]
            [hive-agent.loop.turn.input :as turn-input]
            [hive-agent.loop.vitals :as vitals]
            [hive-agent.state :as state]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; The turn boundary
;; =============================================================================

(defn constraints-now
  "`constraints` as they hold on the lease `budget`. A :max-turns that
   :follows-lease? (the one a run was started with) moves with every turn the
   lease was granted, borrowed or lent; one set later (constrain!) is absolute.
   Pure."
  [constraints budget]
  (if (and (:follows-lease? constraints) (:max-turns constraints))
    (update constraints :max-turns + (- (budget/limit budget) (long (:initial budget))))
    constraints))

(defn- pre-flight
  "The ending of a run that was aborted or hit a constraint, else nil."
  [{:keys [abort-flag constraints-atom cost-atom budget* agent-id kg-path]} {:keys [turn calls]}]
  (constraints/pre-flight
   {:abort-flag       abort-flag
    :constraint       (outcomes/check-constraints
                       (some-> constraints-atom deref (constraints-now @budget*) volatile!)
                       turn cost-atom)
    :agent-id         agent-id
    :turn             turn
    :total-tool-calls calls
    :kg-path          kg-path}))

(defn- last-call
  "ST with NOTICES, its next call being the last because CAUSE ran out. Pure."
  [st cause notices]
  (-> st (update :messages into notices) (assoc :final cause)))

(defn- out-of-time
  "ST once the clock ran out: its last call, or as it was when minutes came."
  [{:keys [budget* clock]} st]
  (if (boundary/out-of-time! budget* clock)
    (last-call st :time (conj (plea/answer-notices! budget*) (budget/notice tb/wrap-up-notice)))
    st))

(defn- out-of-turns
  "The step of a run that used up its grant: a decision, not a wall. A grant
   goes on with a notice; a denial with wrap-up on buys the last call; else the
   run ends here."
  [{:keys [budget* clock agent-id kg-path]} {:keys [messages turn calls] :as st}]
  (let [lease        @budget*
        last-content (or (:content (last messages)) "")
        told         (boundary/out-of-turns!
                      budget* clock
                      {:turn         (dec turn)
                       :last-content last-content
                       :vitals       (vitals/read-vitals (vitals/from-messages messages)
                                                         (budget/vitals-window lease)
                                                         (:vitals-thresholds lease))})]
    (cond
      (:final? told) {:go-on (last-call st :turns (:notices told))}
      told           {:go-on (update st :messages into (:notices told))}
      :else
      (do (io/write-turn-metadata! kg-path turn {:event :max-turns-exceeded :total-tool-calls calls})
          {:exit (exits/max-turns-exceeded agent-id turn calls kg-path
                                           (budget/limit @budget*) last-content)}))))

(defn- settle-boundary
  "The step the boundary before ST's turn calls for, or nil when that turn may
   be taken. The clock comes before the turns: no judge can extend it."
  [{:keys [budget* clock] :as run} st]
  (if-let [ending (pre-flight run st)]
    {:exit ending}
    (cond
      (:final st)                                   nil
      (tb/lapsed? (:time @budget*) (clock))         {:go-on (out-of-time run st)}
      (boundary/told-to-end! budget* clock)         {:go-on (last-call st :turns (plea/answer-notices! budget*))}
      (budget/exhausted? @budget* (dec (:turn st))) (out-of-turns run st))))

;; =============================================================================
;; The model call
;; =============================================================================

(defn- ask!
  "Put ST to the model, with the messages that waited for the run:
   {:history <what it was sent> :response r}. The last call offers no tools."
  [{:keys [agent-id model strategy budget* message-queue transcript-log sidechain
           router provider api-key fallback-models cost-atom kg-path kg-compress?] :as run}
   {:keys [messages turn final]}]
  (loop-events/turn-started! {:agent-id agent-id :turn turn :strategy strategy})
  (let [history  (:messages (turn-input/prepare! {:messages       messages
                                                  :message-queue  message-queue
                                                  :transcript-log transcript-log
                                                  :sidechain      sidechain
                                                  :turn           turn}))
        response (turn/call-llm router history model (when-not final (:tool-schemas run))
                                provider api-key turn
                                (cond-> {:agent-id        agent-id
                                         :run-id          (:run-id run)
                                         :fallback-models fallback-models}
                                  final (assoc :effort (:effort run))))]
    (loop-events/llm-response-received!
     {:agent-id agent-id :turn turn :model model :response response})
    (io/log-turn turn response (if final 0 (count (:tool_calls response))))
    (turn/record-turn! transcript-log sidechain turn response
                       cost-atom kg-path model kg-compress? agent-id)
    {:history history :response response}))

(defn- report!
  "The run's last call: its answer is the report, and the run still ended by
   running out."
  [{:keys [budget* agent-id kg-path] :as run} {:keys [turn calls final] :as st}]
  (let [content (or (:content (:response (ask! run st))) "")
        time?   (= :time final)]
    (io/write-turn-metadata! kg-path turn
                             {:event (if time? :time-budget-exceeded :max-turns-exceeded)
                              :wrap-up? true :total-tool-calls calls})
    {:exit (if time?
             (exits/time-budget agent-id turn calls
                                {:kg-path kg-path :content content
                                 :ms      (get-in @budget* [:time :time/granted-ms])})
             (exits/max-turns-exceeded agent-id (inc turn) calls kg-path
                                       (budget/limit @budget*) content))}))

(defn- after-step
  "The step a handled AgentState STEP makes of ST. Pure."
  [st step]
  (if (= :exit (:type step))
    {:exit (:outcome+log step)}
    {:go-on (-> st
                (update :turn inc)
                (assoc :messages (:messages step)
                       :calls    (:total-tool-calls step)
                       :streak   (:repeat-count step)))}))

(defn- work!
  "A working turn: the notices that are due, the model call, and what its answer
   asks for, by the run's strategy and the AgentState machine."
  [{:keys [budget* clock agent-id kg-path strategy] :as run} {:keys [turn calls streak] :as st}]
  (let [notices (boundary/with-low-notices {:budget* budget* :turns (dec turn) :clock clock}
                                           (plea/answer-notices! budget*))
        {:keys [history response]} (ask! run (update st :messages into notices))
        before  (state/agent-state :executing {:turn (int turn) :strategy strategy})
        moved   (state/transition before (strategy/response->event before response))]
    (if (r/err? moved)
      {:exit (exits/illegal-transition agent-id turn calls kg-path (:err moved))}
      (after-step st (turn-dispatch/handle-state
                      (assoc run
                             :next-state       (:ok moved)
                             :turn             turn
                             :total-tool-calls calls
                             :repeat-count     streak
                             :messages         history
                             :response         response
                             :max-turns        (budget/limit @budget*)
                             :budget           budget*))))))

;; =============================================================================
;; The run
;; =============================================================================

(defn drive!
  "Take turns from MESSAGES until RUN ends. Returns its result map."
  [{:keys [budget*] :as run} messages]
  (loop [st {:messages messages :turn 1 :calls 0 :streak rb/empty-streak :final nil}]
    (swap! budget* budget/mark-used (dec (:turn st)))
    (let [{:keys [exit go-on]} (or (settle-boundary run st)
                                   (if (:final st) (report! run st) (work! run st)))]
      (if exit
        (apply session/finish! (select-keys run [:agent-id :store :finalize]) exit)
        (recur go-on)))))

(m/=> constraints-now
      [:=> [:cat [:map [:max-turns {:optional true} [:maybe :int]]
                  [:follows-lease? {:optional true} :boolean]]
            budget/TurnBudget]
       :map])
