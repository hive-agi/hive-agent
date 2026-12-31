;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.bb-agentic.telemetry
  "L2 boundary - the recording, metering and shout cluster of the bb agentic
   loop (hive-agent.loop.bb-agentic).

   Every entry point takes ONE parameter object (a map naming the run: its
   agent, project, turn, state atom) instead of a long positional arity, so
   the run's identity travels as data and each function reads only the keys
   it names.

   Stratification (CPPB):
     L1 calculation : metered-response
     L2 boundary    : clock-ms, safe-shout, record-entry!, record-exchange!,
                      meter-turn!, enter-phase!, note-answered-turn!

   Each function here is one boundary effect of the run's turn and
   soft-fails: a store, a meter or a shout port that throws costs
   observability, never the run."
  (:require [hive-agent.compress.arrival           :as arrival]
            [hive-agent.cost                      :as cost]
            [hive-agent.events.shout-filters      :as sf]
            [hive-agent.loop.events.bridge        :as loop-events]
            [hive-agent.loop.repeat-break         :as rb]
            [hive-agent.loop.transcript.decorators :as decorators]
            [hive-agent.loop.transcript.entry     :as tentry]
            [hive-dsl.result                      :as r]
            [taoensso.timbre                      :as log]))

;; =============================================================================
;; L1 - calculation
;; =============================================================================

(defn metered-response
  "RESPONSE as the cost meter reads it: the provider and model of REQUEST
   filled in where the response does not name them, so a Venice list price
   can be found for the model the call was made on. Pure."
  [request response]
  (cond-> response
    (and (nil? (:model response)) (:model request))       (assoc :model (str (:model request)))
    (and (nil? (:provider response)) (:provider request)) (assoc :provider (:provider request))))

;; =============================================================================
;; L2 - boundary effects
;; =============================================================================

(defn clock-ms
  "Epoch ms from CLOCK, the run's 0-arity clock port (config :clock, the
   one the kernel's time budget reads); nil is the system clock. The stall
   watch, the progress stamps and the phase :since all read it, so idle
   time is measured on one clock."
  [clock]
  (long (if clock (clock) (System/currentTimeMillis))))

(defn- hivemind-shout
  "The default shout port: hive-mcp's hivemind, lazily resolved so this ns
   stays loadable when hive-mcp is absent."
  [agent-id event-type data]
  (when-let [shout-fn (requiring-resolve 'hive-mcp.hivemind.core/shout!)]
    (shout-fn agent-id event-type data)))

(defn safe-shout
  "Best-effort shout through the run's shout port (`:shout-fn` on the run,
   a `(fn [agent-id event-type data])`; nil means the hivemind). The shout is
   routed through hive-agent.events.shout-filters first: a dropped or
   diverted shout never reaches the port. Returns nil; never throws into the
   kernel.

   Failures are logged at :debug rather than fully swallowed - silent
   discard of every shout was the observability hole behind the
   bb-ling \"no transcript, no events\" symptom (kanban E2E-1).

   `ctx` is the run's identity: {:shout-fn :agent-id}."
  [{:keys [shout-fn agent-id]} event-type data]
  (let [result (r/try-effect* :shout/failed
                 (sf/shout! {:agent-id agent-id :event-type event-type
                             :message (:message data) :data data}
                            (fn [_] ((or shout-fn hivemind-shout) agent-id event-type data))))]
    (when (r/err? result)
      (log/debug "[bb-agentic] safe-shout suppressed"
                 {:agent-id agent-id :event-type event-type :error result}))
    nil))

(defn record-entry!
  "Single transcript-entry-recorded! emission of one `entry/exchange-entries`
   payload. Soft-fails. `project-id` rides along so the lazy store path
   partitions like the session-started path. `kanban-task-id`, when the run
   serves a card, is stamped on the entry (:transcript/kanban-task-id).

   `ctx` is the run's identity: {:agent-id :project-id :turn
   :kanban-task-id}."
  [{:keys [agent-id project-id turn kanban-task-id]} payload]
  (try
    (loop-events/transcript-entry-recorded!
     (cond-> (merge {:cost-usd 0.0}
                    payload
                    {:agent-id   agent-id
                     :project-id project-id
                     :turn       turn})
       (some? kanban-task-id) (assoc :kanban-task-id kanban-task-id)))
    (catch Throwable t
      (log/debug "record-entry! soft-failed:" (.getMessage t)))))

(defn record-exchange!
  "Persist the turn's exchange to the registered ITranscriptStore:
   request messages not yet recorded (high-water mark in state*
   :recorded-count), then the assistant/error turn, then the tool results of
   THIS turn's calls (they ride on the response as metadata,
   repeat-break/tool-results). The tool rows are recorded as soon as the
   batch ends, so a next LLM call that hangs never reads as a hung tool; the
   high-water mark counts them, so the next request, which carries them as
   history, does not record them again. The entries are the pure fold
   `entry/exchange-entries`: assistant rows carry their reasoning and tool
   calls, tool rows the call id, tool name, ok? and duration.

   Fail closed: when a store decorator refused this agent's transcript
   (`decorators/refused?`), NO entry is emitted at all, so neither a store,
   the JSONL fallback nor an event observer sees the exchange. The high-water
   mark still advances.

   `ctx` is the turn: {:state* :agent-id :project-id :turn :request
   :response :turn-usd}."
  [{:keys [state* agent-id project-id turn request response turn-usd]}]
  (let [msgs     (vec (:messages request))
        ;; What the tools printed: a result arrival compression shortened
        ;; carries its original (hive-agent.compress.arrival/original).
        results  (mapv arrival/original (rb/tool-results response))
        recorded (or (:recorded-count @state*) 0)
        ;; The response row follows the request messages not yet recorded;
        ;; it alone carries the turn's USD (nil when unpriced), so a sum
        ;; over a run's rows is the run's cost.
        resp-at  (max 0 (- (count msgs) recorded))
        entry-of {:agent-id       agent-id
                  :project-id     project-id
                  :turn           turn
                  :kanban-task-id (:kanban-task-id @state*)}]
    (if (decorators/refused? agent-id)
      (log/debug "[bb-agentic] exchange not recorded: transcript refused"
                 {:agent-id agent-id :turn turn})
      (doseq [[i payload] (map-indexed vector (tentry/exchange-entries msgs recorded response results))]
        (record-entry! entry-of
                       (cond-> payload (= i resp-at) (assoc :cost-usd turn-usd)))))
    (swap! state* update :recorded-count
           #(max (or % 0) (+ (count msgs) 1 (count results))))))

(defn meter-turn!
  "Meter one answered turn into state* :cost (hive-agent.cost/fold-totals),
   set :cost-usd to the run's USD (nil once a call was unpriced: never a
   silent 0) and emit :budget/cost-accumulated with the cache split. Returns
   the event payload. Never throws into the turn.

   `ctx` is the turn: {:state* :agent-id :turn :request :response}."
  [{:keys [state* agent-id turn request response]}]
  (try
    (let [resp  (metered-response request response)
          delta (cost/meter-response resp)
          [old new] (swap-vals! state*
                                (fn [st]
                                  (let [totals (cost/fold-totals (:cost st) delta (:model resp))]
                                    (assoc st :cost totals :cost-usd (cost/usd totals)))))
          payload (cost/cost-event-payload agent-id turn (:cost old) (:cost new))]
      (when agent-id
        (try (loop-events/budget-cost-accumulated! payload)
             (catch Throwable t
               (log/debug t "[bb-agentic] budget-cost-accumulated! soft-failed"))))
      payload)
    (catch Throwable t
      (log/debug t "[bb-agentic] cost metering soft-failed" {:agent-id agent-id :turn turn})
      nil)))

(defn enter-phase!
  "Record on state* the phase the run's turn is in: `phase` ({:phase :llm
   ...} or {:phase :tools ...}) stamped with :since (epoch ms on the run's
   CLOCK), so the stall watch can say where a stall sits.
   A phase that names the turn already recorded keeps what it does not
   restate (the provider call adds :provider and :model to the loop's own
   :llm entry). Never throws.

   `ctx` is the run: {:state* :clock}."
  [{:keys [state* clock]} phase]
  (try
    (let [now (clock-ms clock)]
      (swap! state* update :phase
             (fn [old]
               (if (and old (= (:phase old) (:phase phase)) (= (:turn old) (:turn phase)))
                 (merge old phase)
                 (assoc phase :since now)))))
    (catch Throwable t
      (log/debug t "[bb-agentic] phase not recorded"))))

(defn note-answered-turn!
  "Fold one answered turn into state*: counts, transcript, progress stamp,
   and the error the response carried, if any. The progress stamp is read
   from the run's CLOCK, the one the stall watch compares it with.

   `ctx` is the run: {:state* :clock}."
  [{:keys [state* clock]} turn response]
  (swap! state* update :turns inc)
  (swap! state* update :tool-calls (fnil + 0) (count (:tool_calls response)))
  (swap! state* update :transcript conj {:turn turn :response response})
  (swap! state* assoc :last-progress-at (clock-ms clock) :stalled? false
         :phase nil)
  (when (some? (:error response))
    (swap! state* assoc :last-error (if (map? (:error response))
                                      (:error response)
                                      {:message (str (:error response))}))))
