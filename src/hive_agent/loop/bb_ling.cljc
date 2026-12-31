(ns hive-agent.loop.bb-ling
  "Babashka-runtime ling: minimal headless agentic loop kernel.

   Goal: a loop driver that runs under both JVM and babashka, with no
   datalevin / hive-mcp / nrepl deps. Heavy effects (transcript
   writes, KG updates, hivemind shouts) are out of scope here — this ns
   is the pure dispatch core. Effectful adapters live elsewhere.

   Architecture:
     - state machine: hive-agent.state/transition (pure)
     - strategy hook: hive-agent.loop.strategy/response->event (multimethod)
     - exit shape  : hive-agent.loop.outcomes/LoopOutcome (ADT)
     - llm boundary: injected `llm-fn` of shape (fn [ctx state] response-map)

   The :bb-headless strategy is a thin OCP-extension of :default with the
   same response->event mapping. Variants (consensus, hypothesis, etc.)
   register their own defmethod without touching this kernel."
  (:require [hive-agent.state          :as s]
            [hive-agent.loop.strategy  :as strategy]
            [hive-agent.loop.outcomes  :as outcomes]
            [hive-dsl.adt              :as adt :refer [adt-case]]
            [hive-dsl.result           :as r]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.loop.vitals :as vitals]
            [hive-agent.loop.empty-reply :as er]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.inbox :as inbox]
            [clojure.string :as str]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.budget.boundary :as boundary
             :refer [with-low-notices out-of-time! told-to-end! out-of-turns!]]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; Strategy registration: :bb-headless (OCP extension)
;; =============================================================================

(defmethod strategy/response->event :bb-headless
  [_state response]
  ;; Same wire shape as :default. Kept distinct so future bb-only behaviours
  ;; (e.g. token-budget short-circuit, no-tool flag) can override here.
  (cond
    (:error response)
    (s/event :event/fatal {:err (if (map? (:error response))
                                  (:error response)
                                  {:message (str (:error response))})})

    (seq (:tool_calls response))
    (s/event :event/tool-response {:tool-calls (vec (:tool_calls response))})

    :else
    (s/event :event/text-response)))

(defmethod strategy/next-turn-event :bb-headless
  [state]
  (s/event :event/turn-started {:turn (inc (or (:turn state) 0))}))

;; =============================================================================
;; Turn-end gate
;; =============================================================================

(def max-recorded-calls
  "How many of a run's tool calls the turn-end gate is shown (the newest)."
  64)

(defn- parse-arguments
  "A tool call's arguments as a map: the wire carries a JSON string, which is
   kept whole under :raw when it is not a plain map (no JSON reader here: this
   kernel runs under babashka without one)."
  [args]
  (cond (map? args)    args
        (string? args) {:raw args}
        :else          {}))

(defn record-calls
  "`calls` with `response`'s tool calls appended as {:name :input}, keeping
   the newest `max-recorded-calls`. Pure."
  [calls response]
  (let [new (for [c (:tool_calls response)
                  :let [f (:function c)]]
              {:name (str (:name f)) :input (parse-arguments (:arguments f))})]
    (if (seq new)
      (vec (take-last max-recorded-calls (into calls new)))
      calls)))

(defn turn-end-notice
  "The reminder `gate` answers for the ending `turn`
   ({:final-text :tool-calls :prompt}), or nil. `gate` is a
   (fn [turn] -> string|nil), the guard seam a host injects. Total: a gate
   that throws or answers a non-string is no reminder."
  [gate turn]
  (try
    (let [t (gate turn)]
      (when (and (string? t) (not (str/blank? t))) t))
    (catch #?(:clj Throwable :default :default) _ nil)))

;; =============================================================================
;; Pure step
;; =============================================================================

(defn step
  "One pure step: derive Event from response via the strategy multimethod,
   then transition state. Returns Result<AgentState>."
  [state response]
  (s/transition state (strategy/response->event state response)))

(defn advance-turn
  "Advance to the next turn via the strategy hook. Returns Result<AgentState>."
  [state]
  (s/transition state (strategy/next-turn-event state)))

;; =============================================================================
;; Driver
;; =============================================================================

(defn- enter-executing
  "Move :idle -> :spawning -> :executing on turn 0 with the given strategy."
  [strategy-kw]
  (-> (s/agent-state :executing {:turn 0 :strategy strategy-kw})))

(defn- completed-result
  "The final text for a :completed outcome. The state FSM does not thread the
   terminal text into `(:result state)` (text-response is a nullary Event), so
   the driver's `last-content` (the most recent assistant text) is the source
   of truth; fall back to the state result only when content is absent."
  [state last-content]
  (or (not-empty last-content)
      (not-empty (str (:result state)))
      ""))

(defn- exit-outcome
  "Map a terminal AgentState to a LoopOutcome ADT.
   `turns` and `tool-calls-made` are accumulated by the driver.
   `last-content` is the most recent assistant text response (final answer).
   `wrapped?` marks that the last text came from a wrap-up turn after the
   budget ran out: it is kept as the result, with the [MAX_TURNS] marker
   appended, because a truncation is never reported as a completion."
  ([state turns tool-calls last-content]
   (exit-outcome state turns tool-calls last-content false))
  ([state turns tool-calls last-content wrapped?]
   (let [base {:turns           turns
               :tool-calls-made tool-calls
               :kg-path         ""}]
     (adt-case s/AgentState state
       :done   (case (:exit-code state)
                 :completed      (outcomes/loop-outcome
                                   :outcome/completed
                                   (assoc base :result (completed-result state last-content)))
                 :aborted        (outcomes/loop-outcome
                                   :outcome/aborted base)
                 :max-turns      (outcomes/loop-outcome
                                   :outcome/max-turns
                                   (assoc base :result (if (and wrapped? (not-empty last-content))
                                                         (str last-content "\n\n[MAX_TURNS]")
                                                         "[MAX_TURNS]")))
                 :constraint-hit (outcomes/loop-outcome
                                   :outcome/constraint-hit
                                   (assoc base
                                          :constraint (get-in state [:result :constraint] :unknown)
                                          :detail     (or (:result state) {})))
                 (outcomes/loop-outcome :outcome/completed
                                        (assoc base :result (completed-result state last-content))))
       :error  (outcomes/loop-outcome :outcome/error
                                      (assoc base :result (pr-str (:err state))))
       :idle           (outcomes/loop-outcome :outcome/error
                                              (assoc base :result "[INVALID_TERMINAL: idle]"))
       :spawning       (outcomes/loop-outcome :outcome/error
                                              (assoc base :result "[INVALID_TERMINAL: spawning]"))
       :executing      (outcomes/loop-outcome :outcome/error
                                              (assoc base :result "[INVALID_TERMINAL: executing]"))
       :awaiting-peers (outcomes/loop-outcome :outcome/error
                                              (assoc base :result "[INVALID_TERMINAL: awaiting-peers]"))
       :merging        (outcomes/loop-outcome :outcome/error
                                              (assoc base :result "[INVALID_TERMINAL: merging]"))))))

(defn- max-turns-exit
  "The :outcome/max-turns exit: mark the turns used on the budget, drive the
   FSM through :event/max-turns, project the terminal state."
  [budget* state turns tool-calls last-content wrapped?]
  (swap! budget* budget/mark-used turns)
  (let [hit (s/transition state (s/event :event/max-turns))]
    (if (r/ok? hit)
      (exit-outcome (:ok hit) turns tool-calls last-content wrapped?)
      (exit-outcome (s/agent-state :error {:err {:reason :max-turns-illegal}})
                    turns tool-calls last-content wrapped?))))

(defn- repeat-break-exit
  "The :outcome/repeat-break exit: the model repeated one failing call
   `streak` times, which reached the run's threshold. Marks the turns used."
  [budget* streak turns tool-calls]
  (swap! budget* budget/mark-used turns)
  (outcomes/loop-outcome :outcome/repeat-break
                         {:result          (rb/result-text streak)
                          :turns           turns
                          :tool-calls-made tool-calls
                          :kg-path         ""}))

(defn- empty-reply-exit
  "The :outcome/empty-reply exit: the model answered with nothing more times
   in a row than its nudged retries allow. Marks the turns used."
  [budget* tally turns tool-calls]
  (swap! budget* budget/mark-used turns)
  (outcomes/loop-outcome :outcome/empty-reply
                         {:result          (er/result-text tally)
                          :turns           turns
                          :tool-calls-made tool-calls
                          :kg-path         ""}))

(defn- truncated-exit
  "The :outcome/truncated exit: the model's replies were cut at the output
   limit more times in a row than `er/truncation-retries` continuations
   allow. A limit, not a failure: the history holds every turn, so a resume
   continues it. Marks the turns used."
  [budget* tally turns tool-calls]
  (swap! budget* budget/mark-used turns)
  (outcomes/loop-outcome :outcome/truncated
                         {:result          (er/truncated-result-text tally)
                          :turns           turns
                          :tool-calls-made tool-calls
                          :kg-path         ""}))

(defn- time-budget-exit
  "The :outcome/time-budget exit: the run's wall-clock budget ran out and its
   wrap-up turn has answered. The wrap-up text is the result, with the
   [TIME_BUDGET] marker appended. Marks the turns used."
  [budget* ms turns tool-calls last-content]
  (swap! budget* budget/mark-used turns)
  (outcomes/loop-outcome :outcome/time-budget
                         {:result          (tb/result-text last-content ms)
                          :turns           turns
                          :tool-calls-made tool-calls
                          :kg-path         ""}))

(defn- context-budget-exit
  "End at the call boundary after the provider's one context report (if it fit)."
  [budget* turns tool-calls content]
  (swap! budget* budget/mark-used turns)
  (outcomes/loop-outcome :outcome/context-budget
                         {:result (str content "\n[CONTEXT_BUDGET]")
                          :turns turns :tool-calls-made tool-calls :kg-path ""}))

#?(:bb nil :clj (m/=> context-budget-exit [:=> [:cat :any :int :int :string] :map]))

(defn- wrapping-up?
  "A terminal report was requested by the kernel or by the context guard.
   :context/final? is said by the provider adapter; whatever else rides on it,
   the call is the wrap-up, never a tool turn."
  [final? response]
  (boolean (or final? (:context/final? response))))

#?(:bb nil :clj (m/=> wrapping-up? [:=> [:cat :boolean :map] :boolean]))

(defn- final-exit!
  "Finalize one wrap-up call with the lease that actually ended the run."
  [budget* state response {:keys [turns tool-calls content time-up?]}]
  (cond
    (:context/final? response)
    (context-budget-exit budget* (if (:context/request-sent? response) (inc turns) turns)
                         tool-calls content)
    time-up?
    (time-budget-exit budget* (:time/granted-ms (:time @budget*)) (inc turns) tool-calls content)
    :else
    (max-turns-exit budget* state (inc turns) tool-calls content true)))

#?(:bb nil :clj (m/=> final-exit! [:=> [:cat :any :map :map :map] :map]))

(defn- park-exit
  "The :outcome/parked exit: the model called the park tool in the turn just
   finished, so the run ends here, with no further LLM call, waiting for the
   awaiter `awaiter-id` names. The turn's tool results are already in the
   history a chat-point recorder holds, so the run resumes at its tip. Marks
   the turns used."
  [budget* awaiter-id turns tool-calls]
  (swap! budget* budget/mark-used turns)
  (outcomes/loop-outcome :outcome/parked
                         {:result          (str "[PARKED] awaiting " awaiter-id)
                          :turns           turns
                          :tool-calls-made tool-calls
                          :kg-path         ""
                          :awaiter-id      (str awaiter-id)}))

(defn- announce-cut!
  "Call ON-TRUNCATION (when given) for the first of a run of cut replies."
  [on-truncation tally turn]
  (when (and on-truncation (er/first-truncation? tally))
    (on-truncation tally turn)))

(defn- run-vitals
  "The run's vitals now, from its log VLOG*, by the thresholds of BUDGET*."
  [budget* vlog*]
  (let [b @budget*]
    (vitals/read-vitals @vlog* (budget/vitals-window b) (:vitals-thresholds b))))

(defn- start-lease!
  "Publish the run's vitals on BUDGET* and start its clock when the run has a
   wall-clock budget (OPTS :time-budget-ms, bounded by :time-ceiling-ms)."
  [budget* vlog* clock opts]
  (swap! budget* assoc :vitals-fn #(run-vitals budget* vlog*))
  (boundary/start-clock! budget* clock opts))

(defn- announce-drained!
  "Call ON-MESSAGE-DRAINED (when given) once per message in MSGS, the
   messages the inbox just drained into a request; a throw there is
   swallowed, never raised into the kernel. Answers MSGS."
  [on-message-drained msgs]
  (when on-message-drained
    (doseq [m msgs]
      (try (on-message-drained m)
           (catch #?(:clj Throwable :default :default) _ nil))))
  msgs)

(defn- call-state
  "What the llm-fn is handed for one call: `state` with the task, the notices
   due, whether it is the final call and the output boost, and, for a run with a
   wall-clock budget, :time/lapsed-fn, which answers whether that budget has run
   out by now, so a call that waits long starts no new try past it. The final
   call gets none: it is made because the budget is out, and it is the report."
  [state {:keys [task notices final? boost budget* clock]}]
  (cond-> (assoc state :task task)
    (seq notices) (assoc :budget/notices notices)
    final?        (assoc :budget/final? true)
    (pos? boost)  (assoc :llm/output-boost boost)
    (and (:time @budget*) (not final?))
    (assoc :time/lapsed-fn #(tb/lapsed? (:time @budget*) (clock)))))

(defn- unfinished-notices
  "What the next call is told after a `response` that finished nothing, or nil
   when it did something. A reply cut at the output-token limit is continued, an
   empty one nudged. A call that fell silent as the run's clock ran out never
   told the model its `notices`, so the next call carries them."
  [response notices]
  (cond
    (tb/ended-call? response) notices
    (er/truncated? response)  [(er/continuation)]
    (er/empty-reply? response) [(er/nudge)]))

(defn run-bb-ling
  "Drive a headless agentic loop under bb-runtime.

   opts:
     :task        task description string (required)
     :llm-fn      (fn [ctx state] response-map), REQUIRED.
                  response-map shape: {:tool_calls [...] | :error ... | :content \"...\"}
     :max-turns   initial turn grant (default 80); ignored when :budget is given
     :budget      atom holding a hive-agent.loop.budget TurnBudget. The kernel
                  reads the grant from it on EVERY iteration, so a grant that
                  lands mid-run (the request_turns tool, constrain!, a judge)
                  takes effect on the next turn. Absent: a private budget is
                  built from :max-turns with the :policy judge and no wrap-up,
                  which is the pre-lease behaviour exactly.
     :strategy    strategy keyword (default :bb-headless)
     :ctx         opaque context map passed to llm-fn
     :start-turn  turns already spent in the conversation this run continues
                  (default 0). A resumed or branched run (hive-agent.loop.
                  chat-point) counts on from its parent's cut, so turn numbers
                  stay monotonic across the lineage. A private budget is
                  shifted by it, so the grant is a fresh lease from there.
     :repeat-break identical failing tool calls in a row (same tools, same
                  arguments, same error; see hive-agent.loop.repeat-break) that
                  end the run as :outcome/repeat-break (default
                  `repeat-break/default-threshold`; 0 disables the guard).
     :empty-reply-retries
                  nudged retries an empty reply gets (no text, no tool calls;
                  see hive-agent.loop.empty-reply) before the run ends as
                  :outcome/empty-reply (default `empty-reply/default-retries`;
                  0 ends it on the first empty reply).
     :on-truncation (fn [tally turn]) called once, on the FIRST reply of a run
                  of replies cut at the output limit, so the boundary can
                  announce it; past `empty-reply/truncation-retries` the run
                  ends as :outcome/truncated, resumable.
     :inbox       a hive-agent.loop.inbox read at every turn boundary: queued
                  messages (a coordinator nudge) are injected as user
                  messages on the next call, and a run that would complete
                  with messages waiting goes on to answer them. The inbox
                  closes, atomically, when the run completes.
     :on-message-drained
                  optional (fn [msg]) per message the inbox drained into a
                  request, to announce :loop/message-delivered (announce-drained!).
     :time-budget-ms
                  optional wall-clock budget for the run, in milliseconds,
                  counted from the kernel's start (hive-agent.loop.time-budget).
                  nil, 0 or negative: no limit, the run is unchanged.
     :time-ceiling-ms
                  optional bound on the whole run, grants and waits included.
     :clock       0-arity fn answering milliseconds (default
                  `time-budget/steady-clock`); tests inject a fake one.
     :turn-end-gate
                  optional (fn [{:final-text :tool-calls :prompt}] -> text|nil),
                  asked when the run would complete. A text is a reminder
                  (the host guard's :stop verdict, e.g. \"raise a hivemind ask
                  instead of ending on a question\"): the run goes on ONE more
                  time with it as a user message. Asked at most once per run.

   A wall-clock budget is checked at every turn boundary, never mid-turn.
   Once its deadline has passed the kernel makes ONE more call, tool-less
   (:budget/final? true), carrying the time-budget wrap-up notice; its text
   is the result and the run ends as :outcome/time-budget. The deadline is
   the :time lease on the budget, read at every boundary, so minutes a
   supervisor grants take effect at once; the model is told once at 80% and at
   95% of a grant that its time runs low, and a run whose plea is open at its
   deadline waits for the answer (`out-of-time!`). A call that was silent as
   the clock ran out does not end the run: the wrap-up call follows it.

   A plea (hive-agent.loop.budget.plead) is answered while the run works. Its
   answer reaches the model at the next boundary; one that ends the run (a
   kill, a respawn, an escalation) makes the next call the final one. A run
   that ends takes its open plea back.

   An empty reply is never a completion. It spends its turn, the model is
   told so on its next call (a nudge, like a budget notice), and only a reply
   that says or does something moves the run on. A text-only reply is still
   the normal way a run completes.

   Exhaustion is a DECISION, not a wall. When the turns used reach the grant
   the kernel asks the budget's judge (:source :exhausted). Granted: the loop
   goes on and the model is told on its next call (state :budget/notices).
   Denied with :wrap-up? on: ONE more call carrying the wrap-up notice and
   :budget/final? true (the provider adapter runs no tools for it); its text
   is the result. Either way a run that ran out ends as :outcome/max-turns,
   since a truncation is never reported as a completion.

   Before that, the kernel hands the model a LOW-WATER notice once per grant
   (`budget/should-warn?`), while there are still turns to act on it. Without
   it `request_turns` cannot fire in the case it exists for: its description
   tells the model to ask once it can see it needs more than it has left, and
   nothing else ever tells it what it has left. An extension re-arms the
   notice, so each lease is announced once.

   An escalation verdict buys one tool-less handover turn and then ends the
   run, since this kernel cannot swap the `llm-fn` it was given. The budget's
   :escalate-to names the model the work continues on.

   The repeat-break streak is carried as `repeat-break/step` over each
   response, the incremental form of the fold `repeat-break/streak`, so a
   boundary that holds the turn history reaches the same streak.

   The driver threads a monotonic `:turn` counter into the state passed
   to `llm-fn` (current turn = `(inc (:turn state))`), so downstream
   consumers (transcript stamping, lifecycle events) never see a frozen
   turn=1.

   Returns LoopOutcome ADT (use outcomes/outcome->result-map for legacy shape)."
  [{:keys [task llm-fn max-turns strategy ctx budget start-turn repeat-break
           empty-reply-retries on-truncation inbox clock park turn-end-gate on-message-drained]
    :or   {strategy :bb-headless ctx {} start-turn 0
           repeat-break rb/default-threshold} :as opts}]
  (when-not (string? task)  (throw (ex-info "task must be a string" {:task task})))
  (when-not (ifn? llm-fn)   (throw (ex-info "llm-fn is required"   {})))
  (let [start-turn (long start-turn)
        er-retries (er/retries empty-reply-retries)
        clock      (or clock tb/steady-clock)
        ;; Set once the deadline has passed and the wrap-up call is armed, so
        ;; the final call's answer ends the run as :outcome/time-budget.
        time-up*   (volatile! false)
        budget*    (or budget
                       (atom (budget/continue-from
                              (budget/initial {:max-turns max-turns :wrap-up? false})
                              start-turn)))
        ;; What the run did, turn by turn, for the :vitals judge. Bounded
        ;; (vitals/max-log), so a long run holds a fixed few hundred records.
        vlog*      (volatile! vitals/empty-log)
        ;; Every tool call of the run, for the turn-end gate (bounded), and
        ;; whether the gate has already sent its one reminder.
        calls*     (volatile! [])
        gated*     (volatile! false)]
    (start-lease! budget* vlog* clock opts)
    (try
     (loop [state        (assoc (enter-executing strategy) :turn start-turn)
           turns        start-turn
           tool-calls   0
           last-content ""
           notices      []     ; messages the model sees on its next call
           final?       false  ; this call is the wrap-up: no tools, then exit
           streak       rb/empty-streak
           empties      er/empty-tally]
      (swap! budget* budget/mark-used turns)
      (cond
        (s/terminal? state)
        (exit-outcome state turns tool-calls last-content)

        ;; The wall-clock budget ran out: one tool-less wrap-up call, then
        ;; the run ends as :outcome/time-budget. Checked before the turn
        ;; budget, so a run out of both reports the clock, which no judge
        ;; can extend; only the answer to a plea for minutes can.
        (and (not final?) (tb/lapsed? (:time @budget*) (clock)))
        (if (out-of-time! budget* clock)
          (do (vreset! time-up* true)
              (recur state turns tool-calls last-content
                     (conj (into notices (plea/answer-notices! budget*)) (budget/notice tb/wrap-up-notice))
                     true streak empties))
          (recur state turns tool-calls last-content notices false streak empties))

        ;; A supervisor ended the run in answer to a plea (kill, respawn,
        ;; escalate): the next call is the report or the handover.
        (and (not final?) (told-to-end! budget* clock))
        (recur state turns tool-calls last-content
               (into notices (plea/answer-notices! budget*)) true streak empties)

        (and (not final?) (budget/exhausted? @budget* turns))
        ;; An escalation's turns belong to the SUCCESSOR, since this kernel
        ;; cannot swap its own llm-fn: one tool-less handover turn, then exit;
        ;; :escalate-to on the budget summary tells the spawner which model
        ;; continues from it.
        (if-let [told (out-of-turns! budget* clock {:turn         turns
                                                    :last-content last-content
                                                    :vitals       (run-vitals budget* vlog*)})]
          (recur state turns tool-calls last-content
                 (into notices (:notices told)) (:final? told) streak empties)
          (max-turns-exit budget* state turns tool-calls last-content false))

        :else
        (let [notices    (->> (into (if final? notices (into notices (plea/answer-notices! budget*)))
                                    (announce-drained! on-message-drained (inbox/drain! inbox)))
                              (with-low-notices {:budget* budget* :turns turns :clock clock :final? final?}))
              response   (llm-fn ctx (call-state state {:task task :notices notices :final? final?
                                                        :boost (er/output-boost empties)
                                                        :budget* budget* :clock clock}))
              empty?     (er/empty-reply? response)
              cut?       (and (not final?) (er/truncated? response))
              content    (if (and (string? (:content response)) (not empty?) (not cut?))
                           (:content response)
                           last-content)
              empties    (er/step empties response)
              unfinished (unfinished-notices response notices)]
          (cond
            ;; The model called the park tool this turn: its results are in
            ;; the history already, so the run ends here, before any further
            ;; call, and resumes at its tip when the awaited event arrives.
            (some? (some-> park deref :awaiter-id))
            (park-exit budget* (:awaiter-id @park) (inc turns) (+ tool-calls (count (:tool_calls response))))

            ;; Every lease's wrap-up answer is its report, never a completion.
            (wrapping-up? final? response)
            (final-exit! budget* state response {:turns turns :tool-calls tool-calls
                                                 :content content :time-up? @time-up*})

            ;; A reply cut at the output-token limit is not empty and not a
            ;; completion: the model was still working. Continue the turn,
            ;; tell it to split large writes, and let the next call ask for
            ;; a larger max_tokens (:llm/output-boost). Bounded, so a model
            ;; that can never finish still ends.
            (and cut? (er/truncation-exhausted? empties))
            (truncated-exit budget* empties (inc turns) tool-calls)

            ;; An empty reply did no work: never step it into a completion.
            ;; Spend its turn, nudge, ask again, until the retries run out.
            (and empty? (er/exhausted? er-retries empties))
            (empty-reply-exit budget* empties (inc turns) tool-calls)

            ;; Nothing was finished: say so (`unfinished-notices`) and go on. The
            ;; FIRST cut of a run of them is announced once, through the caller's
            ;; :on-truncation port (the effect lives at the boundary).
            (some? unfinished)
            (do (announce-cut! on-truncation empties (inc turns))
                (recur (assoc state :turn (inc turns))
                       (inc turns) tool-calls last-content unfinished false
                       rb/empty-streak empties))

            :else
            (let [stepped (step state response)]
              (if (r/err? stepped)
                (exit-outcome (s/agent-state :error {:err stepped}) turns tool-calls last-content)
                (let [next-state (:ok stepped)
                      tool-bump  (if (seq (:tool_calls response)) 1 0)
                      streak     (rb/step streak response)
                      _          (vswap! vlog* vitals/step response)
                      _          (vswap! calls* record-calls response)
                      gate-text  (when (and turn-end-gate (not @gated*)
                                            (s/terminal? next-state)
                                            (= :completed (:exit-code next-state)))
                                   (turn-end-notice turn-end-gate
                                                    {:final-text content
                                                     :tool-calls @calls*
                                                     :prompt     task}))]
                  (cond
                    ;; The turn-end gate (a guard reading the final text) has a
                    ;; reminder: the run goes on ONCE with it as the next user
                    ;; message, so the model can act on it (raise an ask, park)
                    ;; instead of ending. Never twice: the second completion
                    ;; ends the run whatever the gate says.
                    gate-text
                    (do (vreset! gated* true)
                        (recur (assoc state :turn (inc turns))
                               (inc turns) (+ tool-calls tool-bump) content
                               [(budget/notice gate-text)] false streak empties))

                    ;; A message that reached the inbox while this turn ran is
                    ;; answered before the run may complete: the run goes on
                    ;; from the state it was in, the message on its next call.
                    ;; Otherwise the inbox closes in the same step, so nothing
                    ;; is accepted into a run that stopped reading.
                    (and (s/terminal? next-state)
                         (= :completed (:exit-code next-state))
                         (some? inbox))
                    (if-let [queued (not-empty (announce-drained! on-message-drained
                                                                  (inbox/drain-or-close! inbox)))]
                      (recur (assoc state :turn (inc turns))
                             (inc turns) (+ tool-calls tool-bump) content queued false
                             streak empties)
                      (exit-outcome next-state (inc turns) (+ tool-calls tool-bump) content))

                    (s/terminal? next-state)
                    (exit-outcome next-state (inc turns) (+ tool-calls tool-bump) content)

                    (rb/tripped? repeat-break streak)
                    (repeat-break-exit budget* streak (inc turns) (+ tool-calls tool-bump))

                    ;; Same-turn continuation when staying in :executing on tool-response.
                    ;; Thread the iteration count as :turn so the next llm-fn call
                    ;; sees an advanced counter (EPOCH-T7: no more turn=1 stamping).
                    :else
                    (recur (assoc next-state :turn (inc turns))
                           (inc turns) (+ tool-calls tool-bump) content [] false
                           streak empties)))))))))
     (finally (plea/withdraw! budget*)))))
