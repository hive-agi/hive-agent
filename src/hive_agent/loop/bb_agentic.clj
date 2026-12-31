;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.bb-agentic
  "IAgenticLoop wrapper around hive-agent.loop.bb-ling/run-bb-ling.

   JVM-only: pulls in hive-contracts.agent.ports (IAgenticLoop) and
   hive-contracts.agent.session-state (AgentSessionState ADT). The kernel itself
   (`bb-ling/run-bb-ling`) is bb-runtime-clean — this file is the JVM
   adapter that lets the bb kernel participate in the headless registry.

   Stratification (CPPB):
     L0  data         : TurnEvent, LlmFnSource ADTs (closed sum types)
     L1  calculations : classify-response, render-progress,
                        outcome->session-kw, run-exit, error-detail,
                        abort-result, crash-result, stalled?,
                        enrich-result, kernel-opts, exit-prelude
     L2  boundary     : safe-shout, chat-step!, run-kernel!, emit-exit!,
                        finish-run!, watch-stall! (recording, metering and
                        per-turn shouts live in bb-agentic.telemetry)
     L3  orchestration: wrap-llm-fn, run-future, IAgenticLoop reify

   Exit guarantee: a run ends through `finish-run!` exactly once, whoever
   gets there first (the kernel's return, a crash outside it, abort!), so
   the result promise is always delivered and the exit shout fires once.
   Which shout it is (:completed :truncated :error :context-death
   :aborted) is decided by hive-agent.loop.exit-signal, the vocabulary the
   headless adapter's completion shout shares.

   Each function lives at one stratum. The reify is a thin glue layer."
  (:require [hive-agent.loop.bb-ling          :as bb-ling]
            [hive-agent.loop.bb-provider      :as bb-provider]
            [hive-agent.cost                  :as cost]
            [hive-agent.loop.exit-signal      :as xs]
            [hive-agent.llm.errors            :as llm-errors]
            [hive-agent.loop.outcomes         :as outcomes]
            [hive-agent.loop.events.bridge    :as loop-events]
            [hive-contracts.agent.ports      :as agentic]
            [hive-contracts.agent.session-state     :as ss]
            [hive-dsl.adt                     :as adt :refer [defadt adt-case]]
            [hive-dsl.result                  :as r]
            [malli.core                       :as m]
            [taoensso.timbre                  :as log]
            [clojure.string :as str]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.llm-judge]
            [hive-agent.loop.budget.hivemind-judge]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.budget.ask-port :as ask-port]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.loop.empty-reply :as er]
            [hive-agent.swarm.reap-effect :as reap-effect]
            [hive-agent.llm.request-fsm :as request-fsm]
            [hive-agent.loop.result-snapshot :as snapshot]
            [hive-agent.sandbox.registry :as sandbox-registry]
            [hive-agent.compress.observations :as observations]
            [hive-agent.compress.arrival :as arrival]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.heavy-wait :as heavy-wait]
            [hive-agent.loop.wait-clock :as wait-clock]
            [hive-agent.loop.hard-limit :as hard-limit]
            [hive-agent.loop.handover :as handover]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.llm.rate-limit-wait :as rate-limit-wait]
            [hive-agent.loop.stall-probe :as stall-probe]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.nats-inbox :as nats-inbox]
            [hive-agent.swarm.run-facts :as run-facts]
            [hive-agent.loop.task-label :as task-label-ns]
            [hive-agent.loop.chat-point.explicit :as cp-explicit]
            [hive-agent.swarm.owned-sessions-effect :as owned-effect]
            [hive-agent.loop.park-owner :as park-owner]
            [hive-agent.loop.rate-limit-park :as rl-park]
            [hive-agent.context.core :as context]
            [hive-agent.loop.wave-wait :as wave-wait]
            [hive-agent.loop.bb-agentic.telemetry :as telemetry]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.run-bounds :as run-bounds]
            [hive-agent.loop.run-context :as run-context]))

;; =============================================================================
;; L0 — Data: closed sum types (no behavior, no I/O)
;; =============================================================================

(defadt TurnEvent
  "Closed classification of one LLM-response turn outcome. :turn/empty is a
   reply with no text and no tool calls (hive-agent.loop.empty-reply)."
  :turn/error
  :turn/tool-call
  :turn/text
  :turn/empty
  :turn/truncated)

(defadt LlmFnSource
  "Closed source for the kernel's :llm-fn — the three valid origins."
  :llm-fn/explicit
  :llm-fn/provider
  :llm-fn/stub)

;; =============================================================================
;; L1 — Pure calculations
;; =============================================================================

(defn classify-response
  "Project an LLM response map into a TurnEvent ADT value. Pure."
  [response]
  (cond
    (some? (:error response))    (turn-event :turn/error)
    (seq   (:tool_calls response)) (turn-event :turn/tool-call)
    (er/truncated? response)     (turn-event :turn/truncated)
    (er/empty-reply? response)   (turn-event :turn/empty)
    :else                        (turn-event :turn/text)))

(defn render-progress
  "Render a turn's TurnEvent into a piggyback-friendly :message string. Pure."
  [event response turn-no]
  (adt-case TurnEvent event
    :turn/error
    (str "bb-ling turn " turn-no " — error: " (pr-str (:error response)))

    :turn/tool-call
    (str "bb-ling turn " turn-no " — tool_calls="
         (mapv #(get-in % [:function :name] (:name %))
               (:tool_calls response)))

    :turn/text
    (str "bb-ling turn " turn-no " — text response")

    :turn/empty
    (str "bb-ling turn " turn-no " — empty reply (no text, no tool calls)")

    :turn/truncated
    (str "bb-ling turn " turn-no " — reply cut at the output-token limit"
         (when-let [n (get-in response [:usage :completion_tokens])]
           (str " (" n " output tokens)"))
         "; continuing with a larger budget")))

(defn- truncate-str
  [s n]
  (let [s (str s)]
    (if (<= (count s) n) s (str (subs s 0 n) "…"))))

(def task-label-max
  "Longest task label a shout carries."
  160)

(defn task-label
  "The short form of `task` that hivemind shouts carry: the line that names
   the work (hive-agent.loop.task-label, so a brief opening with standing
   rules is not labelled by them), at most task-label-max characters (an
   ellipsis marks a cut). Pure.
   The full task goes to the transcript store and the session-started event."
  [task]
  (task-label-ns/label task task-label-max))

(defn render-exchange
  "Render the turn's request/response exchange for verbose shouts. Pure."
  [request response turn-no]
  (str "bb-ling turn " turn-no " — exchange\n"
       ">> " (truncate-str (pr-str (last (:messages request))) 1500) "\n"
       "<< " (truncate-str (pr-str (select-keys response [:content :tool_calls :error])) 1500)))

(def outcome->session
  "Total map from a LoopOutcome variant to the next AgentSessionState variant.

   Its domain is asserted equal to `(adt/type-variants :LoopOutcome)` by
   bb-agentic-pure-test/outcome-mapping-is-total, so adding a variant to the
   ADT fails the suite until someone decides how that outcome ends a session."
  {:outcome/completed       :session/done
   :outcome/aborted         :session/aborted
   :outcome/error           :session/errored
   :outcome/max-turns       :session/done
   :outcome/constraint-hit  :session/done
   :outcome/repeat-break    :session/done
   :outcome/empty-reply     :session/errored
   :outcome/time-budget     :session/done
   :outcome/context-budget  :session/done
   ;; Cut at the output limit too often: a limit, not a failure; resumable.
   :outcome/truncated       :session/done
   ;; A parked run chose to wait: it is finished as a run (a message does not
   ;; restart it; a resume continues it), never an error.
   :outcome/parked          :session/done})

(defn outcome->session-kw
  "Map a LoopOutcome variant to the next AgentSessionState variant kw. Pure.

   An unmapped variant resolves to :session/errored, never :session/done — a
   run whose ending we cannot name has not been shown to have succeeded."
  [outcome-variant]
  (or (get outcome->session outcome-variant)
      (do (log/warn "bb-agentic: unmapped LoopOutcome variant" outcome-variant
                    "— reporting :session/errored")
          :session/errored)))

(defn shout-scope
  "The routing keys every shout of this run carries, read off its config:
   exit-signal/routing-keys (:run-id :parent-id :project-id :task-id
   :kanban-task-id), nil values dropped. The terminal shout the headless
   adapter makes for the same run carries the same keys, so whichever of the
   two sixth-sense keeps names the task. hive-mcp's shout path honours an
   explicit :parent-id / :project-id over its own slave lookup. Pure."
  [config]
  (xs/routing-scope config))

(defn run-exit
  "The LingExit of a finished run (hive-agent.loop.exit-signal): why it
   stopped, read off the result map's discriminators, plus its failure
   detail (text, type, and the error map it died on as :cause) and the
   run's routing scope. Pure."
  [enriched scope]
  (merge (xs/routing-scope scope)
         (cond-> {:termination (xs/result->termination enriched)}
           (:error/type enriched)    (assoc :error/type (:error/type enriched))
           (:error-message enriched) (assoc :error (:error-message enriched))
           (:error-cause enriched)   (assoc :cause (:error-cause enriched))
           (:killed-by enriched)     (assoc :killed-by (:killed-by enriched))
           (:awaiter-id enriched)    (assoc :awaiter-id (:awaiter-id enriched)))))

(defn- repeat-break-prelude
  "The :blocked signal that precedes a repeat-break exit: which tool the
   model repeated and how many times, rebuilt as the fold
   `repeat-break/streak` over the run's turn history. Pure."
  [state]
  (let [streak (rb/streak (map :response (:transcript state)))]
    {:event-type :blocked
     :data       (assoc (rb/blocked-data streak)
                        :message (str "bb-ling blocked — " (rb/result-text streak)))}))

(def exit-preludes
  "Termination -> (fn [state] {:event-type :data}): the ONE non-terminal
   signal a run ending that way shouts just before its terminal shout, so
   the coordinator hears what stuck it, not only that it stopped. A
   termination with a story to tell registers here."
  {:repeat-break repeat-break-prelude})

(defn exit-prelude
  "The non-terminal signal that precedes `termination`'s terminal shout,
   given the run's state, or nil when the termination registers none. Pure."
  [termination state]
  (when-let [prelude (get exit-preludes termination)]
    (prelude state)))

(defn- error-text
  "The words of a failure: the provider's message and body when the last
   error carried them, else the outcome's own result text."
  [last-error outcome-result]
  (or (not-empty (str/join " — " (filter #(and (string? %) (not (str/blank? %)))
                                         [(:message last-error) (:body last-error)])))
      (not-empty (str outcome-result))))

(defn error-detail
  "Name an error exit: {:error-message <short text> :error/type <kw>?}.
   `last-error` is the error map the run died on (a provider Err detail, a
   thrown step), `outcome-result` the outcome's result text. The type is the
   one the provider stamped, else hive-agent.llm.errors' classification of
   the status/body/text; :unknown is left out. Pure."
  [last-error outcome-result]
  (let [le    (when (map? last-error) last-error)
        text  (error-text le outcome-result)
        etype (or (xs/known-error-type (:error/type le))
                  (xs/known-error-type
                   (:error/type (llm-errors/classify-error
                                 {:status  (:status le)
                                  :body    (when (string? (:body le)) (:body le))
                                  :message text}))))]
    (cond-> {:error-message (or (xs/short-error text) "bb-ling run failed")}
      etype (assoc :error/type etype))))

(def terminal-rails
  "Recovery rails (hive-agent.llm.resilience) on which a failed LLM call
   cannot succeed by asking again: the run ends at once, as an :error that
   names the cause. Register a rail here."
  #{:permanent :malformed :auth})

(defn terminal-call-failure?
  "True when `response` is an LLM call that failed on a terminal-rails
   rail, or on any rail whose retry budget the railway already spent
   (:recovery/exhausted true): asking again cannot help. Pure."
  [response]
  (let [e (:error response)]
    (and (map? e)
         (or (contains? terminal-rails (:recovery/rail e))
             (true? (:recovery/exhausted e))))))

(defn call-failure-result
  "The result of a run ended by an LLM call that failed on a terminal rail:
   an :outcome/error carrying the counts reached, the words and type of the
   failure, and the error map itself as :error-cause. Pure."
  [err state]
  (merge {:result          (pr-str err)
          :turns           (or (:turns state) 0)
          :tool-calls-made (or (:tool-calls state) 0)
          :kg-path         ""
          :error           true
          :outcome-variant :outcome/error
          :error-cause     err}
         (error-detail err nil)))

(defn enrich-result
  "Project a kernel result-map + outcome variant into the IAgenticLoop
   collect-response shape. Pure projection — single source of truth for
   the legacy/new-shape reconciliation."
  [outcome result-map]
  (let [variant (:adt/variant outcome)]
    (assoc result-map
           :outcome-variant variant
           :turns           (or (:turns result-map) 0)
           :tool-calls-made (or (:tool-calls-made result-map) 0))))

(def ^:private kernel-keys
  "Keys the bb-ling kernel actually consumes."
  [:task :llm-fn :max-turns :strategy :ctx :budget :start-turn :repeat-break
   :empty-reply-retries :on-truncation :inbox :time-budget-ms :time-ceiling-ms
   :clock :park
   :turn-end-gate :on-message-drained])

(defn resolve-turn-end-gate
  "The kernel's :turn-end-gate for a spawn: the config's own when it carries
   the key (nil there disables the gate), else the host guard seam at :stop
   (`guard-gate/turn-end-gate`), soft-resolved so this ns loads without it."
  [cfg]
  (if (contains? cfg :turn-end-gate)
    (:turn-end-gate cfg)
    (try (when-let [f (requiring-resolve 'hive-agent.tools.guard-gate/turn-end-gate)]
           (f {:agent-id (:agent-id cfg) :cwd (:cwd cfg)}))
         (catch Throwable _ nil))))

(defn kernel-opts
  "Project a config map down to the bb-ling kernel's accepted shape. Pure."
  [config]
  (select-keys config kernel-keys))

(defn budget-from-config
  "The TurnBudget a spawn starts with. `:turn-budget` on the config is the
   lease spec {:initial :hard-cap :max-extensions :judge :wrap-up? :judge-model
   :escalation-ladder}; a bare :max-turns is the pre-lease spelling of
   :initial. Pure.

   :model defaults to the config's, because it is the ladder's cursor: a
   budget that does not know which model it is on restarts the ladder from
   the bottom and escalates to a rung already in use. An explicit :model in
   the lease spec still wins.

   A spawn that continues a conversation (:start-turn, set from its chat
   point) gets the same lease shifted past the turns already spent
   (`budget/continue-from`): the grant is fresh, the counter is not."
  [cfg]
  (let [tb (or (:turn-budget cfg) {})]
    (budget/continue-from
     (budget/initial (merge {:model (:model cfg)}
                            (dissoc tb :initial)
                            {:max-turns (or (:initial tb) (:max-turns cfg))}))
     (long (or (:start-turn cfg) 0)))))

;; =============================================================================
;; L2 — Boundary effects
;; =============================================================================

(defn empty-resume-run
  "The recorded Run a `resume` names when it exists but holds no message at
   all (and no parent to inherit one from), else nil. A resume of such a run
   has no chat point; `chat-point-setup` starts it from the run's task
   instead of throwing \"no chat point there\". A resume that names a point
   (`:at`) is never treated so: an explicit point stays strict. An unknown
   run stays an error. Soft-fails to nil."
  [store {:keys [run-id at]}]
  (try
    (when (and run-id (nil? at))
      (when-let [run (cp/get-run store run-id)]
        (when (and (nil? (:run/parent run))
                   (empty? (cp/run-messages store run-id)))
          run)))
    (catch Throwable _ nil)))

(defn- resume-seed
  "[empty-run seed] for a spawn that continues a run (:resume in CFG), else
   [nil nil]. A run that recorded no message (it died on its first call, 0
   turns) has no chat point to continue: it is returned as EMPTY-RUN and
   resuming it starts over from the task it recorded; any other resume is seeded from the store."
  [store resume lease]
  (when resume
    (let [empty-run (empty-resume-run store resume)]
      [empty-run
       (when-not empty-run
         (cp/seed store (assoc resume :turns lease)))])))

(defn chat-point-setup
  "The chat-point plan for a spawn, nil when it opted out (:chat-points?
   false). Reads the store when the spawn continues a run (:resume), so it
   is a boundary function, but it writes nothing: the run is recorded by
   `start!`, when the task is known.

   {:store :run-id :parent :seed-history :start-turn :recorder}

   A continued run's first own messages (the resume notice, a branch's new
   prompt) are part of the seeded history, and the recorder is told where
   the ancestors' messages end so it records exactly those and what follows.
   `:resume-task` is the task of a resumed run that never recorded a message."
  [cfg]
  (when-not (false? (:chat-points? cfg))
    (let [store   (or (:chat-point-store cfg)
                      ((requiring-resolve 'hive-agent.config/resolve-chat-point-store)))
          run-id  (or (:chat-run-id cfg) (cp/new-run-id))
          lease   (or (get-in cfg [:turn-budget :initial]) (:max-turns cfg)
                      budget/default-initial-turns)
          [empty-run seed] (resume-seed store (:resume cfg) lease)
          history (:history seed)]
      {:store        store
       :resume-task  (some-> empty-run :run/task not-empty)
       :run-id       run-id
       :parent       (:parent seed)
       :seed-history history
       :start-turn   (long (or (:turn seed) 0))
       :recorder     (cp/recorder store run-id
                                  {:base     (- (count history) (count (:pending seed)))
                                   :next-seq (or (:next-seq seed) 0)})})))

(defn run-meta
  "The chat.run/meta a started run records, from its merged config: agent,
   project and model always; :provider (who serves the model, which decides
   its window), :kanban-task-id (the card the run serves) and
   :parent-id (the coordinator that spawned it) only when the config has
   them, so a run without a card records exactly what it did before and an
   old run without the keys reads unchanged. Pure."
  [config]
  (cond-> {:agent-id   (:agent-id config)
           :project-id (:project-id config)
           :model      (:model config)}
    (some? (:provider config))       (assoc :provider (keyword (:provider config)))
    (some? (:kanban-task-id config)) (assoc :kanban-task-id (str (:kanban-task-id config)))
    (some? (:parent-id config))      (assoc :parent-id (str (:parent-id config)))))

(defn- bounded-run-meta
  "`run-meta` with what the run's ling may do, so a run that continues this one
   is held to it (hive-agent.loop.run-bounds)."
  [config]
  (run-bounds/with-bounds (run-meta config) (:agent-id config)))

(defn- record-run!
  "Record the run a chat-point plan names. Soft-fails: a store that cannot
   be written costs resumability, never the run."
  [{:keys [store run-id parent]} task meta]
  (try
    (cp/put-run! store (cond-> {:run/id   run-id
                                :run/task (str task)
                                :run/meta (assoc meta :created (System/currentTimeMillis))}
                         parent (assoc :run/parent parent)))
    (catch Throwable t
      (log/warn t "[bb-agentic] chat-point run not recorded" {:run-id run-id}))))

(defn chat-point-summary
  "What a finished run tells its caller about continuing it: the run, its
   parent, the point it ended at, and whether it is worth resuming (it did
   not complete). Soft-fails to the ids alone."
  [{:keys [store run-id parent]} outcome-variant]
  (let [tip (try (cp/tip store run-id) (catch Throwable _ nil))]
    (cond-> {:run-id     run-id
             :resumable? (and (some? tip)
                              (not (contains? #{:outcome/completed :outcome/context-budget}
                                              outcome-variant)))}
      parent (assoc :parent parent)
      tip    (assoc :tip tip))))

(defn- watch-budget!
  "Emit one :budget/extension-decided per decision recorded on the budget
   atom, whoever recorded it (the request_turns tool, the kernel at
   exhaustion, constrain!). The registered handler turns it into the
   hivemind line. Re-adding under the same key replaces the watch."
  [budget* agent-id]
  (add-watch budget* [::decisions agent-id]
    (fn [_ _ old new]
      (let [seen (count (:extensions old))
            now  (count (:extensions new))]
        (when (> now seen)
          (doseq [e (subvec (vec (:extensions new)) seen)]
            (try
              (loop-events/budget-extension-decided!
               {:agent-id  agent-id
                :turn      (:turn e)
                :source    (:source e)
                :requested (:turns e)
                :granted   (:granted e)
                :minutes-asked (:minutes-asked e)
                :minutes   (:minutes e)
                :verdict   (:verdict e)
                :judge     (:judge e)
                :rationale (:rationale e)
                :used      (:used new)
                :limit     (budget/limit new)})
              (catch Throwable t
                (log/debug t "[bb-agentic] budget-extension-decided! soft-failed")))))))))

(defn apply-constraints!
  "constrain! for the bb loop: `{:max-turns N}` raises the lease to N turns,
   an :external grant recorded like any other and clamped to the hard cap. A
   grant that lands after the run's deadline brings :minutes too, also when the
   hard cap leaves no turn to give. Lowering is not an extension and is refused,
   and so is a grant that gave nothing (the run is on its last call, or at its
   hard cap); other keys are unsupported. The kernel reads the new limit on its
   next iteration."
  [budget* {:keys [max-turns] :as new-constraints}]
  (if-let [n (some-> max-turns long)]
    (let [old    @budget*
          before (budget/limit old)
          delta  (- n before)]
      (if (pos? delta)
        (let [{:keys [budget]} (budget/request! budget* {:source :external
                                                         :turns  delta
                                                         :reason (str "constrain! max-turns " n)})
              limit   (budget/limit budget)
              granted #(get-in % [:time :time/granted-ms] 0)
              minutes (quot (- (granted budget) (granted old)) 60000)]
          (if (or (> limit before) (pos? minutes))
            (cond-> {:applied? true :max-turns limit :budget (budget/summary budget)}
              (pos? minutes) (assoc :minutes minutes))
            {:applied?  false
             :reason    (if (:ending? budget) :run-is-on-its-last-call :at-its-hard-cap)
             :max-turns limit}))
        {:applied? false :reason :not-an-extension :max-turns before}))
    {:applied? false :reason :unsupported-constraint :supported [:max-turns]
     :given (vec (keys new-constraints))}))

(defn- chat-step!
  "Run one user-supplied llm-fn call inside the abort guard. Returns a
   Result so the railway is honored — no exceptions cross this boundary.
     ok  → response-map
     err → :loop/aborted | :loop/llm-threw"
  [user-llm-fn ctx state abort?]
  (if @abort?
    (r/err :loop/aborted {:agent-state state})
    (r/try-effect* :loop/llm-threw (user-llm-fn ctx state))))

(defn- run-kernel!
  "Single effectful kernel invocation. Returns a Result wrapping a
   LoopOutcome ADT value (or :loop/kernel-threw on a JVM exception)."
  [merged-config]
  (r/try-effect* :loop/kernel-threw
    (bb-ling/run-bb-ling (kernel-opts merged-config))))

;; =============================================================================
;; L3 — Orchestration
;; =============================================================================

(defn- err-response
  "Aborted/error-path response shape the kernel understands.
   Triggers :event/fatal in run-bb-ling → :outcome/error."
  [reason]
  {:error {:reason reason}})

;; The recording, metering and shout cluster lives in
;; hive-agent.loop.bb-agentic.telemetry; these two stay public here so the
;; namespace's surface is unchanged.
(def metered-response
  "RESPONSE as the cost meter reads it (hive-agent.loop.bb-agentic.telemetry)."
  telemetry/metered-response)

(def clock-ms
  "Epoch ms from the run's 0-arity clock port, nil the system clock."
  telemetry/clock-ms)

(defn- safe-shout
  "The run's shout port (`shout-fn`, nil the hivemind) behind
   hive-agent.loop.bb-agentic.telemetry/safe-shout, so every shout of this
   loop is routed and soft-failed in one place."
  [shout-fn agent-id event-type data]
  (telemetry/safe-shout {:shout-fn shout-fn :agent-id agent-id} event-type data))

(defn- record-exchange!
  "Persist the turn's exchange (hive-agent.loop.bb-agentic.telemetry). The
   positional entry point the transcript decorators' tests drive."
  [state* agent-id project-id turn request response]
  (telemetry/record-exchange! {:state* state* :agent-id agent-id
                              :project-id project-id :turn turn
                              :request request :response response
                              :turn-usd 0.0}))

(defn- aborted-turn!
  "The turn whose llm step failed (`step`, an Err): remember it as the run's
   :last-error, shout it and answer the error response the kernel ends on.
   `turn-ctx` is {:state* :shout! :task :turn :step}."
  [{:keys [state* shout! task turn step]}]
  (let [reason (or (:error step) :loop/unknown)]
    (swap! state* assoc :last-error step)
    (shout! {:message (str "bb-ling turn " turn " — aborted/threw: " (pr-str reason))
             :task (task-label task) :turn turn})
    (err-response reason)))



(defn- ends-run-on-failure?
  "True when `response` carries a call failure that ends the run: a terminal
   rail or a rate limit. A call that fell silent as the run's clock ran out does
   not: the kernel makes the wrap-up call next (tb/ended-call?). Pure."
  [response]
  (and (not (tb/ended-call? response))
       (or (terminal-call-failure? response)
           (rl-park/rate-limited? (:error response)))))

(defn- shout-turn!
  "The turn's progress shout, and its exchange shout when verbose."
  [{:keys [shout! task verbose?]} turn request response]
  (shout! {:message (render-progress (classify-response response) response turn)
           :task (task-label task) :turn turn})
  (when verbose?
    (shout! {:message (render-exchange request response turn)
             :task (task-label task) :turn turn})))

(defn- note-context!
  "Keep on state* the size of the conversation after RESPONSE; one that cannot
   be read off it leaves the last known size."
  [state* response]
  (when-let [n (some-> (cp-explicit/exchange-history response) run-context/size)]
    (swap! state* assoc :context-size n)))

(defn- answered-turn!
  "The turn whose llm step answered `response`: events, state, terminal-failure
   hand-off, shouts, cost metering and the recorded exchange. Returns response."
  [{:keys [state* clock agent-id project-id on-terminal-failure] :as env} turn response]
  (let [request (::bb-provider/request (meta response))
        turn-ctx {:state* state* :agent-id agent-id :turn turn
                  :request request :response response}]
    (loop-events/llm-response-received!
     {:agent-id agent-id :turn turn :response response})
    (telemetry/note-answered-turn! {:state* state* :clock clock} turn response)
    (note-context! state* response)
    (when (and on-terminal-failure (ends-run-on-failure? response))
      (on-terminal-failure (:error response)))
    (shout-turn! env turn request response)
    (let [cost-ev (telemetry/meter-turn! turn-ctx)]
      (telemetry/record-exchange!
       (assoc turn-ctx :project-id project-id :turn-usd (:delta-usd cost-ev))))
    response))

(defn- turn-shout-fns
  "The two shout ports one wrapped llm-fn uses. `:shout!` announces a progress
   shout unless the run was aborted; `:backoff!` shouts the first 429 backoff
   line of an outage and none of its retries (rate-limit-park/sense-step),
   the :episode* atom remembering the outage an answered call closes. Pure.
   `ctx` is the run: {:abort? :task :scope :shout-fn :agent-id}."
  [{:keys [abort? task scope shout-fn agent-id]}]
  (let [shout!   (fn [data]
                   (when-not @abort?
                     (safe-shout shout-fn agent-id :progress (merge scope data))))
        episode* (atom nil)
        backoff! (fn [turn notice]
                   (let [{:keys [emit? episode]} (rl-park/sense-step @episode* notice)]
                     (reset! episode* episode)
                     (when emit?
                       (shout! (assoc notice :task (task-label task) :turn turn)))))]
    {:shout! shout! :backoff! backoff! :episode* episode*}))

(defn- llm-step!
  "Call the user llm-fn once inside the abort guard with the run's backoff
   shout port, rate-limit port (hive-agent.llm.rate-limit-wait) and phase
   callback bound. Returns the railway Result. `ctx` is the turn:
   {:user-llm-fn :ctx :state :abort? :turn :backoff! :phase :around-rate-limit}."
  [{:keys [user-llm-fn ctx state abort? turn backoff! phase around-rate-limit]}]
  (binding [request-fsm/*backoff-shout* #(backoff! turn %)
            rate-limit-wait/*around*    (or around-rate-limit rate-limit-wait/*around*)
            bb-provider/*phase-fn*      #(telemetry/enter-phase! phase %)]
    (chat-step! user-llm-fn ctx state abort?)))

(defn- wrap-llm-fn
  "Compose the user llm-fn with: abort guard, turn lifecycle events
   (:loop/turn-started before the call, :llm/response-received after),
   exchange persistence (request-delta + assistant turn via
   :transcript/entry-recorded), and per-turn shout — full exchange shouted
   when opts :verbose? is true.

   Every progress shout carries :turn. Readers no longer see these rows
   one-per-turn — hive-mcp.channel.audience collapses a burst into a single
   rollup — so the turn number has to travel as data rather than only inside
   the rendered message. During the provider call, the run-scoped backoff
   shout port sends long wait progress through the same safe-shout path.

   opts :project-id is the ling's project scope, carried on every recorded
   entry so a lazily re-created transcript store lands in the same partition
   as the one :transcript/session-started would have made.

   opts :scope is the run's shout-scope (:parent-id :project-id :run-id
   :task-id :kanban-task-id), merged into every shout so the coordinator can
   route it without a slave lookup.

   Exit bookkeeping on state*: :last-error keeps the error the run is about
   to die on (a provider Err detail, a thrown step), which names the exit;
   :last-progress-at stamps every completed turn on opts :clock (clock-ms).

   The request half of the exchange arrives as ::bb-provider/request
   metadata on the response (attached by provider->llm-fn)."
  [user-llm-fn state* abort? agent-id task
   {:keys [verbose? project-id scope shout-fn on-terminal-failure clock around-rate-limit]}]
  (let [{:keys [shout! backoff! episode*]}
        (turn-shout-fns {:abort? abort? :task task :scope scope
                         :shout-fn shout-fn :agent-id agent-id})]
    (fn wrapped-llm [ctx state]
      (let [turn  (inc (or (:turn state) 0))
            phase {:state* state* :clock clock}]
        (loop-events/turn-started!
         {:agent-id agent-id :turn turn :strategy (:strategy state)})
        (telemetry/enter-phase! phase {:phase :llm :turn turn})
        (let [step (llm-step! {:user-llm-fn user-llm-fn :ctx ctx :state state
                               :abort? abort? :turn turn :backoff! backoff!
                               :phase phase :around-rate-limit around-rate-limit})]
          (when (and (r/ok? step) (nil? (:error (:ok step))))
            (swap! episode* rl-park/end-episode))
          (if (r/err? step)
            (aborted-turn! {:state* state* :shout! shout! :task task
                            :turn turn :step step})
            (answered-turn!
             {:state* state* :clock clock :shout! shout! :task task
              :agent-id agent-id :project-id project-id :verbose? verbose?
              :on-terminal-failure on-terminal-failure}
             turn (:ok step))))))))

(defn- new-state []
  {:session          (ss/agent-session-state :session/idle)
   :turns            0
   :tool-calls       0
   :cost-usd         0.0
   :cost             {}
   :recorded-count   0
   :transcript       []
   :last-error       nil
   :last-progress-at nil
   :stalled?         false})

(defn- emit-started!
  ([agent-id project-id task max-turns]
   (emit-started! agent-id project-id task max-turns {:project-id project-id}))
  ([agent-id project-id task max-turns scope]
   (emit-started! nil agent-id project-id task max-turns scope))
  ([shout-fn agent-id project-id task max-turns scope]
   (loop-events/session-started!
    {:agent-id   agent-id
     :project-id project-id
     :model      nil
     :task       task})
   (safe-shout shout-fn agent-id :started
               (merge scope
                      {:message (str "bb-ling spawn — task=" (pr-str (task-label task))
                                     " max-turns=" max-turns)
                       :task    (task-label task)}))))

(defn exit-message
  "The human line of an exit shout: the event, how far the run got, how to go on
   when its lease ended it, and, for a failure, what it died of. Pure."
  [event-type enriched data]
  (str "bb-ling exit — " (name event-type)
       " variant=" (some-> (:outcome-variant enriched) name)
       " turns="      (:turns enriched)
       " tool-calls=" (:tool-calls-made enriched)
       (when (= :truncated event-type)
         (str " termination=" (some-> (:termination data) name)))
       (when-let [cp (:chat-point enriched)]
         (str " run=" (:run-id cp)
              (when (:resumable? cp) " (resumable)")))
       (when-let [e (:error data)]
         (str " — " e))
       (when-let [h (:handover enriched)]
         (str " — " (handover/text h "; ")))))

(defn- emit-exit!
  "Announce a finished run: the :loop/session-ended event (soft-fails, so it
   can never swallow the shout), the termination's non-terminal prelude when
   it registers one (exit-preludes), and the one terminal shout
   hive-agent.loop.exit-signal names for it."
  [shout-fn agent-id enriched task scope state]
  (try
    (loop-events/session-ended!
     (cond-> {:agent-id agent-id
              :turns    (:turns enriched)
              :outcome  (:outcome-variant enriched)}
       ;; M4: a parked run names the successor that continues it, so a
       ;; follower that sees the outcome knows where the run went.
       (:successor-id enriched) (assoc :successor-id (:successor-id enriched))))
    (catch Throwable t
      (log/warn t "[bb-agentic] session-ended! soft-failed" {:agent-id agent-id})))
  (let [exit                      (cond-> (run-exit enriched scope)
                                    agent-id (assoc :ling-id agent-id))
        {:keys [event-type data]} (xs/exit-signal exit)]
    (when-let [prelude (exit-prelude (:termination exit) state)]
      (safe-shout shout-fn agent-id (:event-type prelude)
                  (merge scope (:data prelude) {:task (task-label task)})))
    (safe-shout shout-fn agent-id event-type
                (merge data
                       {:message (exit-message event-type enriched data)
                        :task    (task-label task)}))))

(defn- detach-nats-inbox!
  "Stop reading the ling's NATS inbox; anything not yet acked stays in the
   durable for the next run. Soft-fails."
  [nats-detach* agent-id]
  (when-let [detach! (some-> nats-detach* deref)]
    (try (detach!) (catch Throwable t
                     (log/warn t "[bb-agentic] NATS inbox detach failed" {:agent-id agent-id})))))

(defn- close-run-inbox!
  "Close the run's inbox; a message still queued there is announced as
   :loop/message-dropped (M3: the run ended with it still waiting) and
   logged. The announcement soft-fails."
  [inbox agent-id]
  (when-let [lost (seq (inbox/close! inbox))]
    (doseq [m lost]
      (try (loop-events/message-dropped!
            {:agent-id agent-id :text (str (:content m))})
           (catch Throwable t
             (log/debug t "[bb-agentic] message-dropped! soft-failed"))))
    (log/warn "[bb-agentic] run ended with undelivered inbox messages"
              {:agent-id agent-id :count (count lost)})))

(defn- release-run-processes!
  "Close the run's sandbox and reap its child JVMs. Soft-fails."
  [run-id reap-fn]
  (when run-id
    (try (sandbox-registry/close-run! run-id)
         (catch Throwable t
           (log/warn t "[bb-agentic] sandbox close failed" {:run-id run-id})))
    (try ((or reap-fn reap-effect/reap-run!) run-id)
         (catch Throwable t
           (log/warn t "[bb-agentic] child JVM reap failed" {:run-id run-id})))))

(defn- release-agent-resources!
  "Sessions the ling started through hive tools (cider spawn) die with it; one
   another live agent uses is handed to that agent. The default claims the
   rows here and settles them on a background pool with the installed ports
   (inert until the addon installs host ports), so a wedged Emacs never holds
   this exit or a killer's thread. Then the agent's stored observations go."
  [agent-id session-reap-fn]
  (when agent-id
    (try ((or session-reap-fn owned-effect/reap-agent-async!) agent-id)
         (catch Throwable t
           (log/warn t "[bb-agentic] owned session reap failed" {:agent-id agent-id})))
    (observations/clear! agent-id)))

(defn- finish-run!
  "The single exit of a run. The first caller wins (compare-and-set on the
   run's :finished? atom): it takes the run's lease off the live ledger (a run
   that ended lends nothing), closes the run's inbox (a message still queued
   there is logged as undelivered), stops the stall watch, reaps owned JVMs,
   drops the agent's stored observations (context_retrieve originals), lands
   session state, releases the agent id's single-loop claim, shouts the exit
   and delivers the result, the delivery in a finally so a collector never
   waits on a run that ended. Later callers are no-ops. A loop that never
   started ends silently (no exit shout for a run that never began). Covers
   completed, error, truncated, context-death and aborted exits. Returns
   true when this call ended the run."
  [{:keys [finished? state* result* watch* agent-id task scope started?
           shout-fn reap-fn session-reap-fn inbox release! nats-detach* budget*] :as run} result]
  (if-not (compare-and-set! finished? false true)
    false
    (let [;; before the work trees are read: that takes seconds, in which no
          ;; grant may be taken for a run that is over
          _        (ledger/deregister! agent-id budget*)
          enriched (cond-> (handover/attach result run)
                     (:run-id scope) (assoc :ling-run-id (:run-id scope)))]
      (try
        (detach-nats-inbox! nats-detach* agent-id)
        (close-run-inbox! inbox agent-id)
        ;; a run started before a hot reload holds one watch, not a vector
        (doseq [w (flatten [(some-> watch* deref)]) :when w]
          (.cancel ^java.util.concurrent.Future w false))
        (release-run-processes! (:run-id scope) reap-fn)
        (release-agent-resources! agent-id session-reap-fn)
        (swap! state* assoc
               :session (ss/agent-session-state
                         (outcome->session-kw (:outcome-variant enriched)))
               :result enriched)
        (when release! (release!))
        (when started? (emit-exit! shout-fn agent-id enriched task scope @state*))
        true
        (finally (deliver result* enriched))))))

(defn crash-result
  "The result of a run that died outside the kernel's own error rail (an
   exception around the kernel, an exit nobody reached): an :outcome/error
   with the counts it reached and the words it died with. Pure."
  [message state]
  (merge {:result          (str message)
          :turns           (or (:turns state) 0)
          :tool-calls-made (or (:tool-calls state) 0)
          :kg-path         ""
          :error           true
          :outcome-variant :outcome/error}
         (error-detail {:message (str message)} nil)))

(def ^:private termination->result-key
  "The result discriminator that spells each termination (the inverse of
   exit-signal/result-discriminators)."
  (into {} (map (fn [[k t]] [t k])) xs/result-discriminators))

(defn abort-result
  "The result an abort delivers. `cause` is {:killed-by ..} for a kill
   (the default, :coordinator), or {:termination :timeout :error text} for a
   collect that gave up; the result carries that termination's
   discriminator and the counts reached. Pure."
  [cause state]
  (let [termination (or (:termination cause) :aborted)
        killed?     (= :aborted termination)]
    (cond-> {:result          (or (:error cause) "[ABORTED]")
             :turns           (or (:turns state) 0)
             :tool-calls-made (or (:tool-calls state) 0)
             :kg-path         ""
             :outcome-variant (if killed? :outcome/aborted :outcome/error)
             (get termination->result-key termination :aborted?) true}
      killed?        (assoc :killed-by (or (:killed-by cause) :coordinator))
      (:error cause) (assoc :error-message (xs/short-error (:error cause))))))

(def empty-final-reply-message
  "The words of a run that finished with a blank final answer."
  "[EMPTY_FINAL_REPLY] the run finished but its final reply is empty")

(defn blank-final-reply?
  "True when a completed result's final answer is nil, empty or
   whitespace only. Pure."
  [result-map]
  (let [r (:result result-map)]
    (or (nil? r) (and (string? r) (str/blank? r)))))

(defn reject-empty-final-reply
  "A completed result with a blank final answer is not a completion: it is
   re-classified as an :outcome/error with :error/type :empty-final-reply
   (exit :error). Any other result passes through. Pure."
  [result-map]
  (if (and (= :outcome/completed (:outcome-variant result-map))
           (blank-final-reply? result-map))
    (assoc result-map
           :outcome-variant    :outcome/error
           :empty-final-reply? true
           :error/type         :empty-final-reply
           :error-message      empty-final-reply-message)
    result-map))

(def park-marker
  "The user message a park writes after the original task when the run
   recorded no exchange of its own."
  "[PARKED] the run chose to wait before recording an exchange")

(defn- park-unresumable
  "`result` re-classified as an :outcome/error :park/unresumable naming `why`. Pure."
  [result why]
  (-> (dissoc result :parked? :awaiter-id)
      (assoc :outcome-variant :outcome/error
             :error true
             :error/type :park/unresumable
             :error-message (str "park refused at exit: " why)
             :result (str "[PARK_UNRESUMABLE] " why))))

(defn- park-pending
  "`res` noting how many queued messages the park carried. Pure."
  [res queued]
  (cond-> res
    (seq queued) (assoc :pending-messages (count queued))))

(defn- write-park-marker!
  "Write the run's task and `park-marker` (then `queued*`) from seq 0 of an
   empty chat point; the tip it ends at, or nil when that could not be
   written (soft-fails)."
  [store run-id queued*]
  (try (let [task (:run/task (cp/get-run store run-id))]
         (cp/append-messages!
          store run-id
          (cp/stamp 0 0 (-> (if (str/blank? (str task))
                              []
                              (bb-provider/initial-messages task))
                            (conj (cp/user-message park-marker))
                            (into queued*))))
         (cp/tip store run-id))
       (catch Throwable t
         (log/warn t "[bb-agentic] park marker not written"
                   {:run-id run-id})
         nil)))

(defn- settle-empty-chat-point!
  [result {:keys [store run-id]} queued queued*]
  (if-let [marked (write-park-marker! store run-id queued*)]
    (park-pending (assoc result :tip marked) queued)
    (park-unresumable result "the chat point is empty and its park marker could not be written")))

(defn- settle-tipped-chat-point!
  "`result` with `queued` stamped after TIP on the plan's chat point. `park` is
   {:result :plan :tip :queued :queued*}."
  [{:keys [result plan tip queued queued*]}]
  (when (seq queued)
    (cp/append-messages!
     (:store plan) (:run-id plan)
     (cp/stamp (inc (long (:seq tip))) (:turn tip) queued*)))
  (park-pending result queued))

(defn- settle-planned-park!
  [result {:keys [store run-id] :as plan} queued]
  (let [queued* (mapv (fn [m] (cp/user-message (:content m))) queued)
        tip     (cp/tip store run-id)]
    (if tip
      (settle-tipped-chat-point! {:result result :plan plan :tip tip
                                  :queued queued :queued* queued*})
      (settle-empty-chat-point! result plan queued queued*))))

(defn settle-park
  "A parked result made safe to announce. The inbox is closed first; a message
   queued while the park turn ran is appended to the run's chat point as a user
   message after its tip, so the resume reads it (never dropped).

   A run whose chat point is empty (its first call errored, or it ended before
   any exchange was recorded) gets its original task (the run's :run/task as
   the initial user message) and `park-marker` written from seq 0, then the
   queued messages, so a resume starts from the task. When that cannot be
   written, or there is no chat-point plan at all, the result becomes an
   :outcome/error :park/unresumable naming why, never a :parked shout.
   `plan` is the run's chat-point plan {:store :run-id} or nil; `inbox` the
   run's inbox or nil. Any other result passes through. Soft-fails on a store
   that throws (the park is then unresumable: an error)."
  [result plan inbox]
  (if-not (= :outcome/parked (:outcome-variant result))
    result
    (let [queued (inbox/close! inbox)
          ;; M4: name the successor that continues this parked run, so the
          ;; :outcome event (and a say! refusal) says where the run went.
          settled (fn [r]
                    (if-let [aid (:awaiter-id r)]
                      (assoc r :successor-id
                             (park-owner/successor-name (:agent-id plan) aid 1))
                      r))]
      (if-not plan
        (park-unresumable result "the run records no chat point, so a resume has nothing to continue")
        (try
          (settled (settle-planned-park! result plan queued))
          (catch Throwable t
            (log/warn t "[bb-agentic] park could not be settled" {:run-id (:run-id plan)})
            (park-unresumable result (str "the chat point could not be read or written: " (ex-message t)))))))))

(defn host-awaiter-create
  "The host's await create port, `(fn [request] -> awaiter)` over the process
   registry (hive-mcp.await.registry), resolved softly; nil off-host."
  []
  (let [rr     (fn [s] (try (requiring-resolve s) (catch Throwable _ nil)))
        reg    (rr 'hive-mcp.await.registry/default-registry)
        create (rr 'hive-mcp.await.registry/create!)]
    (when (and reg create)
      (fn [req] (create (reg) req)))))

(defn rate-limit-park-result
  "The :outcome/parked result of a run whose LLM call hit a rate-limit window,
   parked on `awaiter-id` per the rate-limit-park `decision`. Pure."
  [decision awaiter-id state]
  (assoc (outcomes/outcome->result-map
          (outcomes/loop-outcome :outcome/parked
                                 {:result          (str "[PARKED] " (rl-park/park-reason decision)
                                                        " awaiting " awaiter-id)
                                  :turns           (or (:turns state) 0)
                                  :tool-calls-made (or (:tool-calls state) 0)
                                  :kg-path         ""
                                  :awaiter-id      (str awaiter-id)}))
         :outcome-variant :outcome/parked
         :turns           (or (:turns state) 0)
         :tool-calls-made (or (:tool-calls state) 0)
         :rate-limit-park (select-keys decision [:until :wait-ms :why])))

(defn- rate-limit-awaiter-create
  "The await create port a rate-limit park uses: the config's
   :rate-limit-awaiter-create when it carries the key (nil disables parking),
   else the host's (host-awaiter-create)."
  [cfg]
  (if (contains? cfg :rate-limit-awaiter-create)
    (:rate-limit-awaiter-create cfg)
    (host-awaiter-create)))

(defn- rate-limit-park-request
  "The awaiter request a rate-limit park would create, or nil when the
   `decision` is not :park, the run records no chat point, or there is no
   create port. The run config's :rate-limit-park map carries the park
   bounds, including :stagger-window-ms (ms; 0 turns the stagger off). The
   owner carries what the ling may do (hive-agent.loop.run-bounds)."
  [cfg decision err create!]
  (when (and (= :park (:decision decision)) (:chat-point cfg) create!)
    (let [bounds (run-bounds/of (:agent-id cfg) (:parent-id cfg))]
      (rl-park/park-request decision err
                            (merge {:agent-id   (:agent-id cfg) :cwd (:cwd cfg)
                                    :model      (some-> (:model cfg) str)
                                    :provider   (or (:provider err) (some-> (:provider cfg) str))
                                    :project-id (:project-id cfg)
                                    :parent-id  (run-bounds/parent-within bounds (:parent-id cfg))}
                                   (select-keys bounds [:grant :spawned-by]))
                            (:rate-limit-park cfg)))))

(defn- create-park-awaiter!
  "Create the park's awaiter from `req` through `create!`; nil when there is
   no request or the create throws (logged)."
  [create! req agent-id]
  (when req
    (try (create! req)
         (catch Throwable t
           (log/warn t "[bb-agentic] rate-limit park: awaiter create failed"
                     {:agent-id agent-id})
           nil))))

(defn- parked-call-exit
  "The :outcome/parked result of a rate-limited run parked on awaiter `id`,
   with its chat-point summary when it records one."
  [cfg decision id state]
  (log/info "[bb-agentic] rate-limited: parking the run"
            {:agent-id (:agent-id cfg) :awaiter-id id :until (:until decision)
             :why (:why decision)})
  (cond-> (rate-limit-park-result decision id state)
    (:chat-point cfg)
    (assoc :chat-point (chat-point-summary (:chat-point cfg) :outcome/parked))))

(defn failed-call-exit
  "The exit of a run whose LLM call failed for good (`err`, the railway's Err
   detail). A rate limit (hive-agent.loop.rate-limit-park/decide answers
   :park) parks the run instead of failing it: an awaiter is created whose
   deadline is the provider's reset time (or the bounded default), and the run
   ends :parked on it, resumable at its chat-point tip when the deadline wakes
   it. Anything else, or a park nothing could resume (no chat point, no
   cwd/id, no host await registry, a create that throws), ends as before:
   call-failure-result, an :error.

   `cfg` is the run's merged config; :rate-limit-awaiter-create overrides the
   host create port (nil disables parking), :rate-limit-park the park bounds,
   :clock the epoch-ms clock."
  [cfg err state]
  (let [now      (long ((or (:clock cfg) #(System/currentTimeMillis))))
        decision (rl-park/decide err {:exhausted? true} now (:rate-limit-park cfg))
        create!  (rate-limit-awaiter-create cfg)
        req      (rate-limit-park-request cfg decision err create!)
        awaiter  (create-park-awaiter! create! req (:agent-id cfg))]
    (if-let [id (some-> awaiter :id str)]
      (parked-call-exit cfg decision id state)
      (call-failure-result err state))))

(defn- kernel-result
  "Project the kernel's step into the collect-response shape: the outcome's
   result map, the budget as it ended, the chat point, and for an error the
   words, type and cause (the error map it died on) of the failure. A
   completion with a blank final reply is an error (reject-empty-final-reply)."
  [merged step state budget]
  (let [fail?    (r/err? step)
        loop-out (if fail?
                   (outcomes/loop-outcome :outcome/error
                                          {:result          (pr-str (:error step))
                                           :turns           0
                                           :tool-calls-made 0
                                           :kg-path         ""})
                   (:ok step))
        variant  (:adt/variant loop-out)
        base-map (outcomes/outcome->result-map loop-out)
        cause    (if fail? step (:last-error state))]
    (-> (cond-> (assoc (enrich-result loop-out base-map) :budget (budget/summary budget))
          (= :outcome/error variant)
          (merge (error-detail cause (:result base-map)))

          (and (= :outcome/error variant) (map? cause))
          (assoc :error-cause cause)

          ;; The run did no work: name it, with the last tool result it was
          ;; answering, so the :error exit says why.
          (= :outcome/empty-reply variant)
          (assoc :error/type    er/error-type
                 :error-message (xs/short-error (:result base-map))))
        reject-empty-final-reply
        (as-> res
          (cond-> res
            (:chat-point merged)
            (assoc :chat-point (chat-point-summary (:chat-point merged)
                                                   (:outcome-variant res))))))))

(defn- run-future
  "Future body: drive the kernel, project the result, end the run. Whatever
   happens (the kernel returns, something around it throws, the thread is
   interrupted) the run ends through finish-run! exactly once, so the result
   is delivered and the exit shouted. The result carries the budget as it
   ended. The run's :thread-live* atom turns false only when this thread
   returns, which an abort does not wait for (hive-agent.loop.liveness)."
  [merged run budget*]
  (future
    (let [state* (:state* run)]
      (some-> (:thread* run) (reset! (Thread/currentThread)))
      (try
        (finish-run! run (-> (kernel-result merged (run-kernel! merged) @state* @budget*)
                             (settle-park (:chat-point merged) (:inbox merged))))
        (catch Throwable t
          (log/error t "[bb-agentic] run crashed outside the kernel"
                     {:agent-id (:agent-id run)})
          (finish-run! run (crash-result (str "bb-ling run crashed: " (ex-message t))
                                         @state*)))
        (finally
          (try (finish-run! run (crash-result "bb-ling run ended without an exit" @state*))
               (finally (some-> (:thread-live* run) (reset! false)))))))))

;; =============================================================================
;; Stall watchdog — one :blocked shout per stall episode
;; =============================================================================

(def default-stall-ms
  "How long a run may go without completing a turn before it shouts
   :blocked {:reason :no-progress}."
  300000)

(defn stalled?
  "True when a run that is not already flagged has gone `stall-ms` since its
   last completed turn (or its start). nil / non-positive stall-ms disables
   the watch. Pure."
  [{:keys [last-progress-at] :as state} now stall-ms]
  (boolean (and stall-ms (pos? stall-ms)
                (not (:stalled? state))
                last-progress-at
                (>= (- now last-progress-at) stall-ms))))

(defn- resolve-stall-ms
  "The spawn's :stall-ms, else config.edn [:services :agent :stall-ms], else
   default-stall-ms."
  [cfg]
  (or (:stall-ms cfg)
      (try ((requiring-resolve 'hive-agent.config/resolve-stall-ms))
           (catch Throwable _ nil))
      default-stall-ms))

(defn- resolve-repeat-break
  "The spawn's :repeat-break, else config.edn [:services :agent :repeat-break],
   else repeat-break/default-threshold. 0 disables the guard."
  [cfg]
  (or (:repeat-break cfg)
      (try ((requiring-resolve 'hive-agent.config/resolve-repeat-break))
           (catch Throwable _ nil))
      rb/default-threshold))

(def truncation-stage
  "The :stage a first output-limit stop's shout carries: the run goes on."
  :continuing)

(defn truncation-notice
  "The shout data the FIRST reply of a run of output-limit cuts announces:
   a non-terminal :progress shout that sixth-sense perceives as a truncated
   sense (hive-agent.sixth-sense.classes/output-limit-continuing?). Pure."
  [tally turn task-label]
  {:message     (str "bb-ling turn " turn " hit the output-token limit"
                     " (finish_reason=length); continuing with a larger budget")
   :task        task-label
   :turn        turn
   ;; No :termination: sixth-sense lifts it into the sense detail, and this
   ;; shout is NOT terminal; :reason already names the output-limit stop.
   :reason      :llm/output-limit
   :stage       truncation-stage
   :last-stop   (:last-empty tally)})

(defn truncation-shouter
  "The kernel's :on-truncation port: shouts `truncation-notice` through the
   run's shout port. The effect lives here, at the boundary."
  [shout-fn agent-id task scope]
  (fn [tally turn]
    (safe-shout shout-fn agent-id :progress
                (merge scope (truncation-notice tally turn (task-label task))))))

(defn- resolve-empty-reply-retries
  "The spawn's :empty-reply-retries, else config.edn
   [:services :agent :empty-reply-retries], else
   empty-reply/default-retries. 0 ends a run on its first empty reply."
  [cfg]
  (or (:empty-reply-retries cfg)
      (try ((requiring-resolve 'hive-agent.config/resolve-empty-reply-retries))
           (catch Throwable _ nil))
      er/default-retries))

(defonce ^:private stall-scheduler
  (delay (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
          (reify java.util.concurrent.ThreadFactory
            (newThread [_ r]
              (doto (Thread. ^Runnable r "bb-agentic-stall-watch")
                (.setDaemon true)))))))

(defn blocked-phase-data
  "The facts a :blocked shout carries about where the turn is held: the
   phase (:llm or :tools), its turn, how long it has been in it
   (:phase-ms), and for :llm the provider and model, for :tools the tool
   names. {} when no phase is recorded. Pure."
  [phase now]
  (if-not (map? phase)
    {}
    (cond-> {:phase (:phase phase)}
      (:turn phase)     (assoc :turn (:turn phase))
      (:since phase)    (assoc :phase-ms (max 0 (- now (:since phase))))
      (:provider phase) (assoc :provider (:provider phase))
      (:model phase)    (assoc :model (:model phase))
      (seq (:tools phase)) (assoc :tools (vec (:tools phase))))))

(defn phase-words
  "The human tail of a :blocked line for `phase-data` (blocked-phase-data):
   \" in the LLM call (provider model, turn N)\" or \" in tools [a b] (turn
   N)\"; \"\" when no phase is known. Pure."
  [{:keys [phase turn provider model tools]}]
  (case phase
    :llm   (str " in the LLM call ("
                (str/join " " (keep #(some-> % name) [provider model]))
                (when turn (str (when (or provider model) ", ") "turn " turn)) ")")
    :tools (str " in tools [" (str/join " " tools) "]"
                (when turn (str " (turn " turn ")")))
    ;; The model had answered: the turn is held by the chat-point recorder,
    ;; waiting on the store lock or a slow transact, not by the model.
    :recorder (str " in the chat-point recorder, waiting on the store lock or a slow"
                   " transact (the model had answered"
                   (when turn (str ", turn " turn)) ")")
    ""))

(defn- blocked-probe
  "The probe keys of a :blocked shout (stall-probe/shout-data): the run's
   stall probe (config :stall-probe, an IStallProbe; default the live one)
   captured once per run, the first caller winning the run's :probed? flag.
   {} for every later shout. Bounded by stall-probe/default-timeout-ms; never
   throws."
  [{:keys [agent-id thread* probed? stall-probe]} phase]
  (try
    (if (and probed? (compare-and-set! probed? false true))
      (stall-probe/shout-data
       (stall-probe/run-bounded! (or stall-probe (stall-probe/live-probe))
                                 {:agent-id agent-id
                                  :thread   (some-> thread* deref)
                                  :phase    phase}
                                 stall-probe/default-timeout-ms))
      {})
    (catch Throwable t
      (log/debug t "[bb-agentic] stall probe soft-failed")
      {})))

(defn- stall-waits
  "What a run that completes no turn may be waiting on instead of being stuck,
   reported as a side effect: a heavy-run slot (queued-on-slot, `heavy-wait-fn`)
   or a `ling-wave collect` (`wave-wait-fn`) whose child wave's members
   progressed within `stall-ms` (waiting-on-wave). {:wave <the wave wait, when
   there is one, live or quiet> :skip? <true when the run is not stuck>}.
   Only a `stalled-now?` run is looked up; a wave is looked up only when no
   heavy slot explains the stall."
  [{:keys [agent-id heavy-wait-fn wave-wait-fn]} stalled-now? stall-ms]
  (let [heavy      (when stalled-now?
                     ((or heavy-wait-fn heavy-wait/waiting) agent-id))
        wave       (when (and stalled-now? (not heavy))
                     ((or wave-wait-fn wave-wait/waiting) agent-id))
        wave-live? (wave-wait/progressing? wave stall-ms)]
    (when heavy (heavy-wait/report! agent-id heavy))
    (when wave-live? (wave-wait/report! agent-id wave))
    {:wave wave :skip? (boolean (or heavy wave-live?))}))

(defn- blocked-shout-data
  "The data of a :blocked shout for the run `run` whose state before the flag
   was `before`, at `now`: scope, the phase the turn is held in, the one-time
   probe, the wave it waits on (when `wave`), reason, idle time, message, task."
  [{:keys [task scope] :as run} before now wave]
  (let [idle-ms (- now (:last-progress-at before))
        phase   (blocked-phase-data (:phase before) now)]
    (merge scope
           phase
           (blocked-probe run phase)
           (when wave {:wave-id (:wave-id wave)
                       :wave-idle-ms (:idle-ms wave)})
           {:reason  :no-progress
            :idle-ms idle-ms
            :message (str "bb-ling blocked — no turn completed in "
                          idle-ms "ms" (phase-words phase)
                          (when wave
                            (str "; waiting on wave " (:wave-id wave)
                                 ", no member progress for "
                                 (:idle-ms wave) "ms")))
            :task    (task-label task)})))

(defn- check-stall!
  "One watchdog tick: flag the run stalled (once per episode; a completed
   turn re-arms it) and shout :blocked. The shout names the phase the turn
   is held in (blocked-phase-data): the LLM call or the tool batch. Never
   throws. The first :blocked shout of a run also carries one probe of what
   the run is doing (blocked-probe). Idle time is read on the run's :clock
   (config :clock, nil the system clock), the clock its progress stamps
   come from.

   Two waits are not a stuck run and are reported, never shouted: a heavy-run
   slot (:heavy-wait-fn) and a `ling-wave collect` on a child wave whose
   members progressed within the stall window (:wave-wait-fn,
   hive-agent.loop.wave-wait). A collect whose members are ALL quiet stays a
   stuck run: it shouts, and the shout names the wave (:wave-id). A run that
   spent its turns and waits for the answer to its plea is not stuck either:
   its supervisor has been asked already (plea/parks-run?)."
  [{:keys [state* agent-id shout-fn clock budget*] :as run} stall-ms]
  (try
    (let [now            (clock-ms clock)
          {:keys [wave skip?]} (if (some-> budget* deref (as-> b (plea/parks-run? b (budget/now-ms b now))))
                                 {:skip? true}
                                 (stall-waits run (stalled? @state* now stall-ms) stall-ms))
          [before after] (swap-vals! state* (fn [st]
                                              (if (and (not skip?) (stalled? st now stall-ms))
                                                (assoc st :stalled? true)
                                                st)))]
      (when (and (:stalled? after) (not (:stalled? before)))
        (safe-shout shout-fn agent-id :blocked (blocked-shout-data run before now wave))))
    (catch Throwable t
      (log/debug t "[bb-agentic] stall check soft-failed"))))

(defn- every!
  "Run F every PERIOD ms on the watch scheduler. Returns its ScheduledFuture."
  [period f]
  (.scheduleWithFixedDelay
   ^java.util.concurrent.ScheduledExecutorService @stall-scheduler
   ^Runnable f (long period) (long period) java.util.concurrent.TimeUnit/MILLISECONDS))

(defn- watch-run!
  "Schedule the run's watches: the stall watchdog, unless STALL-MS disables it,
   and the queue sampler that keeps a wait for a heavy slot off the run's time
   lease (hive-agent.loop.wait-clock). Returns their ScheduledFutures;
   finish-run! cancels them."
  [run {:keys [stall-ms queue-poll-ms]}]
  (cond-> [(every! (or queue-poll-ms wait-clock/queue-poll-ms)
                   (wait-clock/queue-watch run))]
    (and stall-ms (pos? stall-ms))
    (conj (every! (-> (quot (long stall-ms) 4) (max 10) (min 30000))
                  #(check-stall! run stall-ms)))))

;; =============================================================================
;; IAgenticLoop — thin glue
;; =============================================================================

(defn- cost-report
  "The IAgenticLoop cost map: the cache split (prompt, completion, cache
   read/write and fresh input tokens), the run's totals, and how long it may
   still go before its collector ends it (hive-agent.loop.hard-limit)."
  [state thread-live? budget]
  (merge (cost/cache-split (:cost state))
         {:total-cost-usd   (:cost-usd state)
          :unpriced-calls   (long (or (:unpriced-calls (:cost state)) 0))
          :turns            (:turns state)
          :tool-calls       (:tool-calls state)
          :last-progress-at (:last-progress-at state)
          :thread-live?     thread-live?
          :ms-to-hard-stop  (hard-limit/budget-ms-to-hard-stop budget (tb/system-clock))
          :budget           (budget/summary budget)}
         (when-let [e (:effort state)] {:effort e})))

(defn- start-run-effects!
  "The effects start! runs once the run's wrapped llm-fn is built: register
   the run, give the judge its transcript-tail context, watch the budget,
   record the chat-point run, announce the start and mark the session running."
  [{:keys [merged base state* budget* agent-id project-id task scope]}]
  (run-facts/register-run! agent-id (:run-id scope))
  (swap! budget* assoc :context-fn
         (fn [] {:transcript-tail (vec (take-last 6 (:transcript @state*)))}))
  (watch-budget! budget* agent-id)
  (when-let [plan (:chat-point merged)]
    (record-run! plan task (bounded-run-meta merged)))
  (emit-started! (:shout-fn base) agent-id project-id task (budget/limit @budget*) scope)
  (swap! state* assoc
         :session          (ss/agent-session-state :session/running)
         :last-progress-at (clock-ms (:clock merged))
         ;; The canonical reasoning-effort level this run was spawned at, so
         ;; the ling's status can name it (nil when the spawn named none).
         :effort           (:effort merged)
         ;; The card the run serves: every transcript entry names it.
         :kanban-task-id   (some-> (:kanban-task-id merged) str)))

(defn- claim-agent-id!
  "Claim `agent-id`'s single-loop slot for `loop-inst`, or throw when another
   live loop holds it."
  [agent-id loop-inst finished?]
  (when-not (run-guard/claim! agent-id loop-inst #(not @finished?))
    (throw (ex-info (str "agent " agent-id
                         " already has a running loop; refusing a second one")
                    {:error/type :loop/already-running
                     :agent-id   agent-id}))))

(defn- terminal-failure-handler
  "The wrapped llm-fn's :on-terminal-failure: abort the run and end it through
   finish-run! with the failed call's exit. `ctx` is the run:
   {:run :merged :state* :abort? :inbox*}."
  [{:keys [run merged state* abort? inbox*]}]
  (fn [err]
    (reset! abort? true)
    (finish-run! run (-> (failed-call-exit merged err @state*)
                         (settle-park (:chat-point merged) inbox*)))))

(defn- queue-message!
  "Queue MSG for the run while it is started and not finished: MSG is plain
   text (a coordinator dispatch, a NATS inbox delivery) or an attributed
   {:text :origin} message (hive-agent.flow/say!). The message's ORIGIN is
   the transport's (inbox/origin-of for a say! map, the coordinator origin
   for plain text) and is NEVER read from the body, so a JSON object a
   publisher sends cannot choose it; the injected user message renders its
   header from that origin and escapes a leading \"[message from\" in the
   body (inbox/user-message). A queued message is announced as
   :loop/message-queued, meaning QUEUED. True when queued. The announcement
   soft-fails: it never refuses a queued message. QUEUE is {:run* :finished?
   :inbox*}; a nil ORIGIN reads the message's own (inbox/origin-of)."
  [{:keys [run* finished? inbox*]} msg origin]
  (let [in (inbox/inbound msg (or origin (inbox/origin-of msg)))]
    (boolean
     (when (and (:started? @run*) (not @finished?)
                (inbox/offer! inbox* (inbox/user-message in)))
       (try (loop-events/message-queued! (assoc in :agent-id (:agent-id @run*)))
            (catch Throwable t
              (log/debug t "[bb-agentic] message-queued! soft-failed")))
       true))))

(defn- attach-nats-inbox!
  "The ling's NATS inbox feeds the same queue send-message! does; finish-run!
   detaches it. The reader is the host's in-process HIVE_INBOX consumer when
   the host carries one (soft-resolved port, hive-agent.loop.inbox-consumer),
   else this addon's jnats pull. A config :inbox-consumer (an
   InboxConsumerPort, or nil) replaces the host port. No host, no bus: the
   in-process route alone, never an error."
  [run merged offer! finished?]
  (when-let [agent-id (:agent-id merged)]
    ;; H1: a NATS inbox delivery is a coordinator message. Its origin is the
    ;; transport's (this literal), never a JSON-object body's.
    (let [offer! (fn [msg] (offer! msg inbox/coordinator-origin))]
      (reset! (:nats-detach* run)
              (if (contains? merged :inbox-consumer)
                (nats-inbox/attach-live! agent-id offer! (:inbox-consumer merged))
                (nats-inbox/attach-live! agent-id offer!))))
    ;; A run that ended before the attach landed missed finish-run!'s
    ;; detach: detach here so no consumer outlives its run.
    (when @finished?
      (when-let [detach! @(:nats-detach* run)] (detach!)))))

(defn- wrap-opts
  "The opts wrap-llm-fn builds a run's turn wrapper from: the spawn's
   verbosity, project and clock port (MERGED), the shout port (BASE), the
   run's shout SCOPE and its ON-TERMINAL-FAILURE hand-off. Pure."
  [merged base scope on-terminal-failure]
  {:verbose?            (:verbose? merged)
   :clock               (:clock merged)
   :around-rate-limit   (wait-clock/around-rate-limit (:budget merged))
   :project-id          (:project-id merged)
   :shout-fn            (:shout-fn base)
   :scope               scope
   :on-terminal-failure on-terminal-failure})

(defn- ling-run-id
  "The run id a started run's shouts carry: its JVM-reap run id, else its
   chat-point run id, else a fresh uuid."
  [merged]
  (or (:ling-reap-run-id merged)
      (get-in merged [:chat-point :run-id])
      (str (java.util.UUID/randomUUID))))

(defn- inbox-offer-fn
  "The run's offer!: queue-message! over RUN*, FINISHED? and INBOX*. Both
   atoms are read at call time. The 2-arity names the message's ORIGIN (the
   transport's, e.g. the NATS inbox's coordinator origin), never the body."
  [run* finished? inbox*]
  (let [queue {:run* run* :finished? finished? :inbox* inbox*}]
    (fn
      ([msg] (queue-message! queue msg nil))
      ([msg origin] (queue-message! queue msg origin)))))

(defn- send-reply
  "send-message!'s answer for an offer that was (`sent?`) or was not queued.
   M4: a run that ended parked names the successor that continues it
   (RESULT*'s :successor-id once delivered), so a sender that missed the live
   loop knows where to go."
  [sent? result*]
  (if sent?
    {:sent? true :queued? true}
    (let [successor (some-> (when (realized? result*) @result*) :successor-id)]
      (cond-> {:sent? false :reason :not-running}
        successor (assoc :successor-id successor)))))

(defn- await-result
  "RESULT* within `timeout-ms`, or {:timeout true}."
  [result* timeout-ms]
  (let [r (deref result* timeout-ms ::timeout)]
    (if (= ::timeout r) {:timeout true} r)))

(defn- cancel-run-future!
  "Interrupt the run's future held in FUTURE*, if any. Never throws."
  [future*]
  (when-let [^java.util.concurrent.Future f @future*]
    (try (.cancel f true) (catch Throwable _))))

(defn- caused-abort!
  "abort-with!: end the run with `cause`'s abort exit BEFORE interrupting its
   future, so the interrupt cannot race it to an :error exit, then answer the
   delivered result (1 s bound; for a cut at the end of the lease as long as the
   run, ending at the same moment, may read its work trees). Every atom is read
   at call time."
  [{:keys [run* state* abort? future* result*]} cause]
  (reset! abort? true)
  (finish-run! @run* (abort-result cause @state*))
  (cancel-run-future! future*)
  {:aborted? true
   :result   (deref result*
                    (if (= :timeout (:termination cause)) (+ 1000 (long handover/read-timeout-ms)) 1000)
                    {:aborted? true :timeout? true})})

(defn- initial-run-atom
  "The run record atom of a loop built from BASE config: the loop's own state
   atoms in PARTS (:finished? :state* :result* :watch* :inbox) plus the
   per-run slots (thread liveness, probe flag, NATS detach) and the hooks BASE
   names (:shout-fn :reap-fn :heavy-wait-fn :stall-probe)."
  [base parts]
  (atom (merge parts
               {:agent-id (:agent-id base) :scope {}
                :shout-fn (:shout-fn base) :reap-fn (:reap-fn base)
                :heavy-wait-fn (:heavy-wait-fn base)
                :wave-wait-fn (:wave-wait-fn base)
                :thread-live* (atom false) :thread* (atom nil)
                :probed? (atom false)
                :stall-probe (:stall-probe base)
                :nats-detach* (atom nil)})))

(defn- mark-run-started!
  "RUN* with the started run's identity, shout scope, clock, reap hooks and
   the run-guard release. Pure over the atom. `ctx` is {:merged :agent-id
   :task :scope :inst}."
  [run* {:keys [merged agent-id task scope inst]}]
  (swap! run* assoc
         :agent-id         agent-id
         :task             task
         :scope            scope
         :clock            (:clock merged)
         :cwd              (:cwd merged)
         :tree-fn          (:tree-fn merged)
         :resumable?       (some? (:chat-point merged))
         :spawned          (select-keys merged handover/spawn-keys)
         :reap-fn          (:reap-fn merged)
         :session-reap-fn  (:session-reap-fn merged)
         :started?         true
         :release!         #(run-guard/release! agent-id inst)))

(defn- message-drained-announcer
  "The kernel's :on-message-drained for AGENT-ID's run. M3: a message the loop
   drained into a request is announced as :loop/message-delivered (it
   arrived), so a follower stops calling it merely queued. Soft-fails."
  [agent-id]
  (fn [msg]
    (try (loop-events/message-delivered!
          {:agent-id agent-id :text (str (:content msg))})
         (catch Throwable t
           (log/debug t "[bb-agentic] message-delivered! soft-failed")))))

(defn- kernel-config
  "MERGED with the per-run kernel options only start! knows: the wrapped
   llm-fn, the run's inbox atom, the resolved repeat-break and empty-reply
   guards, the truncation shout port, the turn-end gate and the drained-message
   announcer. Pure."
  [{:keys [merged wrapped-llm inbox* agent-id task scope base]}]
  (assoc merged
         :llm-fn              wrapped-llm
         :inbox               inbox*
         :repeat-break        (resolve-repeat-break merged)
         :empty-reply-retries (resolve-empty-reply-retries merged)
         :on-truncation       (truncation-shouter (:shout-fn base) agent-id task scope)
         :turn-end-gate       (resolve-turn-end-gate merged)
         :on-message-drained  (message-drained-announcer agent-id)))

(defn- new-loop-atoms
  "The loop's own state atoms and run record, built once per IAgenticLoop from
   the BASE config: the run's turn budget, its result promise, the abort flag
   (the factory's when it built one, so the tool executor reads the very flag
   abort! sets), its future, finished flag, stall watch and inbox."
  [config]
  (let [budget*   (or (:budget config) (atom (budget-from-config config)))
        base      (assoc config :budget budget*)
        state*    (atom (new-state))
        result*   (promise)
        abort?    (or (:abort? config) (atom false))
        future*   (atom nil)
        finished? (atom false)
        watch*    (atom nil)
        inbox*    (inbox/make)
        run*      (initial-run-atom base {:finished? finished? :state* state*
                                          :result* result* :watch* watch*
                                          :inbox inbox* :budget* budget*})]
    {:base      base
     :budget*   budget*
     :state*    state*
     :result*   result*
     :abort?    abort?
     :future*   future*
     :finished? finished?
     :watch*    watch*
     :inbox*    inbox*
     :run*      run*
     :offer!    (inbox-offer-fn run* finished? inbox*)}))

(defn- context-reader
  "A 0-arg fn: how full the run of CONFIG is now (run-context/fullness). Until
   its first answer a resumed run is as large as the history it starts with."
  [state* config]
  (let [seeded (run-context/size (get-in config [:chat-point :seed-history]))]
    #(run-context/fullness config (or (:context-size @state*) seeded))))

(defn- start-run!
  "start!: build the run from BASE and START-CONFIG, claim the agent id, wrap
   the llm-fn, run the start effects, schedule the stall watch, start the
   kernel and attach the NATS inbox. Answers {:session-id ..}. `ctx` is
   new-loop-atoms' map for the loop plus :inst (the IAgenticLoop)."
  [{:keys [base budget* state* abort? run* watch* future* finished?
           inbox* offer! inst]} start-config]
  (let [merged      (assoc (merge base start-config) :budget budget*)
        agent-id    (:agent-id merged)
        _           (claim-agent-id! agent-id inst finished?)
        ;; The ling's project scope, carried on every lifecycle event that
        ;; can create its transcript store, so the store is partitioned
        ;; <root>/<project>/<agent> rather than sharing one global dir.
        project-id  (:project-id merged)
        task        (:task merged)
        scope       (shout-scope (assoc merged :run-id (ling-run-id merged)))
        run         (mark-run-started! run* {:merged merged :agent-id agent-id
                                             :task task :scope scope :inst inst})
        wrapped-llm (wrap-llm-fn
                     (:llm-fn merged) state* abort? agent-id task
                     (wrap-opts merged base scope
                                (terminal-failure-handler
                                 {:run run :merged merged :state* state*
                                  :abort? abort? :inbox* inbox*})))
        merged'     (kernel-config {:merged merged :wrapped-llm wrapped-llm
                                    :inbox* inbox* :base base
                                    :agent-id agent-id :task task :scope scope})]
    (start-run-effects! {:merged merged :base base :state* state* :budget* budget*
                         :agent-id agent-id :project-id project-id :task task
                         :scope scope})
    (reset! watch* (watch-run! run (assoc merged :stall-ms (resolve-stall-ms merged))))
    (ledger/track-run! (assoc run :context (context-reader state* merged)) merged)
    (reset! future* (do (reset! (:thread-live* run) true)
                        (run-future merged' run budget*)))
    (attach-nats-inbox! run merged offer! finished?)
    {:session-id (:agent-id base)}))

(defn- loop-object
  "The IAgenticLoop over the loop's atoms (new-loop-atoms): every method is one
   line delegating to the calculation or boundary that answers it, the start
   and abort paths taking the instance (`this`) they act on."
  [{:keys [budget* state* result* abort? future* run* offer!] :as atoms}]
  (reify
    agentic/IAgenticLoop

    (start! [this start-config]
      (start-run! (assoc atoms :inst this) start-config))

    (abort! [this]
      (xs/abort-with! this {:killed-by :coordinator}))

    (session-state    [_this]      (:session @state*))
    (send-message!    [_this msg]  (send-reply (offer! msg) result*))
    (collect-response! [_this {:keys [timeout-ms] :or {timeout-ms 30000}}]
      (await-result result* timeout-ms))
    (cost             [_this]      (cost-report @state* @(:thread-live* @run*) @budget*))
    (transcript       [_this]      (vec (:transcript @state*)))
    (tool-results!    [_this _]    {:unsupported true})
    (hooks            [_this]      #{:cap/transparent :cap/multi-turn :cap/bb-runtime :cap/constraints
                                     :cap/inbox})
    (constrain!       [_this new-constraints]
      (let [answer (apply-constraints! budget* new-constraints)]
        (cond-> answer
          (not (:applied? answer)) (assoc :run-id (get-in @run* [:scope :run-id])))))

    snapshot/IResultSnapshot
    (last-result [_this]
      (when (realized? result*) @result*))

    xs/ICausedAbort
    (abort-with! [_this cause]
      (caused-abort! {:run* run* :state* state* :abort? abort? :future* future*
                      :result* result*}
                     cause))))

(defn make-bb-agentic-loop
  "Build an IAgenticLoop instance backed by `bb-ling/run-bb-ling`.

   The config's :budget (a TurnBudget atom, built by the factory or here from
   the config) is the ONE value the kernel, the request_turns tool and
   constrain! share; `cost` and the final result both project it.

   Every terminal shout of a run carries the run's :run-id: its chat-point
   run id when it records one, else a fresh uuid. The same id rides on the
   result as :ling-run-id, so the headless adapter's own completion shout
   names the same run and the two collapse downstream. Every shout also
   carries the config's :task-id / :kanban-task-id (build-spawn-config puts
   them there), so the one sense left after the collapse names the task
   whichever shout it kept.

   One loop per agent id: start! claims the id (hive-agent.loop.run-guard)
   and refuses, throwing, when another live loop holds it; finish-run!
   releases it. A message sent to a running loop (send-message!, the path a
   coordinator nudge takes) is queued in the run's inbox
   (hive-agent.loop.inbox) and injected as a user message at its next turn
   boundary; it never starts a second run. A loop that has not started or
   has ended answers {:sent? false} so the caller can start a run instead.

   abort! is a coordinator kill (exit-signal/abort-with! with
   {:killed-by :coordinator}): it ends the run at once with an :aborted
   exit and delivers the result, so a collector returns immediately."
  [config]
  (loop-object (new-loop-atoms config)))

;; =============================================================================
;; Factory — provider/model axis injection (LSP/ISP)
;; =============================================================================

(defn- resolve-source
  "Pure: pick the LlmFnSource ADT variant for a given factory invocation."
  [{:keys [provider]} cfg]
  (cond
    (some? (:llm-fn cfg)) (llm-fn-source :llm-fn/explicit)
    (some? provider)      (llm-fn-source :llm-fn/provider)
    :else                 (llm-fn-source :llm-fn/stub)))

(defn- resolve-spawn-tools
  "Resolve the OpenRouter tool schemas a bb-ling spawn should expose.
   Explicit `:tools` on the config wins; otherwise fall back to the named
   tool profile (`:tool-preset`, default `:default`). Returns nil when no
   tools resolve so tool-less spawns keep their existing behavior."
  [cfg]
  (or (seq (:tools cfg))
      (when-let [resolve! (requiring-resolve
                            'hive-agent.tools.profiles/resolve-tool-schemas)]
        (seq (resolve! (keyword (or (:tool-preset cfg) "default")))))))

(defn- sandbox-policy
  "The resolved sandbox Policy for this spawn, or nil when it runs unsandboxed.
   The spawn's :sandbox wins over the host default. Throws when a sandbox is
   asked for without an absolute root, so the spawn fails instead of running
   its tools unconfined."
  [cfg]
  ((requiring-resolve 'hive-agent.sandbox.policy/resolve-policy)
   (:sandbox cfg)
   ((requiring-resolve 'hive-agent.config/resolve-sandbox-default))
   (:cwd cfg)))

(defn- sandbox-visible-tools
  "TOOLS a model under POLICY can actually use: the native tier, plus the
   delegated tools the policy allowlists. Advertising the rest would only buy
   refusals."
  [policy tools]
  (if policy
    (let [native @(requiring-resolve 'hive-agent.tools.sandboxed/handlers)
          allowed (into (set (keys native)) (:sandbox/allow-tools policy))]
      (filter #(contains? allowed (get-in % [:function :name])) tools))
    tools))

(defn park-lineage-fn
  "A delay of the park-owner lineage of the spawn `cfg`
   (hive-agent.loop.park-owner/lineage): its ling id, its chat-point run, and
   every run above it in the chat-point store (a resume records its parent),
   each ancestor contributing the agent id it ran as. So a ling resumed
   under a new name (<id>-w-<await>-<n>, <id>-r<n>) still owns the awaiters
   its earlier runs created. Delayed: the store is read only when a park or
   an await create asks. A store that cannot answer yields the ids alone."
  [cfg]
  (let [{:keys [store run-id parent]} (:chat-point cfg)
        ling-id (:agent-id cfg)]
    (delay
      (park-owner/lineage ling-id run-id
                          (when (and store (:run-id parent))
                            (try (cp/ancestry store (:run-id parent))
                                 (catch Throwable t
                                   (log/debug t "[bb-agentic] chat-point ancestry unreadable"
                                              {:run-id run-id})
                                   nil)))))))

(defn aborted-tool-results

  "The tool results an aborted run answers TOOL-CALLS with: one canonical
   {:role \"tool\"} error per call, in call order, naming the abort, so the
   history stays well-formed while nothing runs. Pure."
  [tool-calls]
  (mapv (fn [tc]
          (let [id   (or (:id tc) (get tc "id"))
                name (or (get-in tc [:function :name]) (get-in tc ["function" "name"]) "unknown")]
            {:role         "tool"
             :tool_call_id (str id)
             :content      (str "Error: run aborted; tool call " name
                                " refused and not executed. The run was killed "
                                "(abort!), so no further tool call runs.")}))
        tool-calls))

(defn- bridge-resolver
  "A thunk answering the tool bridge's [make-context execute-tool-calls] pair.
   The vars are resolved on every call, not once per ling: a hot reload
   unloads the namespace and interns NEW vars, so a var captured at spawn
   keeps a running ling on the pre-reload code until it exits. When that
   resolution fails (a reload that did not compile leaves the bridge unloaded
   or its vars unbound), the thunk falls back to SPAWN-PAIR, the vars resolved
   at spawn, so a broken reload does not break running lings."
  [spawn-pair]
  (fn []
    (let [pair (try [(requiring-resolve 'hive-agent.tools.bridge/make-context)
                     (requiring-resolve 'hive-agent.tools.bridge/execute-tool-calls)]
                    (catch Throwable _bridge-reload-failed nil))]
      (if (and pair (every? #(and (var? %) (.isBound ^clojure.lang.Var %)) pair))
        pair
        spawn-pair))))

(defn- tool-ctx-args
  "The ToolContext args `make-tool-executor` derives from the spawn config `cfg`
   and its sandbox `policy`: the run's identity, its own model, provider and
   parent (so an await create stamps them on its owner and the successor keeps
   them), its budget and park cell, and the eval target."
  [cfg policy]
  {:cwd         (:cwd cfg)
   :agent-id    (:agent-id cfg)
   :ling-id     (:agent-id cfg)
   :project-id  (:project-id cfg)
   ;; The run's own model, provider and parent ride the ctx so
   ;; an await create stamps them on its owner and the successor
   ;; the resumer spawns keeps them.
   :model       (:model cfg)
   :provider    (let [p (:provider cfg)] (when (or (string? p) (keyword? p)) p))
   :parent      (:parent-id cfg)
   :run-id      (:ling-reap-run-id cfg)
   :allowed-tools (:allowed-tools cfg)
   :disallowed-tools (:disallowed-tools cfg)
   :sandbox     policy
   :budget      (:budget cfg)
   :park        (:park cfg)
   :lineage     (park-lineage-fn cfg)
   :awaiter-lookup (:awaiter-lookup cfg)
   ;; Arrival compression gene (:tool-output), off unless a map.
   :arrival-fn  (arrival/compressor cfg)
   :eval-target (or (:eval-target cfg)
                    ((requiring-resolve 'hive-agent.config/resolve-eval-target-default)))})

(defn- make-tool-executor
  "Build a `(fn [tool-calls] -> [tool-result-msgs])` over the hive-agent tool
   bridge, bound to a ToolContext derived from the spawn config and its
   sandbox POLICY (nil for none). Returns nil when the bridge is unavailable;
   provider->llm-fn then skips tool wiring.
   The config's :budget atom rides on the context so `request_turns` extends
   the very value the kernel reads. The eval target is the spawn's
   :eval-target, else the host default (hive-agent.config/resolve-eval-target-default),
   else the project nREPL for :cwd. The preassigned run id records JVMs
   launched by native bash for terminal-exit reaping.
   The bridge vars are resolved on every call (`bridge-resolver`), so a hot
   reload reaches a running ling.

   Todo fallback: when the spawn's :todo-derive (else AGENT_TODO_DERIVE) is on,
   the executor also derives a TODO list from the calls' outcomes for a model
   that never calls todo_write (hive-agent.todo.recorder). Off by default, and
   resolved late: a runtime without the recorder runs the bare executor.

   Abort: the config's :abort? atom is the run's own abort flag (the factory
   puts it there, the loop's abort! sets it). Once it is set the executor
   runs nothing and answers every call with aborted-tool-results, so a
   killed ling whose turn was already in flight cannot act any more."
  [cfg policy]
  (when-let [spawn-exec (requiring-resolve 'hive-agent.tools.bridge/execute-tool-calls)]
    (let [bridge-pair (bridge-resolver
                       [(requiring-resolve 'hive-agent.tools.bridge/make-context) spawn-exec])
          ctx-args    (tool-ctx-args cfg policy)
          abort?      (:abort? cfg)
          executor    (fn [tool-calls]
                        (if (and abort? @abort?)
                          (aborted-tool-results tool-calls)
                          (let [[make-ctx exec!] (bridge-pair)]
                            (vec (exec! (make-ctx ctx-args) tool-calls)))))]
      (try ((requiring-resolve 'hive-agent.todo.recorder/maybe-wrap-executor) executor cfg)
           (catch Throwable _ executor)))))



(defn spawn-system-message
  "The system message a provider-backed run sends first: the spawn's
   :preset-content (presets resolved by the host, joined with any
   :system-prompt by hive-agent.loop.spawn/build-spawn-config) through
   hive-agent.context.core/preset-system-message, with the run's cwd and the
   names of `tools` (the schemas the provider is given), the preset cut at
   the spawn's :preset-max-chars (nil = the context default). nil when the
   spawn carries no preset. Pure."
  [cfg tools]
  (context/preset-system-message
   {:preset-content (:preset-content cfg)
    :max-chars      (:preset-max-chars cfg)
    :cwd            (:cwd cfg)
    :tool-names     (seq (keep #(some-> (or (get-in % [:function :name]) (:name %)) str)
                               tools))}))

(defn send-presets?
  "Whether this spawn sends its preset to the model as the system message:
   the spawn's own :send-presets? when it says, else config.edn
   [:services :agent :send-presets?] > AGENT_SEND_PRESETS env var > false
   (hive-agent.config/resolve-send-presets). Off by default, so landing the
   preset path changes no ling until the operator switches it on. Read once
   per spawn, by build-llm-fn."
  [cfg]
  (if (some? (:send-presets? cfg))
    (boolean (:send-presets? cfg))
    (boolean (try ((requiring-resolve 'hive-agent.config/resolve-send-presets))
                  (catch Throwable _ false)))))

(defn- resolve-preset-max-chars
  "The spawn's :preset-max-chars, else config.edn
   [:services :agent :preset-max-chars] > AGENT_PRESET_MAX_CHARS env var,
   else context/default-preset-max-chars. 0 disables the cap."
  [cfg]
  (or (:preset-max-chars cfg)
      (try ((requiring-resolve 'hive-agent.config/resolve-preset-max-chars))
           (catch Throwable _ nil))
      context/default-preset-max-chars))

(defn preset-size-line
  "The one log line a spawn writes about the system text it sends: its
   characters, the preset characters before any cut, whether it was cut and
   the preset names when the spawn knows them. Pure."
  [cfg system-message]
  (let [{:keys [chars preset-chars cut?]} (meta system-message)]
    {:agent-id     (:agent-id cfg)
     :presets      (some-> (:presets cfg) seq vec)
     :chars        (or chars (count (str (:content system-message))))
     :preset-chars preset-chars
     :max-chars    (:preset-max-chars cfg)
     :cut?         (boolean cut?)}))

(defn- tool-primer
  "The tool primer (hive-agent.context.primer) for this spawn's TOOLS, or nil
   when it is disabled, cannot be built, or the spawn has no tools to prime.
   Never throws."
  [cfg tools]
  (when (seq tools)
    (try
      ((requiring-resolve 'hive-agent.context.primer/for-spawn)
       cfg (vec (keep #(some-> (or (get-in % [:function :name]) (:name %)) str) tools)))
      (catch Throwable t
        (log/warn t "[bb-agentic] tool primer not built; spawn continues without it")
        nil))))

(defn with-primer
  "System message M (or none) with PRIMER's text appended; the primer alone
   when M is nil. Metadata gains :primer/version, :primer/tokens and
   :primer/memory-ids. M unchanged when PRIMER is nil. Pure."
  [m primer]
  (if-not primer
    m
    (let [content (if m (str (:content m) "\n\n---\n\n" (:text primer)) (:text primer))]
      (with-meta {:role "system" :content content}
        (assoc (or (meta m) {})
               :chars (count content)
               :primer/version (:version primer)
               :primer/tokens (:tokens primer)
               :primer/sources (:sources primer)
               :primer/memory-ids (:memory-ids primer)
               :primer/kinds (:kinds primer)
               :primer/memory-backend (:memory-backend primer))))))

(defn- log-system-message!
  "Log the size of the system message M a spawn sends, with the primer
   version, sources, memory ids and memory backend it carries; a cut preset
   logs at warn. Logged once per spawn (build-llm-fn runs once)."
  [cfg m]
  (let [line (merge (preset-size-line cfg m)
                    (select-keys (meta m) [:primer/version :primer/tokens :primer/sources
                                           :primer/memory-ids :primer/kinds
                                           :primer/memory-backend]))]
    (if (:cut? line)
      (log/warn "[bb-agentic] preset system message CUT to the bound" line)
      (log/info "[bb-agentic] system message" line))))

(defn- spawn-preset
  "The preset system message of a spawn, or nil when the rollout switch is off
   (send-presets?) or the spawn has no preset."
  [cfg tools]
  (when (send-presets? cfg)
    (spawn-system-message (assoc cfg :preset-max-chars (resolve-preset-max-chars cfg)) tools)))

(defn- fresh-spawn?
  "True when the spawn starts a new conversation: no chat-point seed history
   (a resumed or forked run continues the history it recorded)."
  [cfg]
  (empty? (get-in cfg [:chat-point :seed-history])))

(defn unprimed-recorder
  "RECORDER fed each history with the primed system message SENT put back to
   the PRESET message it was built from (dropped when there was no preset),
   so the recorded run holds the conversation, never the spawn-time primer,
   and a resumed or forked run is not primed from its history. RECORDER
   itself when nothing was primed. Pure."
  [recorder sent preset]
  (if (or (nil? recorder) (= sent preset))
    recorder
    (fn [history turn]
      (recorder (into [] (keep #(if (= % sent) preset %)) history) turn))))

(defn- spawn-preset-message!
  "{:system-message :on-history} of this spawn. The preset part is sent only
   when the rollout switch is on (send-presets?) and the spawn has one; the
   tool primer (on by default, see hive-agent.context.primer/enabled?) is
   appended on a FRESH spawn only, never on a resumed or forked one, and is
   kept out of the chat-point record (`unprimed-recorder`)."
  [cfg tools]
  (let [preset (spawn-preset cfg tools)
        m      (cond-> preset (fresh-spawn? cfg) (with-primer (tool-primer cfg tools)))]
    (when m (log-system-message! cfg m))
    {:system-message m
     :on-history     (unprimed-recorder (get-in cfg [:chat-point :recorder]) m preset)}))

(defn- provider-call-params
  "The provider call params a spawn's model, credentials and tools go to
   provider->llm-fn as: the config's own model, key, temperature, provider,
   profile, auth-mode and effort keys, with the resolved tool schemas. Pure."
  [cfg tools]
  (assoc (select-keys cfg [:model :api-key :llm-cred :temperature :max_tokens
                           :provider :profile :auth-mode :effort])
         :tools (vec tools)))

(defn- provider-call-opts
  "The provider->llm-fn options a spawn carries: its identity and run id, its
   retry budget, the system message (preset, plus the tool primer on a fresh
   spawn), the chat-point seed history and recorder, the progress shout port,
   and the optional credential source, requested/available models and LLM
   deadline when the config names them."
  [cfg tools shout-fn]
  (cond-> (merge {:agent-id     (:agent-id cfg)
                  :run-id       (:ling-reap-run-id cfg)
                  :max-retries  (:llm-retries cfg)
                  :seed-history (get-in cfg [:chat-point :seed-history])
                  :progress-fn  (fn [data]
                                  (safe-shout shout-fn (:agent-id cfg) :progress data))}
                 (spawn-preset-message! cfg tools))
    (contains? cfg :credential-source)
    (assoc :credential-source (:credential-source cfg))
    (some? (:requested-model cfg))
    (assoc :requested-model (:requested-model cfg))
    (seq (:available-models cfg))
    (assoc :available-models (vec (:available-models cfg)))
    ;; The spawn's own LLM call deadline (ms; 0 = none), else the host's
    ;; (bb-provider/chat-with-retry!).
    (contains? cfg :llm-deadline-ms)
    (assoc :llm-deadline-ms (:llm-deadline-ms cfg))))

(defn- provider-llm-fn
  "The provider-backed llm-fn of a spawn: its sandbox policy, the tool schemas
   the model may use, a bridge-backed executor when there are any, and the
   provider call configured from CFG. Boundary (the executor runs tools)."
  [provider cfg]
  (let [policy   (sandbox-policy cfg)
        tools    (seq (sandbox-visible-tools policy (resolve-spawn-tools cfg)))
        executor (when tools (make-tool-executor cfg policy))]
    (bb-provider/provider->llm-fn
     provider
     (provider-call-params cfg tools)
     executor
     (provider-call-opts cfg tools (:shout-fn cfg)))))

(defn- build-llm-fn
  "Dispatch on LlmFnSource ADT, pull the right `:llm-fn` builder. For the
   provider source, resolve tool schemas + a bridge-backed executor so the
   bb-ling loop can actually execute tool_calls (clojure_eval, bash, …) and
   feed results back. Retry/agent identity flow to provider->llm-fn; the
   routed :auth-mode rides the params so the provider bills that credential.
   An explicit llm-fn is wrapped by hive-agent.loop.chat-point.explicit so its
   history reaches the chat-point recorder too.

   Spawn path of the auth-recovery rail: every call, the first included,
   runs through the resilience railway, so a ling whose first call 4xxs on a
   stale OAuth credential reloads it once and retries before the run is
   marked error. The recovery's progress line goes out through the run's
   own shout port (:shout-fn), as a :progress shout. An injected
   :credential-source (an ICredentialSource, or nil to disable) reaches the
   railway unchanged."
  [source provider cfg]
  (adt-case LlmFnSource source
    :llm-fn/explicit  (cp-explicit/record-explicit (:llm-fn cfg)
                                                   (get-in cfg [:chat-point :recorder]))
    :llm-fn/provider  (provider-llm-fn provider cfg)
    :llm-fn/stub      (fn stub-llm [_ _]
                        {:content "[bb-ling stub: no provider/llm-fn injected]"})))

(defn- with-chat-point
  "CFG for LING-ID with the chat-point PLAN folded in: the agent id, a stable
   JVM-reap run id, the plan and its start turn, and (a resumed run that
   recorded nothing) the task it recorded when CFG names none."
  [cfg ling-id plan]
  (cond-> (assoc cfg :agent-id ling-id
                 :ling-reap-run-id (or (:run-id plan)
                                       (str (java.util.UUID/randomUUID))))
    plan (assoc :chat-point plan :start-turn (:start-turn plan))
    (and plan (:resume-task plan) (str/blank? (str (:task cfg))))
    (assoc :task (:resume-task plan))))

(defn- with-shared-atoms
  "CFG with the run's shared atoms: the turn budget (the ONE atom the kernel,
   the request_turns tool and constrain! share), the park cell and the abort
   flag, each built here when the spawn names none. Pure."
  [cfg]
  (assoc cfg
         :budget (or (:budget cfg) (atom (budget-from-config cfg)))
         :park   (or (:park cfg) (atom nil))
         :abort? (or (:abort? cfg) (atom false))))

(defn- factory-config
  "CFG prepared for one spawn of LING-ID: its chat point, the hivemind judge's
   ask-fn and its shared atoms, in the order that matters (a continued run's
   lease starts where its parent stopped). Pure."
  [cfg ling-id]
  (let [plan (chat-point-setup cfg)]
    (-> cfg
        (with-chat-point ling-id plan)
        ask-port/with-ask-fn
        with-shared-atoms)))

(defn make-bb-loop-factory
  "Return a `(fn [ling-id config] -> IAgenticLoop)`.

   Two-axis composition:
     - Algorithm axis : this factory + run-bb-ling kernel
     - Provider axis  : :provider option (any ILLMProvider, incl. LLMRouter)

   Per-spawn precedence is enforced via the LlmFnSource ADT: closed,
   exhaustive, no `or` cascade.

   The turn budget is built HERE, before the llm-fn, so the tool executor's
   context and the kernel share one atom. Its lease spec gets the hivemind
   judge's :ask-fn here too (hive-agent.loop.budget.ask-port), bound to this
   ling's :agent-id, :parent-id and :project-id; off-host there is none and
   the judge falls through to policy.

   Chat points (hive-agent.loop.chat-point) are set up here too, before the
   budget, because a continued run's lease starts where its parent stopped.
   A stable JVM-reap run id is assigned before constructing the tool executor.
   Spawn config keys:
     :resume             {:run-id str :at {:seq n}|{:turn t}|nil :prompt str?
                          :notice? bool? :reason str?}: continue that run's
                         conversation from that point (its tip by default).
                         With :prompt, a branch asking something new.
                         Unsupported for an explicit :llm-fn: its calls are
                         recorded (hive-agent.loop.chat-point.explicit), but
                         no seed history can reach an opaque fn.
     :chat-run-id        this run's chat-point id (default: a fresh uuid);
                         not :run-id, which names the swarm's wave run
     :chat-point-store   an IChatPointStore (default:
                         hive-agent.config/resolve-chat-point-store)
     :chat-points?       false opts out of recording"
  ([] (make-bb-loop-factory {}))
  ([{:keys [provider] :as opts}]
   (fn factory [ling-id cfg]
     (let [cfg    (factory-config cfg ling-id)
           source (resolve-source opts cfg)
           llm-fn (build-llm-fn source provider cfg)]
       (make-bb-agentic-loop
        (assoc cfg
               :max-turns (budget/limit @(:budget cfg))
               :llm-fn    llm-fn))))))

;; =============================================================================
;; Contracts — the pure projections every ling turn runs through
;; =============================================================================

;; Inbound is permissive: an LLM response is a foreign value and the classifier
;; must survive whatever arrives. Outbound is tight: each of these projections
;; feeds a lane (piggyback text, session state, exit shout) where a nil or a
;; wrong-typed value shows up far from here.
(m/=> classify-response
      [:=> [:cat [:maybe :map]] [:map [:adt/variant :keyword]]])

(m/=> render-progress
      [:=> [:cat [:map [:adt/variant :keyword]] [:maybe :map] :any] :string])

(m/=> render-exchange
      [:=> [:cat [:maybe :map] [:maybe :map] :any] :string])

;; An unmapped variant resolves to :session/errored, never :session/done — so
;; the return type is a keyword, always, and never nil.
(m/=> outcome->session-kw [:=> [:cat [:maybe :keyword]] :keyword])

(m/=> enrich-result
      [:=> [:cat [:maybe :map] [:maybe :map]]
       [:map [:outcome-variant :any] [:turns :int] [:tool-calls-made :int]]])

(m/=> kernel-opts [:=> [:cat [:maybe :map]] :map])
(m/=> truncation-notice [:=> [:cat :map :int :any]
                         [:map [:message :string] [:turn :int]
                          [:reason [:= :llm/output-limit]]
                          [:stage [:= :continuing]]
                          [:termination {:optional true} :nil]]])
(m/=> truncation-shouter [:=> [:cat [:maybe ifn?] :any :any [:maybe :map]] ifn?])
