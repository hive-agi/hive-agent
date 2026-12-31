(ns hive-agent.loop.core
  "In-process agentic loop with optional KG-Compression.

   v0.2.0: Raw message accumulation (linear context growth)
   v0.3.0: KG-Compression FSM between turns (constant context size)
   v0.4.0: IAgenticLoop integration — abort-flag, message-queue, cost tracking

   Core loop: build context → call LLM provider → execute tools →
              [KG-compress OR append raw] → loop

   Mode selection via :kg-compress? flag:
   - true (default):  v0.3.0 KG-Compression FSM between turns
   - false:           v0.2.0 behavior, backward compatible

   v0.5.0: Multi-provider LLM router (Anthropic OAuth + OpenRouter)
   v0.6.0: hive-di config resolution + preset-driven tool DI
   v0.7.0: LLMRouter injected via :llm-router (DIP). Defaults to a
           back-compat shim around the deprecated singleton.

   This is the implementation that hive-mcp's requiring-resolve
   stubs delegate to."
  (:require [hive-agent.loop.schema :as schema]
            [malli.core :as m]
            [hive-agent.loop.io :as io]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.retry :as retry]
            [hive-agent.loop.hooks :as hooks]
            [hive-agent.loop.context-strategy :as context-strategy]
            [hive-agent.loop.drive :as drive]
            [hive-agent.loop.init :as init]
            [hive-agent.loop.session.lifecycle :as session]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.turn :as turn]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.boundary :as boundary]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.budget.plea :as plea]))

(declare call-llm-once call-llm execute-tools emit-transcript-event! record-turn!)

(declare shim-logged? resolve-llm-router resolve-base-config resolve-transcript-store jsonl-sidechain-opt-in? create-kg-store seed-kg! init-loop-context finalize-outcome)

(declare next-messages-raw next-messages-compressed)

(declare aborted? accumulate-cost! record-transcript! drain-message-queue)

(declare default-llm-retry-opts classify-llm-error calculate-retry-delay)

(declare generate-agent-id ensure-kg-dir! write-turn-metadata! assistant-message has-tool-calls? log-turn log-compression)

;; =============================================================================
;; Context Strategy: Raw Accumulation (v0.2.0)
;; =============================================================================

;; =============================================================================
;; Context Strategy: KG-Compression (v0.3.0)
;; =============================================================================

;; =============================================================================
;; Abort / Cost / Transcript Hooks (v0.4.0)
;; =============================================================================

;; =============================================================================
;; LLM Router Resolution (v0.7.0 DIP)
;; =============================================================================

;; =============================================================================
;; Loop Initialization (SLAP: mechanism layer)
;; =============================================================================

;; =============================================================================
;; LLM Error Classification & Retry (v0.8.0)
;; =============================================================================

;; =============================================================================
;; Single Turn Execution (SLAP: mechanism layer)
;; =============================================================================

;; =============================================================================
;; Core Agent Loop (SLAP: intent layer — reads like a story)
;; =============================================================================

(declare loop-outcome loop-outcome? constraint-check constraint-check? outcome->result-map check-constraints)

(def LoopOutcome hive-agent.loop.outcomes/LoopOutcome)

(def ConstraintCheck hive-agent.loop.outcomes/ConstraintCheck)

(defn- new-lease
  "The TurnBudget a run of OPTS starts with. Without a :turn-budget it keeps its
   pre-lease shape: a wall at :max-turns, no wrap-up. Pure."
  [{:keys [turn-budget]} {:keys [max-turns model]}]
  (budget/initial (merge {:max-turns (or (:initial turn-budget) max-turns)
                          :model     model
                          :wrap-up?  false}
                         (dissoc turn-budget :initial))))

(defn- new-run
  "What stays the same for a run of OPTS (hive-agent.loop.drive): its resolved
   context, the caller's hooks, and the ONE budget atom that the loop's limit,
   the request_turns tool, a grant and a loan all read and write."
  [opts]
  (let [context (init-loop-context opts)
        budget* (or (:budget opts) (atom (new-lease opts context)))]
    (merge (select-keys opts [:abort-flag :message-queue :cost-atom :transcript-log
                              :constraints-atom :run-id :effort :allowed-tools :disallowed-tools])
           context
           {:strategy (or (:strategy opts) :default)
            :clock    (or (:clock opts) tb/steady-clock)
            :budget*  budget*
            :finalize (fn [outcome]
                        (assoc (finalize-outcome
                                outcome
                                (merge (select-keys context [:agent-id :kg-compress? :store :sidechain])
                                       (select-keys opts [:cost-atom])))
                               :budget (budget/summary @budget*)))})))

(defn run-agent
  "Run a multi-turn agentic loop.

   Arguments (map):
     :task           Task description string (required)
     :model          OpenRouter model ID (default: from AGENT_DEFAULT_MODEL env)
     :project-id     Project ID for memory scoping (optional)
     :max-turns      Initial turn grant (default: 250, env: AGENT_MAX_TURNS)
     :turn-budget    Lease spec {:initial :hard-cap :max-extensions :judge :wrap-up?}
                     (hive-agent.loop.budget). With it the run can be extended:
                     by the model through the request_turns tool, by the judge
                     at exhaustion, or by constrain!. Without it the run has
                     the pre-lease behaviour: :max-turns is a wall, no wrap-up.
     :budget         An existing TurnBudget atom to share (overrides the two above)
     :on-lease       (fn [budget*]) called once with the run's TurnBudget atom
     :time-budget-ms Wall-clock budget in ms (hive-agent.loop.time-budget),
                     bounded by :time-ceiling-ms. Once it is spent one tool-less
                     call reports and the run ends with :time-budget? true
     :clock          0-arity ms the lease counts in (default
                     time-budget/steady-clock)
     :parent-id      Who the run answers to. While it runs, its lease is on the
                     live ledger (hive-agent.loop.budget.ledger) under :agent-id,
                     so it can lend, borrow and take an `ss grant`
     :preset-content System prompt preset string (optional)
     :preset         Tool preset name (default: \"default\", env: AGENT_PRESET)
     :tools          Tool definitions override (optional, overrides preset)
     :api-key        OpenRouter API key override (optional)
     :kg-compress?   Per-turn KG-Compression (default: false, env: AGENT_KG_COMPRESS,
                     config [:services :agent :kg-compress]). Off by default on
                     measurement: raw history 6/20 vs per-turn KG 0/20 (fe61125),
                     and KG 0/27 on the 2026-09-24 model grid.
     :context-strategy History strategy: \"raw\" (default), \"epoch\" or \"kg\".
                     An explicit :context-strategy wins over :kg-compress?.
     :token-budget   Token budget for KG reconstruction (default: 6000, env: AGENT_TOKEN_BUDGET)
     :files          Vector of file paths relevant to task (optional)
     :cwd            Working directory for file resolution (optional)
     :strategy       Loop strategy keyword (default: :default). Dispatches
                     `hive-agent.loop.strategy/response->event`.

   v0.4.0 IAgenticLoop hooks (all optional, backward-compatible):
     :abort-flag      volatile boolean, checked at top of each turn
     :message-queue   core.async channel, drained between turns
     :cost-atom       atom for cost accumulation {:total-cost-usd 0.0 ...}
     :transcript-log  atom vec, appended with each message
     :constraints-atom atom {:max-turns N :max-cost-usd N}

   v0.7.0 DIP:
     :llm-router     Any object satisfying `ILLMProvider`.

   The turns themselves are hive-agent.loop.drive's.

   Returns:
     {:result          \"final assistant text\"
      :turns           N
      :tool-calls-made N
      :kg-path         \"/tmp/agent-...\"
      :kg-stats        {...}  ;; only when kg-compress? is true
      :budget          {:initial :granted :used :hard-cap :extensions}
      :aborted?        bool   ;; true if abort-flag was set}"
  [opts]
  {:pre [(some? (:task opts))]}
  (let [{:keys [agent-id budget* clock] :as run} (new-run opts)]
    (try
      (boundary/start-clock! budget* clock opts)
      (when-let [on-lease (:on-lease opts)] (on-lease budget*))
      ;; An abort that came first has set the flag: nothing stays registered.
      (ledger/track-run! {:agent-id  agent-id
                          :budget*   budget*
                          :finished? (or (:abort-flag opts) (atom false))}
                         opts)
      (session/start! (merge (select-keys run [:agent-id :model :kg-compress?])
                             {:max-turns  (budget/limit @budget*)
                              :task       (:task opts)
                              ;; partitions the transcript store this event creates
                              :project-id (:project-id opts)}))
      (drive/drive! run (:init-messages run))
      (finally
        (ledger/deregister! agent-id budget*)
        (plea/withdraw! budget*)))))

(defn generate-agent-id [& args]
  (apply io/generate-agent-id args))

(defn- ensure-kg-dir! [& args]
  (apply io/ensure-kg-dir! args))

(defn- write-turn-metadata! [& args]
  (apply io/write-turn-metadata! args))

(defn- assistant-message [& args]
  (apply io/assistant-message args))

(defn- has-tool-calls? [& args]
  (apply io/has-tool-calls? args))

(defn- log-turn [& args]
  (apply io/log-turn args))

(defn- log-compression [& args]
  (apply io/log-compression args))

(def loop-outcome hive-agent.loop.outcomes/loop-outcome)

(def loop-outcome? hive-agent.loop.outcomes/loop-outcome?)

(def constraint-check hive-agent.loop.outcomes/constraint-check)

(def constraint-check? hive-agent.loop.outcomes/constraint-check?)

(def check-constraints hive-agent.loop.outcomes/check-constraints)

(def outcome->result-map hive-agent.loop.outcomes/outcome->result-map)

(def ^:private default-llm-retry-opts hive-agent.loop.retry/default-llm-retry-opts)

(defn- classify-llm-error [& args]
  (apply retry/classify-llm-error args))

(defn- calculate-retry-delay [& args]
  (apply retry/calculate-retry-delay args))

(defn aborted? [& args]
  (apply hooks/aborted? args))

(defn- accumulate-cost! [& args]
  (apply hooks/accumulate-cost! args))

(defn- record-transcript! [& args]
  (apply hooks/record-transcript! args))

(defn- drain-message-queue [& args]
  (apply hooks/drain-message-queue args))

(defn- next-messages-raw [& args]
  (apply context-strategy/next-messages-raw args))

(defn- next-messages-compressed [& args]
  (apply context-strategy/next-messages-compressed args))

(def ^:private shim-logged? hive-agent.loop.init/shim-logged?)

(defn- resolve-llm-router [llm-router]
  (init/resolve-llm-router llm-router))

(defn- resolve-base-config []
  (init/resolve-base-config))

(defn- resolve-transcript-store [agent-id]
  (init/resolve-transcript-store agent-id))

(defn- jsonl-sidechain-opt-in? []
  (init/jsonl-sidechain-opt-in?))

(defn- create-kg-store [kg-compress? kg-path]
  (init/create-kg-store kg-compress? kg-path))

(defn- seed-kg! [store kg-compress? task files project-id]
  (init/seed-kg! store kg-compress? task files project-id))

(defn- init-loop-context [opts]
  (init/init-loop-context opts))

(defn- finalize-outcome [outcome opts]
  (init/finalize-outcome outcome opts))

(defn- call-llm-once [& args]
  (apply turn/call-llm-once args))

(defn- call-llm [& args]
  (apply turn/call-llm args))

(defn- execute-tools [& args]
  (apply turn/execute-tools args))

(defn- emit-transcript-event! [& args]
  (apply turn/emit-transcript-event! args))

(defn- record-turn! [& args]
  (apply turn/record-turn! args))

;; =============================================================================
;; Contracts — the loop's outer boundary
;; =============================================================================

;; The schemas existed; the contract did not, so nothing ever checked that a
;; caller's config or the run's own result matched them. RunConfig is OPEN
;; (callers legitimately carry :agent-id, :run-id, provider extras) and
;; RunResult keeps its closed discriminator set: a consumer that does not
;; recognise a new ending key reads a truncated run as a success.
(m/=> run-agent [:=> [:cat schema/RunConfig] schema/RunResult])
