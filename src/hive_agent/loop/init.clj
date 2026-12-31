(ns hive-agent.loop.init
  (:require [hive-agent.config :as config]
            [hive-agent.context.core :as context]
            [hive-agent.kg.global-bridge :as global-bridge]
            [hive-agent.kg.store :as kg-store]
            [hive-agent.llm.protocol :as llm-proto]
            [hive-agent.llm.router :as llm]
            [hive-agent.loop.events.bridge :as loop-events]
            [hive-agent.loop.outcomes :as outcomes :refer [LoopOutcome outcome->result-map]]
            [hive-agent.loop.transcript :as transcript]
            [hive-agent.tools.profiles :as profiles]
            [hive-dsl.result :as r]
            [hive-contracts.agent.ports :as agentic-proto]
            [taoensso.timbre :as log]
            [hive-agent.loop.io :as io :refer [generate-agent-id ensure-kg-dir!]]
            [clojure.string :as str]))

(declare shim-logged? resolve-llm-router resolve-base-config resolve-transcript-store jsonl-sidechain-opt-in? create-kg-store seed-kg! init-loop-context finalize-outcome)

(defonce shim-logged? (atom false))

(defn resolve-llm-router
  "Resolve the `ILLMProvider` to use for this run.

   If `llm-router` is provided, return it unchanged (happy path — full DI).
   Otherwise emit a one-time deprecation log and return a thin wrapper that
   delegates to the back-compat singleton shim in `hive-agent.llm.router`.

   This keeps old callers working while downstream steps migrate to full DI."
  [llm-router]
  (or llm-router
      (do
        (when (compare-and-set! shim-logged? false true)
          (log/warn
           "[loop/core] run-agent called without :llm-router — using back-compat shim."
           "Pass :llm-router (LLMRouter started via hive-dsl.lifecycle/start!) to silence this."))
        (reify llm-proto/ILLMProvider
          (chat-completion [_ params] (llm/chat-completion params))
          (chat-completion-stream [_ params] (llm/chat-completion-stream params))))))

(defn resolve-base-config
  "Resolve agent config from env + hive-di defaults. Pure-ish (reads env).

   The fallback map is the LAST-RESORT default, used only when config
   resolution itself fails, so it must agree with `config/AgentLoopConfig`.
   It said `:kg-compress true` while the declared default said false, which
   would have handed a broken-config deployment the strategy the measurement
   rejected."
  []
  (let [result (config/resolve-AgentLoopConfig)]
    (if (r/ok? result)
      (:ok result)
      {:model (config/resolve-default-model) :max-turns 250
       :kg-compress false :context-strategy "raw"
       :token-budget 6000 :preset "default"})))

(defn resolve-transcript-store
  "Resolve ITranscriptStore via hive-di. Returns nil on failure."
  [agent-id]
  (try
    (let [res ((requiring-resolve 'hive-agent.config/resolve-transcript-store)
               {:agent-id agent-id})]
      (if (and (map? res) (contains? res :ok)) (:ok res) res))
    (catch Throwable _ nil)))

(defn register-transcript-store!
  "Publish the loop's ITranscriptStore into the transcript registry under
   `agent-id`, after passing it through the registered store decorators.
   Returns the store the loop must use: the store already registered for
   `agent-id` (decorated when it was registered), the newly decorated store,
   or nil when a decorator REFUSED it (then nothing is registered and the
   agent is marked refused).

   Contract: no-op when `agent-id` or `store` is nil. Never throws. When the
   registry namespace cannot be loaded and no decorator is registered, the
   store is returned as before; with decorators registered, any failure
   answers nil so a plain store never bypasses them."
  [agent-id store]
  (if (and agent-id store)
    (try
      (let [get-store (requiring-resolve 'hive-agent.loop.transcript.handlers/get-store)
            register! (requiring-resolve 'hive-agent.loop.transcript.handlers/register-store!)
            decorate  (requiring-resolve 'hive-agent.loop.transcript.handlers/decorate-store)]
        (or (get-store agent-id)
            (let [res (decorate agent-id nil store)]
              (when (r/ok? res)
                (register! agent-id (:ok res))
                (:ok res)))))
      (catch Throwable registry-failed
        (let [decs (try ((requiring-resolve 'hive-agent.loop.transcript.decorators/store-decorators))
                        (catch Throwable _decorators-unloadable-means-none nil))]
          (log/warn "[init] transcript registry unavailable"
                    {:agent-id agent-id :class (.getName (class registry-failed))
                     :decorators (count decs)})
          (when (empty? decs) store))))
    store))

(defn jsonl-sidechain-opt-in?
  "JSONL sidechain is now opt-in via env var. Datahike/datalevin ITranscriptStore
   is authoritative; the /tmp/hive-transcripts file writer remains only for
   legacy compatibility (older tools scraping JSONL by path)."
  []
  (let [v (System/getenv "AGENT_TRANSCRIPT_STORE")]
    (contains? #{"jsonl" "jsonl-legacy"}
               (some-> v clojure.string/lower-case))))

(defn create-kg-store
  "Create persistent KG via the configured backend when compressing, atom otherwise."
  [kg-compress? kg-path]
  (if kg-compress?
    (let [backend (config/resolve-kg-backend)]
      (try
        (kg-store/create-store {:backend backend
                                :db-path (str kg-path "/conv-kg")})
        (catch Exception e
          (println (format "[loop] %s unavailable, falling back to atom: %s"
                           (name backend) (.getMessage e)))
          (kg-store/create-store))))
    (kg-store/create-store)))

(defn seed-kg!
  "Seed per-agent KG from global KG. No-ops when not compressing."
  [store kg-compress? task files project-id]
  (when kg-compress?
    (try
      (global-bridge/seed-from-global!
       store {:task task :files files :project-id project-id})
      (catch Exception e
        (println (format "[loop] Global KG seeding failed: %s" (.getMessage e)))
        0))))

(defn resolve-context-strategy
  "Which context strategy this run uses: :raw, :kg, :epoch, :mask or :acon.

   Precedence, and the order is load-bearing:

     1. an explicit :context-strategy on the run
     2. an explicit :kg-compress? on the run
     3. :context-strategy from config
     4. :kg-compress from config

   2 must outrank 3. Before the default flipped, config said `kg-compress
   true` and nothing said `context-strategy`, so the two could not disagree.
   Now config says \"raw\", and a caller that asks for `:kg-compress? true`
   (a bench arm, a ling pinned to the old behaviour) would be silently handed
   raw history if config's strategy outranked it: the run would measure, and
   report, something nobody asked for."
  [{:keys [strategy kg-compress? config-strategy config-kg-compress]}]
  (let [named (fn [s] (let [k (some-> s keyword)]
                        (when (contains? #{:raw :kg :epoch :mask :acon} k) k)))]
    (or (named strategy)
        (when (some? kg-compress?) (if kg-compress? :kg :raw))
        (named config-strategy)
        (if config-kg-compress :kg :raw))))

(defn init-loop-context
  "Initialize all resources for run-agent: config resolution, store creation,
   KG seeding, context building. Returns a map of resolved values.

   The resolved ITranscriptStore is registered under `agent-id` before the
   loop runs, so the `:transcript-ensure-store!` effect reuses it instead of
   opening a second handle on the same backing directory.

   `:tool-output`, when a map, turns on arrival compression of tool results with
   those parameters over hive-agent.compress.tool-output's starting levels; it
   travels in compress-opts.

   `:mask`, when a map, holds the :mask strategy's parameters over
   hive-agent.compress.mask/default-params; it travels in compress-opts.

   `:context-window` (the window the strategy believes in) and `:model-window`
   (the model's real window) travel in compress-opts when positive integers, as
   the denominator of window-fraction triggers
   (hive-agent.loop.context-strategy/effective-window). Neither reaches the
   model call.

   SLAP: mechanism layer, called once at loop start, never during turns."
  [{:keys [task model provider project-id max-turns preset-content preset tools api-key
           kg-compress? token-budget files cwd agent-id sliding-window-size
           sidechain-transcript llm-router transcript-store fallback-models
           context-strategy epoch tool-output mask context-window model-window acon
           effort]}]
  (let [base-config         (resolve-base-config)
        model               (or model (:model base-config))
        effort              (when (some? effort)
                              ((requiring-resolve 'hive-agent.llm.reasoning/canonical-effort)
                               effort))
        max-turns           (or max-turns (:max-turns base-config) 250)
        ;; Strategy first, then the flag DERIVED from it, so the two can never
        ;; disagree downstream. The caller's own :kg-compress? is consumed by
        ;; resolve-context-strategy, where it outranks config (see its docstring).
        strategy            (resolve-context-strategy
                             {:strategy           context-strategy
                              :kg-compress?       kg-compress?
                              :config-strategy    (:context-strategy base-config)
                              :config-kg-compress (:kg-compress base-config)})
        ;; :epoch keeps the KG store and the seeding that :kg gets; only the
        ;; REBUILD is deferred to a boundary, so the facts must still be there.
        kg-store?           (contains? #{:kg :epoch} strategy)
        token-budget        (or token-budget (:token-budget base-config) 6000)
        sliding-window-size (or sliding-window-size
                                (:sliding-window-size base-config) 5)
        router              (resolve-llm-router llm-router)
        preset-key          (keyword (or preset (:preset base-config) "default"))
        agent-id            (or agent-id (generate-agent-id))
        sidechain           (or sidechain-transcript
                                (when (jsonl-sidechain-opt-in?)
                                  (transcript/make-jsonl-transcript agent-id)))
        ;; The decorated store, or nil when a store decorator refused it.
        tstore              (register-transcript-store!
                             agent-id
                             (or transcript-store (resolve-transcript-store agent-id)))
        kg-path             (ensure-kg-dir! agent-id)
        tool-schemas        (or tools (profiles/resolve-tool-schemas preset-key))
        store               (create-kg-store kg-store? kg-path)
        _                   (seed-kg! store kg-store? task files project-id)
        compress-opts       {:task                task
                             :effort              effort
                             :preset-content      preset-content
                             :token-budget        token-budget
                             :transcript-store    tstore
                             :agent-id            agent-id
                             :sliding-window-size sliding-window-size
                             :context-strategy    strategy
                             :epoch               epoch
                             :epoch-state         (atom {:last-boundary 0})
                             :tool-output         (when (map? tool-output) tool-output)
                             :mask                (when (map? mask) mask)
                             :context-window      (when (pos-int? context-window) context-window)
                             :model-window        (when (pos-int? model-window) model-window)
                             :acon/summariser     (:summariser acon)
                             :acon/guideline      (:guideline acon)}
        tool-name-set       (set (map #(get-in % [:function :name]) tool-schemas))
        init-messages       (context/build-context
                             {:task           task
                              :preset-content preset-content
                              :project-id     project-id
                              :cwd            cwd
                              :token-budget   token-budget
                              :tool-names     tool-name-set})]
    {:model            model
     :max-turns        max-turns
     :kg-compress?     kg-store?
     :context-strategy strategy
     :router           router
     :agent-id         agent-id
     :provider         provider
     :api-key          api-key
     :sidechain        sidechain
     :kg-path          kg-path
     :tool-schemas     tool-schemas
     :store             store
     :compress-opts    compress-opts
     :init-messages    init-messages
     :cwd              cwd
     :fallback-models  fallback-models}))

(defn snapshot-cost
  "One-shot deref of `cost-atom` for use at the finalize-outcome boundary.

   Boundary: this is the *only* place in the loop pipeline that sniffs the
   live cost atom — keeps CPPB Boundary discipline so handlers never reach
   into ambient state. Returns nil when no atom is present."
  [cost-atom]
  (when cost-atom @cost-atom))

(defn snapshot-transcript-path
  "One-shot read of the sidechain transcript path for use at the
   finalize-outcome boundary. Returns nil when no sidechain is present."
  [sidechain]
  (when sidechain (agentic-proto/transcript-path sidechain)))

(defn finalize-outcome
  "Enrich a LoopOutcome with runtime extras (kg-stats, cost, sidechain)
   and convert to legacy result map for backward compat.

   Emits :loop/outcome-finalized as a non-fatal observability fact when
   :agent-id is provided in opts.

   CPPB Boundary: ambient state (`cost-atom`, sidechain) is read via
   `snapshot-cost` / `snapshot-transcript-path` exactly once here, so the
   pipeline stays pure upstream and handlers downstream see immutable
   snapshots."
  [outcome {:keys [agent-id kg-compress? store cost-atom sidechain]}]
  (let [cost-snapshot   (snapshot-cost cost-atom)
        transcript-path (snapshot-transcript-path sidechain)
        base            (outcome->result-map outcome)
        result          (cond-> base
                          transcript-path  (assoc :transcript-path transcript-path)
                          kg-compress?     (assoc :kg-stats (kg-store/store-stats store))
                          (some? cost-snapshot) (assoc :cost cost-snapshot)
                          sidechain        (assoc :sidechain sidechain))]
    (when agent-id
      (loop-events/outcome-finalized!
       {:agent-id agent-id
        :outcome  (:adt/variant outcome)
        :turns    (:turns result)
        :cost-usd (get-in result [:cost :total-cost-usd] 0.0)
        :kg-stats (:kg-stats result)}))
    result))