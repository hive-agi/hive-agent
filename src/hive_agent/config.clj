(ns hive-agent.config
  "Agent loop configuration — three-tier resolution.

   Resolution order for every field (highest precedence first):
     1. ~/.config/hive-mcp/config.edn  (via hive-mcp.config.core)
     2. Environment variable           (via hive-di env source)
     3. Hardcoded default              (def/literal)

   Tier 1 is resolved lazily via `requiring-resolve` to avoid a hard
   compile-time dep on hive-mcp — hive-agent remains usable as a library
   even when hive-mcp is absent (tier 1 just no-ops).

   Canonical config.edn paths:
     [:models :default-model]              — primary model
     [:models :default-fallback-models]    — fallback chain (vec of strings)
     [:services :agent :headless-spawn-timeout-ms]
     [:services :agent :headless-dispatch-timeout-ms]
     [:services :agent :ling-time-ceiling-ms]
     [:services :agent :stall-ms]
     [:services :agent :repeat-break]
     [:services :agent :empty-reply-retries]
     [:services :agent :resume-max-context-share]
     [:services :agent :transcript-backend]
     [:services :agent :max-turns]
     [:services :agent :kg-compress]
     [:services :agent :token-budget]
     [:services :agent :sliding-window-size]
     [:services :agent :preset]
     [:services :agent :send-presets?]
     [:services :agent :preset-max-chars]
     [:services :agent :reasoning]         — per-wire reasoning opts, e.g.
                                             {:anthropic {:effort :high}
                                              :responses {:effort :max}
                                              :openai-compat {:effort :max}}
     [:agent-defaults :ling :effort]      — default reasoning-effort level for
                                             a ling whose spawn names none
                                             (:minimal :low :medium :high
                                              :xhigh :max :ultra; read by
                                             resolve-agent-default-effort).
                                             Absent leaves the provider
                                             default (:services :agent :reasoning)

   Smell #13: :transcript-store-backend selects the ITranscriptStore impl
   (datalevin | split-qdrant-datalevin | jsonl-legacy | datahike). resolve-transcript-store constructs
   it, with a safe fallback to :jsonl-legacy if the preferred backend is
   missing its runtime dep."
  (:require [clojure.string :as str]
            [hive-di.core :refer [defconfig env]]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-dsl.result :as r]
            [clojure.java.shell]
            [clojure.edn :as edn]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.loop.chat-point :as cp]
            [malli.core :as m]))

;; =============================================================================
;; Tier-1: config.edn via hive-mcp (lazy, optional dep)
;; =============================================================================

(defn- config-edn-file
  "~/.config/hive-mcp/config.edn read as EDN, or nil when absent."
  []
  (let [f (java.io.File. (System/getProperty "user.home") ".config/hive-mcp/config.edn")]
    (when (.isFile f)
      (edn/read-string (slurp f)))))

(defn config-edn-value
  "Read a value at `path` from ~/.config/hive-mcp/config.edn. Uses the host's
   hive-mcp.config.core/get-in-config when hive-mcp is on the classpath, else
   reads the file directly. nil when the file or the path is absent.
   Never throws."
  [path]
  (try
    (if-let [getter (requiring-resolve 'hive-mcp.config.core/get-in-config)]
      (getter path)
      (get-in (config-edn-file) path))
    (catch Throwable _
      (try (get-in (config-edn-file) path) (catch Throwable _ nil)))))

;; =============================================================================
;; Contract schemas (malli) — every one generates
;; =============================================================================

(def ^:private ConfigPath
  "A get-in path into config.edn."
  [:sequential :keyword])

(def ^:private Named
  "A value `name` accepts, as config.edn and env vars spell a backend."
  [:or :string :keyword :symbol])

(def ^:private Ms
  "A duration or window in milliseconds."
  :int)

(m/=> config-edn-value
  ;; config.edn holds arbitrary EDN, so the value at a path is unconstrained.
  [:=> [:cat ConfigPath] :any])

(defn resolve-spawn-budget
  "Opt-in JVM capacity gate under [:services :agent :spawn-budget]. Default off.
   Invalid values do not enable the gate."
  []
  (let [value (config-edn-value [:services :agent :spawn-budget])]
    (if (map? value)
      (select-keys value [:enabled? :min-free-mb :max-test-jvms])
      {:enabled? false})))

(m/=> resolve-spawn-budget
  [:=> [:cat] [:map {:closed true}
               [:enabled? {:optional true} :any]
               [:min-free-mb {:optional true} :any]
               [:max-test-jvms {:optional true} :any]]])

(defn resolve-resume-max-context-share
  "The share of its model's window at which a run is no longer resumed
   (hive-agent.loop.run-context/refuse-full!): config.edn [:services :agent
   :resume-max-context-share], a number over 0 and at most 1; anything else is
   the default, 0.85."
  ([] (resolve-resume-max-context-share
       (config-edn-value [:services :agent :resume-max-context-share])))
  ([value]
   (if (and (number? value) (< 0 value) (<= value 1)) value 0.85)))

(m/=> resolve-resume-max-context-share
  [:function [:=> [:cat] number?] [:=> [:cat :any] number?]])

(defn resolve-kg-backend
  "Select the persistent per-agent conversational KG backend. Config at
   [:services :agent :kg-backend] wins over AGENT_KG_BACKEND; the default is
   :datalevin so existing lings do not change backend without an opt-in.
   Unknown values fail closed to the default. The argument map permits
   deterministic resolution without reading ambient configuration."
  ([] (resolve-kg-backend {:config-value (config-edn-value [:services :agent :kg-backend])
                           :env-value (System/getenv "AGENT_KG_BACKEND")}))
  ([{:keys [config-value env-value]}]
   (let [backend (some-> (or config-value env-value) name str/lower-case keyword)]
     (if (contains? #{:datalevin :datahike} backend) backend :datalevin))))

(def ^:private KgBackend [:enum :datalevin :datahike])

(def ^:private KgBackendSources
  "The two ambient sources resolve-kg-backend reads, injected. The generator
   pairs spellings that reach every branch: either backend in any case from
   either source, config shadowing env, an unknown name, and absence."
  [:map {:gen/schema [:tuple
                      [:enum nil :datahike :DataLevin "datahike" "DATAHIKE" :mongo "bogus"]
                      [:enum nil "datahike" "Datalevin" "x"]]
         :gen/fmap   (fn [[c e]] (cond-> {}
                                   (some? c) (assoc :config-value c)
                                   (some? e) (assoc :env-value e)))}
   [:config-value {:optional true} [:maybe Named]]
   [:env-value {:optional true} [:maybe :string]]])

(m/=> resolve-kg-backend
  [:function
   [:=> [:cat] KgBackend]
   [:=> [:cat KgBackendSources] KgBackend]])

(def default-model
  "Single source of truth for the primary agentic-loop model. Every default
   in hive-agent (AgentLoopConfig, run-agent fallback, headless adapter)
   must reference this var — changing the default is a one-line edit."
  "moonshotai/kimi-k2.6")

(def default-fallback-models
  "Fallback chain used when the primary model returns :model-fallback
   (404 / empty response / model-not-found) or exhausts :transient retries.
   Keep the primary in the list so a rename of `default-model` doesn't
   silently drop its own backup from the chain — the call-llm hop dedupes.

   Note: `call-llm` (loop/turn/llm.clj) only consumes the FIRST non-primary
   entry as the single fallback hop — extra entries are inert. Vec is
   preserved for future multi-hop policies and config.edn list shape."
  ["moonshotai/kimi-k2.6" "minimax/minimax-m2.7"])

(defconfig AgentLoopConfig
  :model                    (env "AGENT_DEFAULT_MODEL":default default-model :type :string)
  :max-turns                (env "AGENT_MAX_TURNS" :default 250 :type :int)
  ;; Default FLIPPED to false on 2026-09-14, on measurement rather than taste.
  ;; hive-ccbench, :go-doc-sweep, venice:deepseek-v4-1-flash, n=20 per arm,
  ;; paired on the same setpoint and seed:
  ;;
  ;;   arm         passed   95% CI          input tokens   cost/run
  ;;   raw           6/20   [0.15, 0.52]         27.9k       $0.0138
  ;;   epoch         5/20   [0.11, 0.47]         35.9k       $0.0179
  ;;   kg            0/20   [0.00, 0.16]         94.9k       $0.0426
  ;;   kg+window     0/20   [0.00, 0.16]         27.8k       $0.0126
  ;;
  ;; Paired against raw, per-turn KG compression lost on BOTH axes: sign test
  ;; p=0.031 on pass (6 discordant, all favouring raw) and +67.0k input tokens
  ;; with a 95% interval of [+44.9k, +89.1k], which excludes zero. It is 2.4x
  ;; the price for a strategy that did not finish the job once in twenty tries.
  ;;
  ;; :epoch TIED raw (p=1.0) and is not the default: a tie goes to the simpler
  ;; thing, and raw needs no KG store. Both remain selectable per run through
  ;; :context-strategy, and AGENT_KG_COMPRESS=true restores the old behaviour.
  :kg-compress              (env "AGENT_KG_COMPRESS" :default false :type :bool)
  :context-strategy         (env "AGENT_CONTEXT_STRATEGY" :default "raw" :type :string)
  :token-budget             (env "AGENT_TOKEN_BUDGET" :default 6000 :type :int)
  :sliding-window-size      (env "SLIDING_WINDOW_SIZE" :default 5 :type :int)
  :preset                   (env "AGENT_PRESET" :default "default" :type :string)
  :transcript-store-backend (env "AGENT_TRANSCRIPT_STORE" :default "datalevin" :type :string)
  :headless-spawn-timeout-ms    (env "HEADLESS_SPAWN_TIMEOUT_MS"    :default 10800000 :type :int)
  :headless-dispatch-timeout-ms (env "HEADLESS_DISPATCH_TIMEOUT_MS" :default 300000 :type :int)
  ;; The longest a ling's run may last, whatever its supervisor grants and
  ;; however long it waited in a queue.
  :ling-time-ceiling-ms         (env "AGENT_LING_TIME_CEILING_MS" :default 86400000 :type :int)
  ;; How long a bb-ling run may go without completing a turn before it shouts
  ;; :blocked {:reason :no-progress} once. 0 disables the watchdog.
  :stall-ms                     (env "AGENT_STALL_MS" :default 300000 :type :int)
  ;; Identical failing tool calls in a row (same tools, arguments and error)
  ;; that end a bb-ling run (:truncated {:termination :repeat-break}, after
  ;; one :blocked {:reason :repeat-break}). 0 disables the guard.
  :repeat-break                 (env "AGENT_REPEAT_BREAK" :default 3 :type :int)
  ;; Nudged retries a bb-ling run gives an empty assistant reply (no text, no
  ;; tool calls) before it ends as :error {:termination :empty-reply}.
  ;; 0 ends the run on the first empty reply.
  :empty-reply-retries          (env "AGENT_EMPTY_REPLY_RETRIES" :default 2 :type :int)
  ;; Whether a bb-ling run sends its spawn's preset (:preset-content) to the
  ;; model as the system message. OFF until the presets are rewritten for
  ;; headless lings: on, every forge or dag ling sends 20k+ chars of preset
  ;; on every call. A spawn's own :send-presets? wins over this.
  :send-presets?                (env "AGENT_SEND_PRESETS" :default false :type :bool)
  ;; Characters of preset text a bb-ling run sends before it is cut with a
  ;; marker line: 8000 tokens at 4 chars each, the other loop's system
  ;; budget. 0 disables the cap.
  :preset-max-chars             (env "AGENT_PRESET_MAX_CHARS" :default 32000 :type :int))

(defn- parse-backend [s]
  (case (some-> s str/lower-case)
    "datahike"               :datahike
    "datalevin"              :datalevin
    "jsonl-legacy"           :jsonl-legacy
    "jsonl"                  :jsonl-legacy
    "split"                  :split-qdrant-datalevin
    "split-qdrant-datalevin" :split-qdrant-datalevin
    :datalevin))

(defn config-edn-overrides
  "Build an overrides map from ~/.config/hive-mcp/config.edn for AgentLoopConfig
   fields. Keys only appear when config.edn returned a non-nil value of the
   expected type — missing/typo'd entries silently fall through to env+defaults.

   This is the single seam where hive-mcp coupling enters hive-agent. In tests,
   callers can pass `(constantly {})` (or use `:env-fn` directly) to bypass."
  []
  (let [s   (fn [path] (let [v (config-edn-value path)] (when (string? v) v)))
        n   (fn [path] (let [v (config-edn-value path)] (when (integer? v) (long v))))
        b   (fn [path] (let [v (config-edn-value path)] (when (boolean? v) v)))
        kw  (fn [path] (let [v (config-edn-value path)] (when v (name v))))]
    (cond-> {}
      (s  [:models :default-model])
      (assoc :model (s [:models :default-model]))

      (n  [:services :agent :max-turns])
      (assoc :max-turns (n [:services :agent :max-turns]))

      (b  [:services :agent :kg-compress])
      (assoc :kg-compress (b [:services :agent :kg-compress]))

      (n  [:services :agent :token-budget])
      (assoc :token-budget (n [:services :agent :token-budget]))

      (n  [:services :agent :sliding-window-size])
      (assoc :sliding-window-size (n [:services :agent :sliding-window-size]))

      (s  [:services :agent :preset])
      (assoc :preset (s [:services :agent :preset]))

      (kw [:services :agent :transcript-backend])
      (assoc :transcript-store-backend (kw [:services :agent :transcript-backend]))

      true
      (into (keep (fn [k] (when-let [v (n [:services :agent k])] [k v])))
            [:headless-spawn-timeout-ms :headless-dispatch-timeout-ms
             :ling-time-ceiling-ms :stall-ms])

      (n  [:services :agent :repeat-break])
      (assoc :repeat-break (n [:services :agent :repeat-break]))

      (n  [:services :agent :empty-reply-retries])
      (assoc :empty-reply-retries (n [:services :agent :empty-reply-retries]))

      (some? (b [:services :agent :send-presets?]))
      (assoc :send-presets? (b [:services :agent :send-presets?]))

      (n  [:services :agent :preset-max-chars])
      (assoc :preset-max-chars (n [:services :agent :preset-max-chars])))))

(def ^:private Overrides
  "The AgentLoopConfig fields config.edn supplied, each of its expected type."
  [:map {:closed true}
   [:model {:optional true} :string]
   [:max-turns {:optional true} :int]
   [:kg-compress {:optional true} :boolean]
   [:token-budget {:optional true} :int]
   [:sliding-window-size {:optional true} :int]
   [:preset {:optional true} :string]
   [:transcript-store-backend {:optional true} :string]
   [:headless-spawn-timeout-ms {:optional true} :int]
   [:headless-dispatch-timeout-ms {:optional true} :int]
   [:ling-time-ceiling-ms {:optional true} :int]
   [:stall-ms {:optional true} :int]
   [:repeat-break {:optional true} :int]
   [:empty-reply-retries {:optional true} :int]
   [:send-presets? {:optional true} :boolean]
   [:preset-max-chars {:optional true} :int]])

(m/=> config-edn-overrides [:=> [:cat] Overrides])

(defn- resolve!
  "Resolve AgentLoopConfig with config.edn overrides applied. Returns the
   resolved map directly (not a Result). Throws if resolution fails — defaults
   guarantee resolution under normal conditions.

   Priority (highest → lowest):
     caller-overrides > config.edn > env var > defconfig :default

   Opts:
     :caller-overrides — explicit map merged LAST (wins over everything)
     :overrides-fn     — fn returning config.edn override map
                         (default: `config-edn-overrides`).
     :env-fn           — fn [var-name] → string-or-nil (default: System/getenv)"
  ([] (resolve! {}))
  ([{:keys [caller-overrides overrides-fn env-fn]
     :or   {caller-overrides {}
            overrides-fn     config-edn-overrides}}]
   (let [edn       (overrides-fn)
         overrides (merge edn caller-overrides)
         opts      (cond-> {} env-fn (assoc :env-fn env-fn))
         result    (resolve-AgentLoopConfig overrides opts)]
     (if (r/ok? result)
       (:ok result)
       (throw (ex-info "AgentLoopConfig resolution failed"
                       {:result result :overrides overrides}))))))

(defn resolve-default-model
  "Primary agentic-loop model. config.edn [:models :default-model] > env
   AGENT_DEFAULT_MODEL > `default-model` var."
  []
  (:model (resolve!)))

(m/=> resolve-default-model [:=> [:cat] :string])

(defn resolve-default-fallback-models
  "Fallback model chain. config.edn [:models :default-fallback-models]
   (vector of strings) > `default-fallback-models` var."
  []
  (let [v (config-edn-value [:models :default-fallback-models])]
    (if (and (vector? v) (every? string? v))
      v
      default-fallback-models)))

(m/=> resolve-default-fallback-models [:=> [:cat] [:vector :string]])

(defn resolve-headless-spawn-timeout-ms
  "The time lease (ms) of a ling whose spawn names no time_budget_ms: how long
   it may run before it must wrap up, unless its supervisor extends it
   (hive-agent.loop.time-budget). config.edn
   [:services :agent :headless-spawn-timeout-ms] > HEADLESS_SPAWN_TIMEOUT_MS
   env var > 10800000 (3 hours)."
  []
  (:headless-spawn-timeout-ms (resolve!)))

(defn resolve-ling-time-ceiling-ms
  "The longest (ms) a ling's run may last, grants and waits included. A spawn
   whose own time_budget_ms is longer keeps its length. config.edn
   [:services :agent :ling-time-ceiling-ms] > AGENT_LING_TIME_CEILING_MS env
   var > 86400000 (a day)."
  []
  (:ling-time-ceiling-ms (resolve!)))

(m/=> resolve-ling-time-ceiling-ms [:=> [:cat] Ms])

(m/=> resolve-headless-spawn-timeout-ms [:=> [:cat] Ms])

(defn resolve-headless-dispatch-timeout-ms
  "Timeout (ms) for the per-dispatch agentic step when the caller doesn't
   provide :timeout-ms. config.edn [:services :agent :headless-dispatch-timeout-ms]
   > HEADLESS_DISPATCH_TIMEOUT_MS env var > 300000."
  []
  (:headless-dispatch-timeout-ms (resolve!)))

(m/=> resolve-headless-dispatch-timeout-ms [:=> [:cat] Ms])

(defn resolve-stall-ms
  "Stall window (ms) for the bb-ling watchdog: a run that completes no turn
   for this long shouts :blocked {:reason :no-progress} once.
   config.edn [:services :agent :stall-ms] > AGENT_STALL_MS env var > 300000.
   0 disables."
  []
  (:stall-ms (resolve!)))

(m/=> resolve-stall-ms [:=> [:cat] Ms])

(defn resolve-repeat-break
  "Repeat-break threshold for a bb-ling run: identical failing tool calls in
   a row (same tools, arguments and error) that end it, after one :blocked
   {:reason :repeat-break}. config.edn [:services :agent :repeat-break] >
   AGENT_REPEAT_BREAK env var > 3. 0 disables."
  []
  (:repeat-break (resolve!)))

(m/=> resolve-repeat-break [:=> [:cat] :int])

(defn resolve-empty-reply-retries
  "Nudged retries a bb-ling run gives an empty assistant reply (no text, no
   tool calls) before it ends as :error {:termination :empty-reply}.
   config.edn [:services :agent :empty-reply-retries] >
   AGENT_EMPTY_REPLY_RETRIES env var > 2. 0 ends the run on the first one."
  []
  (:empty-reply-retries (resolve!)))

(m/=> resolve-empty-reply-retries [:=> [:cat] :int])

(defn resolve-send-presets
  "Whether a bb-ling run sends its spawn's preset to the model as the system
   message (hive-agent.loop.bb-agentic/send-presets?). config.edn
   [:services :agent :send-presets?] > AGENT_SEND_PRESETS env var > false.
   A spawn's own :send-presets? wins over this."
  []
  (boolean (:send-presets? (resolve!))))

(m/=> resolve-send-presets [:=> [:cat] :boolean])

(defn resolve-preset-max-chars
  "Characters of preset text a bb-ling run sends before it is cut with a
   marker line (hive-agent.context.core/cap-preset-text). config.edn
   [:services :agent :preset-max-chars] > AGENT_PRESET_MAX_CHARS env var >
   32000 (8000 tokens). 0 disables the cap. A spawn's own :preset-max-chars
   wins over this."
  []
  (:preset-max-chars (resolve!)))

(m/=> resolve-preset-max-chars [:=> [:cat] :int])

(def ^:private default-swarm-stale-threshold-ms
  (* 30 60 1000))

(defn resolve-swarm-stale-threshold-ms
  "Activity window (ms) after which a ling row is stale and hidden from the
   default agent status. config.edn [:swarm :stale-threshold-ms] > 1800000."
  []
  (or (config-edn-value [:swarm :stale-threshold-ms])
      default-swarm-stale-threshold-ms))

(m/=> resolve-swarm-stale-threshold-ms
  ;; The config.edn value is returned unchecked when present; the default is ms.
  [:=> [:cat] :some])

(defn resolve-sandbox-default
  "Whether a headless spawn that says nothing about :sandbox runs its tools
   sandboxed, as a `hive-agent.sandbox.policy/Request` (true, false, a partial
   policy map) or nil for unsandboxed.

   config.edn [:services :agent :sandbox] > HIVE_AGENT_SANDBOX env var
   (\"1\"/\"true\" or \"0\"/\"false\") > nil. A spawn's own :sandbox always wins,
   including an explicit false."
  []
  (let [v (config-edn-value [:services :agent :sandbox])]
    (if (some? v)
      v
      (case (some-> (System/getenv "HIVE_AGENT_SANDBOX") str/lower-case)
        ("1" "true" "yes") true
        ("0" "false" "no") false
        nil))))

(m/=> resolve-sandbox-default
  ;; A config.edn value is returned as it is (a sandbox Request: boolean or
  ;; partial policy map); the env var yields a boolean; nothing yields nil.
  [:=> [:cat] :any])

(defn resolve-eval-target-default
  "Where a spawn that says nothing about :eval-target runs clojure_eval, as a
   kind keyword (:project-nrepl | :cljw | :coordinator) or nil (meaning the
   project nREPL). config.edn [:services :agent :eval-target] >
   HIVE_AGENT_EVAL_TARGET env var > nil. A spawn's own :eval-target wins."
  []
  (let [v (or (config-edn-value [:services :agent :eval-target])
              (System/getenv "HIVE_AGENT_EVAL_TARGET"))]
    (when-not (and (string? v) (str/blank? v))
      (some-> v name str/lower-case keyword))))

(m/=> resolve-eval-target-default [:=> [:cat] [:maybe :keyword]])

(defn resolve-transcript-backend
  "Which ITranscriptStore to use. Resolution order:
     config.edn [:services :agent :transcript-backend] (string or keyword)
     → AGENT_TRANSCRIPT_STORE env var
     → caller-supplied `default-backend`.

   NB: this helper deliberately bypasses `resolve!` because `default-backend`
   is a caller-arg fallback (not a defconfig :default). The defconfig field
   `:transcript-store-backend` carries its own \"datalevin\" default for the
   AgentLoopConfig surface."
  [default-backend]
  (parse-backend
    (or (:transcript-store-backend (config-edn-overrides))
        (System/getenv "AGENT_TRANSCRIPT_STORE")
        (some-> default-backend name))))

(def ^:private TranscriptBackend
  [:enum :datahike :datalevin :jsonl-legacy :split-qdrant-datalevin])

(m/=> resolve-transcript-backend [:=> [:cat [:maybe Named]] TranscriptBackend])

(defn resolve-transcript-store
  "Construct an ITranscriptStore per the :transcript-store-backend config key.

   Falls back to :jsonl-legacy if the preferred backend's runtime dep is
   absent — this keeps hive-agent bootable on lean deployments.

   opts must include :agent-id."
  ([opts] (resolve-transcript-store opts :datalevin))
  ([{:keys [agent-id] :as opts} default-backend]
   (let [backend (resolve-transcript-backend default-backend)
         attempt (tstore/make-store backend (merge {:agent-id agent-id} opts))]
     (if (r/ok? attempt)
       attempt
       ;; Backend unavailable — fall back to JSONL so agents still record.
       (tstore/make-store :jsonl-legacy (merge {:agent-id agent-id} opts))))))

(def ^:private StoreResult
  "A hive-dsl Result: ok with the constructed ITranscriptStore, or the
   make-store err (only when even :jsonl-legacy failed)."
  [:or
   [:map [:ok [:fn {:error/message "an ITranscriptStore"
                    :gen/schema    :nil
                    :gen/fmap      (fn [_] (reify tstore/ITranscriptStore))}
               #(satisfies? tstore/ITranscriptStore %)]]]
   [:map [:error :keyword]]])

(m/=> resolve-transcript-store
  [:function
   [:=> [:cat [:map [:agent-id :string]]] StoreResult]
   [:=> [:cat [:map [:agent-id :string]] [:maybe Named]] StoreResult]])

(defn resolve-transcript-datalevin-root
  "Filesystem root for SplitTranscriptStore Datalevin partitions.
   config.edn [:services :agent :transcript :datalevin-root] >
   AGENT_TRANSCRIPT_DATALEVIN_ROOT env > ~/.local/share/hive-agent/transcripts."
  []
  (or (let [v (config-edn-value [:services :agent :transcript :datalevin-root])]
        (when (string? v) v))
      (System/getenv "AGENT_TRANSCRIPT_DATALEVIN_ROOT")
      (str (System/getProperty "user.home") "/.local/share/hive-agent/transcripts")))

(m/=> resolve-transcript-datalevin-root [:=> [:cat] :string])

(defn resolve-transcript-qdrant-collection
  "Qdrant collection name for SplitTranscriptStore index.
   config.edn [:services :agent :transcript :qdrant-collection] >
   AGENT_TRANSCRIPT_QDRANT_COLLECTION env > \"hive_agent_transcripts\"."
  []
  (or (let [v (config-edn-value [:services :agent :transcript :qdrant-collection])]
        (when (string? v) v))
      (System/getenv "AGENT_TRANSCRIPT_QDRANT_COLLECTION")
      "hive_agent_transcripts"))

(m/=> resolve-transcript-qdrant-collection [:=> [:cat] :string])

(defn resolve-chat-point-dir
  "Directory of the Datahike chat-point store.
   config.edn [:services :agent :chat-points :dir] >
   AGENT_CHAT_POINTS_DIR env > ~/.local/share/hive-agent/chat-points."
  []
  (or (let [v (config-edn-value [:services :agent :chat-points :dir])]
        (when (string? v) v))
      (System/getenv "AGENT_CHAT_POINTS_DIR")
      (str (System/getProperty "user.home") "/.local/share/hive-agent/chat-points")))

(m/=> resolve-chat-point-dir [:=> [:cat] :string])

(defn resolve-chat-point-retention-days
  "Days a chat-point run may sit idle before the store prunes it.
   config.edn [:services :agent :chat-points :retention-days] >
   AGENT_CHAT_POINTS_RETENTION_DAYS env > 14. A value of 0 or below keeps
   every run (maintenance then only collects garbage)."
  []
  (let [as-days (fn [v]
                  (let [v (if (string? v) (parse-long (str/trim v)) v)]
                    ;; an integer that fits; 14.9, 1e30 and junk are not a day count
                    (when (and (int? v) (<= -36500 v 36500)) (long v))))
        v       (or (as-days (config-edn-value [:services :agent :chat-points :retention-days]))
                    (as-days (System/getenv "AGENT_CHAT_POINTS_RETENTION_DAYS"))
                    14)]
    (when (pos? v) v)))

(defn resolve-chat-point-gc
  "Storage-GC and size policy of the chat-point store, as `open-store` opts.

   config.edn [:services :agent :chat-points :gc]
     {:enabled? :keep-days :min-age-minutes :interval-minutes
      :size-cap-gb :hard-cap-gb}
   > env AGENT_CHAT_POINTS_GC (false|off disables),
     AGENT_CHAT_POINTS_GC_KEEP_DAYS, AGENT_CHAT_POINTS_GC_MIN_AGE_MIN,
     AGENT_CHAT_POINTS_GC_INTERVAL_MIN, AGENT_CHAT_POINTS_SIZE_CAP_GB,
     AGENT_CHAT_POINTS_HARD_CAP_GB
   > the defaults: keep 0 days (a store without history reads no older
     snapshot, so a window keeps only garbage: an earlier design decision), never touch a node younger than 60 minutes,
     collect at most once an hour (stamp file beside the store), force a
     keep-days-0 GC above 15G and degrade appends above 25G.

   Unparseable or out-of-range values fall back to the default. A cap of 0
   disables that cap; the hard cap is never below the size cap.

   The second arity injects `:env-fn` (default `System/getenv`) and
   `:cfg-fn` (default `config-edn-value`), so a test reads either tier
   without mutating the process environment or redefining a var."
  ([] (resolve-chat-point-gc {}))
  ([{:keys [env-fn cfg-fn] :or {env-fn System/getenv cfg-fn config-edn-value}}]
   (let [cfg     (let [v (cfg-fn [:services :agent :chat-points :gc])]
                  (if (map? v) v {}))
        as-int  (fn [v lo hi]
                  (let [v (if (string? v) (parse-long (str/trim v)) v)]
                    (when (and (int? v) (<= lo v hi)) (long v))))
        as-bool (fn [v]
                  (cond (boolean? v) v
                        (string? v)  (case (str/lower-case (str/trim v))
                                       ("false" "off" "no" "0" "disabled") false
                                       ("true" "on" "yes" "1" "enabled")   true
                                       nil)
                        :else        nil))
        pick    (fn [k env lo hi default]
                  (or (as-int (get cfg k) lo hi)
                      (as-int (env-fn env) lo hi)
                      default))
        enabled (let [c (as-bool (:enabled? cfg))]
                  (if (some? c) c (as-bool (env-fn "AGENT_CHAT_POINTS_GC"))))
        keep    (pick :keep-days "AGENT_CHAT_POINTS_GC_KEEP_DAYS" 0 3650 0)
        floor   (pick :min-age-minutes "AGENT_CHAT_POINTS_GC_MIN_AGE_MIN" 0 100000 60)
        every   (pick :interval-minutes "AGENT_CHAT_POINTS_GC_INTERVAL_MIN" 1 100000 60)
        soft    (pick :size-cap-gb "AGENT_CHAT_POINTS_SIZE_CAP_GB" 0 100000 15)
        hard    (pick :hard-cap-gb "AGENT_CHAT_POINTS_HARD_CAP_GB" 0 100000 25)
        soft    (when (pos? soft) soft)
        hard    (when (pos? hard) (if soft (max hard soft) hard))]
     {:gc-enabled?    (if (some? enabled) enabled true)
      :gc-keep-days   keep
      :gc-min-age-ms  (* floor 60 1000)
      :gc-interval-ms (* every 60 1000)
      :size-cap-gb    soft
      :hard-cap-gb    hard})))

(def ^:private ChatPointGcPolicy
  [:map [:gc-enabled? :boolean] [:gc-keep-days [:int {:min 0}]]
   [:gc-min-age-ms [:int {:min 0}]] [:gc-interval-ms pos-int?]
   [:size-cap-gb [:maybe pos-int?]] [:hard-cap-gb [:maybe pos-int?]]])

(m/=> resolve-chat-point-gc
  [:function
   [:=> [:cat] ChatPointGcPolicy]
   [:=> [:cat [:map [:env-fn {:optional true} [:fn fn?]]
                    [:cfg-fn {:optional true} [:fn fn?]]]] ChatPointGcPolicy]])

(m/=> resolve-chat-point-retention-days [:=> [:cat] [:maybe pos-int?]])

(defonce ^:private chat-point-store* (atom nil))

(defn resolve-chat-point-store
  "The store lings record their chat points to when a spawn names none, so
   any run can later be resumed, branched or replayed.

   Datahike at `resolve-chat-point-dir` when datahike is on the classpath:
   durable, and append-only so every branch point stays readable with
   as-of. Otherwise the in-memory store, which keeps resume working within
   one process and says so in a warning, since it does not survive a
   restart. Resolved once and installed as chat-point's default.

   Opening it starts the background maintainer, whose first pass (after
   `:maintenance-delay-ms`, never on the boot path) prunes, sweeps blobs and
   runs the storage GC `resolve-chat-point-gc` configures."
  []
  (or @chat-point-store*
      (locking chat-point-store*
        (or @chat-point-store*
            (let [dh    'hive-agent.loop.chat-point.datahike
                  store (try
                          (when ((requiring-resolve (symbol (name dh) "available?")))
                            ((requiring-resolve (symbol (name dh) "open-store"))
                             (merge
                              {:dir            (resolve-chat-point-dir)
                               :retention-days (resolve-chat-point-retention-days)
                               ;; the one scheduled maintainer per JVM
                               :maintenance-interval-ms
                               @(requiring-resolve (symbol (name dh) "recommended-maintenance-interval-ms"))}
                              (resolve-chat-point-gc))))
                          (catch Throwable t
                            (binding [*out* *err*]
                              (println "[hive-agent] chat-point datahike store unavailable:"
                                       (ex-message t)))
                            nil))
                  store (or store
                            (do (binding [*out* *err*]
                                  (println "[hive-agent] chat points are in memory only:"
                                           "runs resume within this process, not across restarts"))
                                (cp/default-store)))]
              (cp/set-default-store! store)
              (reset! chat-point-store* store))))))

(m/=> resolve-chat-point-store
  [:=> [:cat] [:fn {:error/message "an IChatPointStore"
                    :gen/schema    :nil
                    :gen/fmap      (fn [_] (cp/memory-store))}
               #(satisfies? cp/IChatPointStore %)]])

(defn resolve-transcript-embedding-collection
  "Embedding-collection name fed into hive-mcp.embeddings.service/embed-for-collection
   when computing transcript vectors. Reuses the memory store's embedding model
   by default (768d). Override per deployment to switch to 1024d/4096d.

   config.edn [:services :agent :transcript :embedding-collection] >
   AGENT_TRANSCRIPT_EMBEDDING_COLLECTION env > \"hive_mcp_memory\"."
  []
  (or (let [v (config-edn-value [:services :agent :transcript :embedding-collection])]
        (when (string? v) v))
      (System/getenv "AGENT_TRANSCRIPT_EMBEDDING_COLLECTION")
      "hive_mcp_memory"))

(m/=> resolve-transcript-embedding-collection [:=> [:cat] :string])

(defn resolve-transcript-sweep-interval-ms
  "How often the SplitTranscriptStore sweeper scans for stuck :pending rows.
   config.edn [:services :agent :transcript :sweep-interval-ms] >
   AGENT_TRANSCRIPT_SWEEP_INTERVAL_MS env > 60000."
  []
  (or (let [v (config-edn-value [:services :agent :transcript :sweep-interval-ms])]
        (when (integer? v) (long v)))
      (some-> (System/getenv "AGENT_TRANSCRIPT_SWEEP_INTERVAL_MS") Long/parseLong)
      60000))

(m/=> resolve-transcript-sweep-interval-ms [:=> [:cat] Ms])

(defn resolve-transcript-sweep-age-ms
  "Minimum age (ms) before the SplitTranscriptStore sweeper retries a row
   stuck in :embedding-status :pending. Larger = less retry pressure,
   slower recovery from transient failures.
   config.edn [:services :agent :transcript :sweep-age-ms] >
   AGENT_TRANSCRIPT_SWEEP_AGE_MS env > 30000."
  []
  (or (let [v (config-edn-value [:services :agent :transcript :sweep-age-ms])]
        (when (integer? v) (long v)))
      (some-> (System/getenv "AGENT_TRANSCRIPT_SWEEP_AGE_MS") Long/parseLong)
      30000))

(m/=> resolve-transcript-sweep-age-ms [:=> [:cat] Ms])

(defn- ^:private resolve-transcript-retention-ms
  "Shared shape for the retention window resolvers."
  [config-key env-var default-ms]
  (or (let [v (config-edn-value [:services :agent :transcript config-key])]
        (when (integer? v) (long v)))
      (some-> (System/getenv env-var) Long/parseLong)
      default-ms))

(defn resolve-transcript-retention-evidence-ms
  "Retention window (ms from last modification) for EVIDENCE transcript
   stores (wave-*, swarm-dag-*, ids carrying a kanban card id).
   config.edn [:services :agent :transcript :retention-evidence-ms] >
   AGENT_TRANSCRIPT_RETENTION_EVIDENCE_MS env > 30 days."
  []
  (resolve-transcript-retention-ms :retention-evidence-ms
                                   "AGENT_TRANSCRIPT_RETENTION_EVIDENCE_MS"
                                   (* 30 24 60 60 1000)))

(m/=> resolve-transcript-retention-evidence-ms [:=> [:cat] Ms])

(defn resolve-transcript-retention-scratch-ms
  "Retention window (ms from last modification) for SCRATCH transcript
   stores (bare drone-<ts>-<n>, test fixtures, unclassified ids).
   config.edn [:services :agent :transcript :retention-scratch-ms] >
   AGENT_TRANSCRIPT_RETENTION_SCRATCH_MS env > 24 hours."
  []
  (resolve-transcript-retention-ms :retention-scratch-ms
                                   "AGENT_TRANSCRIPT_RETENTION_SCRATCH_MS"
                                   (* 24 60 60 1000)))

(m/=> resolve-transcript-retention-scratch-ms [:=> [:cat] Ms])

(defn resolve-transcript-retention-interval-ms
  "Minimum interval (ms) between retention passes when the reaper is driven
   by the transcript sweeper tick.
   config.edn [:services :agent :transcript :retention-interval-ms] >
   AGENT_TRANSCRIPT_RETENTION_INTERVAL_MS env > 3600000 (1h)."
  []
  (resolve-transcript-retention-ms :retention-interval-ms
                                   "AGENT_TRANSCRIPT_RETENTION_INTERVAL_MS"
                                   3600000))

(m/=> resolve-transcript-retention-interval-ms [:=> [:cat] Ms])

(defn resolve-transcript-retention-armed?
  "Whether the periodic retention tick may actually DELETE stores. The tick
   runs as a dry run until an operator opts in.
   config.edn [:services :agent :transcript :retention-armed?] >
   AGENT_TRANSCRIPT_RETENTION_ARMED env (\"true\"/\"1\") > false."
  []
  (let [v (config-edn-value [:services :agent :transcript :retention-armed?])]
    (if (boolean? v)
      v
      (contains? #{"true" "1"} (some-> (System/getenv "AGENT_TRANSCRIPT_RETENTION_ARMED")
                                       str/trim str/lower-case)))))

(m/=> resolve-transcript-retention-armed? [:=> [:cat] :boolean])

(defn resolve-claude-code-ingest-projects
  "Project ids whose Claude Code coordinator sessions may be ingested into
   the transcript store. Ingest is OFF for every project not listed.
   config.edn [:services :agent :transcript :claude-code-ingest-projects]
   (a vector or set of project-id strings) > AGENT_CLAUDE_CODE_INGEST_PROJECTS
   env (comma-separated) > #{} (nothing opted in)."
  []
  (let [v (config-edn-value [:services :agent :transcript :claude-code-ingest-projects])]
    (into #{}
          (comp (map str) (map str/trim) (remove str/blank?))
          (cond
            (coll? v)   v
            (string? v) (str/split v #",")
            :else       (some-> (System/getenv "AGENT_CLAUDE_CODE_INGEST_PROJECTS")
                                (str/split #","))))))

(m/=> resolve-claude-code-ingest-projects [:=> [:cat] [:set :string]])

(defn resolve-anthropic-user-agent
  "User-Agent string sent on Anthropic Messages API requests.
   Returns nil to fall through to the HTTP client default (current
   behavior — no UA header set).

   Resolution order:
     config.edn [:services :agent :anthropic-user-agent]
     → HIVE_AGENT_ANTHROPIC_USER_AGENT env var
     → nil (no UA header)

   Why this knob exists: Anthropic segments rate-limit pools by UA.
   Setting `claude-code/<version>` lands the request in the
   max-plan-friendly pool (vs. the general API pool default, which
   gates bursts from datacenter IPs harder). claw-code uses this
   pattern openly; whether it's TOS-compliant for hive-agent is the
   operator's call — hence opt-in. Suggested value: \"claude-code/2.0.0\".

   To set in config.edn:
     {:services {:agent {:anthropic-user-agent \"claude-code/2.0.0\"}}}"
  []
  (or (let [v (config-edn-value [:services :agent :anthropic-user-agent])]
        (when (and (string? v) (seq v)) v))
      (let [v (System/getenv "HIVE_AGENT_ANTHROPIC_USER_AGENT")]
        (when (and (string? v) (seq v)) v))))

(m/=> resolve-anthropic-user-agent [:=> [:cat] [:maybe [:string {:min 1}]]])

(def ^:private detected-claude-code-version
  "Lazy one-time detection of the locally-installed Claude Code CLI
   version via `claude --version`. Returns the version string (e.g.
   \"2.1.138\") or nil if detection fails (cmd missing / timeout /
   unparseable output). Memoized — pays cost only once per JVM."
  (delay
    (try
      (let [fut (future (clojure.java.shell/sh "claude" "--version"))
            r   (deref fut 3000 ::timeout)]
        (when (and (map? r) (zero? (:exit r)))
          (some->> (:out r)
                   (re-find #"(\d+\.\d+\.\d+)")
                   second)))
      (catch Throwable _ nil))))

(def ^:private session-id
  "UUID identifying this JVM's lifetime as a single CC-equivalent session.
   Used as the `X-Claude-Code-Session-Id` value when masquerade is on.
   Lasts the JVM lifetime — restarts get a fresh id."
  (delay (str (java.util.UUID/randomUUID))))

(defn resolve-claude-code-version
  "Resolve a version string for the `claude-code/<version>` User-Agent.

   Resolution order:
     config.edn [:services :agent :claude-code-version]
       - string value     → used as-is
       - :auto-detect     → invoke `claude --version`, cached
       - any other        → fall through
     → HIVE_AGENT_CLAUDE_CODE_VERSION env var (string only)
     → :auto-detect implicit (try `claude --version`)
     → nil (no version known)

   Returning nil from this fn means callers should NOT compose a UA
   string at all — leaving the HTTP client default. This is the
   safe-default behavior when neither config nor a working `claude`
   binary is available."
  []
  (or (let [v (config-edn-value [:services :agent :claude-code-version])]
        (cond
          (string? v)            (when (seq v) v)
          (= :auto-detect v)     @detected-claude-code-version
          :else                  nil))
      (let [v (System/getenv "HIVE_AGENT_CLAUDE_CODE_VERSION")]
        (when (and (string? v) (seq v)) v))
      @detected-claude-code-version))

(m/=> resolve-claude-code-version [:=> [:cat] [:maybe [:string {:min 1}]]])

(defn resolve-anthropic-fingerprint
  "Compose the full Claude-Code fingerprint header map for Anthropic
   Messages API requests. Returns a (possibly empty) map ready to
   merge into request headers.

   Headers (matching claude-code-haha src/services/api/client.ts:88+):
     User-Agent              — claude-code/<version> when version known
     x-app                   — \"cli\" when masquerade is on
     X-Claude-Code-Session-Id — uuid per JVM (cached) when masquerade is on

   Master switch:
     config.edn [:services :agent :masquerade-as-claude-code?]  (default false)
     → HIVE_AGENT_MASQUERADE_AS_CLAUDE_CODE env var (truthy: \"1\" \"true\" \"yes\")

   When OFF and `resolve-anthropic-user-agent` returns a value, only
   the User-Agent is set (explicit opt-in to UA without full
   fingerprint). When ON, all three headers are populated.

   Why opt-in: matching the CC fingerprint may violate Anthropic's
   TOS for the operator's account. claw-code does this openly; eca
   does not. Hive-agent leaves the choice to the operator via
   explicit config rather than fingerprinting by default."
  []
  (let [explicit-ua (resolve-anthropic-user-agent)
        cfg-mask    (config-edn-value [:services :agent :masquerade-as-claude-code?])
        env-mask    (let [e (System/getenv "HIVE_AGENT_MASQUERADE_AS_CLAUDE_CODE")]
                      (boolean (and e (#{"1" "true" "yes" "on"} (str/lower-case e)))))
        masquerade? (or (true? cfg-mask) env-mask)
        ver         (resolve-claude-code-version)
        ua          (or explicit-ua
                        (when (and masquerade? ver) (str "claude-code/" ver)))]
    (cond-> {}
      ua          (assoc "User-Agent" ua)
      masquerade? (assoc "x-app" "cli")
      masquerade? (assoc "X-Claude-Code-Session-Id" @session-id))))

(m/=> resolve-anthropic-fingerprint
  [:=> [:cat] [:map {:closed true}
               ["User-Agent" {:optional true} :string]
               ["x-app" {:optional true} [:= "cli"]]
               ["X-Claude-Code-Session-Id" {:optional true} :string]]])

(defn resolve-cache-policy
  "Resolve the prompt-cache policy an LLM request runs under, or nil for the
   built-in default (see `hive-agent.llm.cache/default-policy`).

   Resolution order:
     config.edn [:services :agent :cache-policy]
       - a map    → folded over the default, e.g. {:ttl :1h}
       - false    → caching off for every request
     → HIVE_AGENT_CACHE_TTL env var (\"1h\" | \"5m\")
     → nil

   The 1h lifetime is the one setting an operator actually needs: a loop whose
   tool calls outlast the 5-minute default pays the write premium again on
   every turn, and only the operator knows how slow their tools are. Never
   throws — config.edn is a soft dep."
  []
  (let [cfg (config-edn-value [:services :agent :cache-policy])]
    (cond
      (map? cfg)   cfg
      (false? cfg) false
      :else        (let [e (some-> (System/getenv "HIVE_AGENT_CACHE_TTL") str/lower-case)]
                     (case e
                       "1h" {:ttl :1h}
                       "5m" {:ttl :5m}
                       nil)))))

(m/=> resolve-cache-policy [:=> [:cat] [:or :nil [:= false] :map]])

(defn resolve-reasoning
  "The operator's reasoning options per wire, from config.edn
   [:services :agent :reasoning], e.g.
     {:anthropic {:effort :high :display :summarized}
      :responses {:effort :medium}
      :openai-compat {:effort :high}}
   or nil. Values are validated where a request is built
   (`hive-agent.llm.reasoning/for-wire`). Never throws."
  []
  (let [cfg (config-edn-value [:services :agent :reasoning])]
    (when (map? cfg) cfg)))

(m/=> resolve-reasoning [:=> [:cat] [:maybe :map]])

(defn resolve-agent-default-effort
  "The default reasoning-effort level a ling runs at when its spawn names
   none, from config.edn [:agent-defaults :ling :effort] (a canonical level
   keyword or its string spelling, e.g. :high or \"high\"). nil when the key
   is absent, unreadable, or not one of `reasoning/effort-order`, which
   leaves the request to the provider default
   ([:services :agent :reasoning <wire>]). Never throws, so a typo in the
   config cannot refuse every spawn."
  []
  (let [v (config-edn-value [:agent-defaults :ling :effort])
        k (cond (keyword? v) v
                (string? v)  (keyword (str/trim v))
                :else        nil)]
    (when (contains? reasoning/effort-set k) k)))

(m/=> resolve-agent-default-effort [:=> [:cat] [:maybe :keyword]])