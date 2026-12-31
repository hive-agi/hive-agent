;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.mcp-tool
  "MCP-tool surface for the multi-provider ling-wave.

   Exposes dispatch/status/collect/kill as a top-level `ling-wave` MCP tool so
   any MCP client can fan one task across N provider members, track them as one
   wave, and fold their outcomes. The wave rides the EXISTING IHeadlessBackend
   (hive-agent.loop.headless-adapter/make-bb-backend → LLMRouter), so a member's
   :provider/:model/:auth/:profile select its real provider per call.

   A single process wave instance holds the wave-registry + completion sink so
   status/collect/kill resolve a wave launched by a prior dispatch call.

   Wire shim only: params are coerced by hive-agent.swarm.wave-params and
   hive-agent.swarm.ling-wave stays a plain Clojure API."
  (:require [clojure.string :as str]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.swarm.wave-latch :as wl]
            [hive-agent.swarm.wave-params :as wp]
            [taoensso.timbre :as log]
            [hive-agent.llm.router :as router]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.sixth-sense.arm :as arm]
            [hive-agent.provider.host :as host]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.loop.wave-wait :as wave-wait]
            [hive-agent.tools.caller :as caller]))

(defn effort-property
  "The JSON-schema property of a reasoning-effort param: a string enum read
   from `reasoning/effort-order`, described by DESCRIPTION."
  [description]
  {:type "string"
   :enum (mapv name reasoning/effort-order)
   :description description})

;; =============================================================================
;; Process-singleton wave (lazy over the real bb backend; injectable for tests)
;; =============================================================================

(defonce ^:private wave-instance (atom nil))

(defn set-wave!
  "Inject the McpLingWave the tool operates over (tests use an echo-backed one).
   Returns the wave."
  [wave]
  (reset! wave-instance wave))

(defn update-wave!
  "Apply F (and ARGS) to the injected wave, as swap! does. Returns the new
   wave. Used to re-point a live wave's :resolve-fn / :known-providers."
  [f & args]
  (apply swap! wave-instance f args))

(defn default-routing-env
  "The routing env of a wave built without the addon's composition root:
   `provider.host/routing-env` with no CLI subscriptions."
  []
  (host/routing-env {}))

(defn- build-default-wave
  "Build the production wave over the bb-ling backend (LLMRouter-backed),
   routing its members through `default-routing-env`."
  []
  (if-let [make-backend (requiring-resolve
                          'hive-agent.loop.headless-adapter/make-bb-backend)]
    (if-let [backend (make-backend)]
      (lw/->ling-wave backend (pwave/substrate-opts (default-routing-env)))
      (throw (ex-info "ling-wave: bb backend unavailable" {})))
    (throw (ex-info "ling-wave: make-bb-backend unresolvable" {}))))

(defn- wave []
  (or @wave-instance (reset! wave-instance (build-default-wave))))

;; =============================================================================
;; MCP response shaping
;; =============================================================================

(defn- mcp-edn [v]
  {:type "text" :text (pr-str v)})

(defn- mcp-error [category details]
  {:type "text" :text (pr-str {:error category :details details}) :isError true})

(def ^:private nested-route-note
  "Why a caller who reached us through `swarm ling-wave <verb>` may be unable to
  pass the parameter we are refusing them for.

  `contribute-commands!` adds ROUTING to the consolidated swarm tool. Whether
  it also adds our params to that tool's inputSchema depends on the host
  folding the contribution's :params in (hive-mcp.tools.composite/
  build-merged-tool, applied from server.routes/make-tool). On a host that
  does not, `providers`, `expected` and `allow_shared_profile` have no slot on
  the swarm tool and cannot be sent through it, however the caller spells
  them. Naming the standalone tool here turns a dead end into a redirection,
  because the error is otherwise indistinguishable from the caller having
  simply forgotten an argument."
  (str "If you called this as `swarm ling-wave ...` and the host did not fold "
       "this contribution's params into the swarm schema, that route cannot "
       "carry this parameter. The standalone `ling-wave` tool always can."))

;; =============================================================================
;; Param coercion — MCP JSON delivers strings + string/keyword-keyed objects
;; =============================================================================

;; =============================================================================
;; Command handlers
;; =============================================================================

(defn handle-dispatch
  "Fan a task across N provider members. Returns {wave-id roster}, plus
   :sixth-sense (`arm/arm`) when the caller is known: the line telling the
   spawner to `ss tune` + `ss drain` for the members it just launched.

   Spec construction sits inside the try: a malformed param is refused as
   :wave/invalid-spec. This fn is also a RAW leaf of `swarm-contribution`, so
   nothing above it (handle-ling-wave's catch) guards the nested route. A
   refused route answers its :cause and the fields that say what to do."
  [params]
  (try
    (let [spec (wp/wave-spec-from-params
                ;; no transport stamps the call of a ling that runs in here
                (cond-> params caller/*ling-id* (assoc :_caller_id caller/*ling-id*)))]
      (if (empty? (:providers spec))
        (mcp-error :wave/no-providers {:hint "Pass :providers [{:provider …} …]."
                                       :note nested-route-note})
        (let [h      (lw/launch! (wave) spec)
              run-id (:run-id spec)
              latch  (when run-id
                       (try (wl/provision! run-id (:size h))
                            (catch Throwable _ nil)))
              armed  (arm/arm (:spawner spec))]
          (mcp-edn (cond-> {:wave-id (:wave-id h)
                            :size    (:size h)
                            :roster  (mapv #(select-keys % [:ling-id :provider :model
                                                            :profile :task-id :auth-mode])
                                           (:members h))}
                     run-id (assoc :run-id run-id)
                     latch  (assoc :latch latch
                                   :watch-cmd (str "bin/wave-watch.sh " run-id " " (:size h) " 600 5"))
                     armed  (assoc :sixth-sense armed))))))
    (catch clojure.lang.ExceptionInfo e
      ;; A spec validation failure (ex-data names its :param) carries our own
      ;; message and no value, so it is safe to return and tells the caller what
      ;; to fix. Any other failure may wrap provider or credential data: answer
      ;; generically and keep only the non-secret keys.
      (let [d (ex-data e)]
        (mcp-error :wave/invalid-spec
                   (merge {:message (if (:param d)
                                      (.getMessage e)
                                      "Wave dispatch failed; check provider configuration")}
                          (select-keys d [:error :available :param :cause :member-index
                                          :vendor :wanted :reachable :hint :fix :env
                                          :offenders :got :provider :model-vendor :pin :auth])))))))

(defn handle-status
  "Per-member status roster for a wave."
  [{:keys [wave_id]}]
  (if-let [roster (lw/wave-status (wave) wave_id)]
    (mcp-edn {:wave-id wave_id :members roster})
    (mcp-error :wave/not-found {:wave-id wave_id})))

(defn collect-waiter
  "The agent id of the ling that blocks in this collect: the ling whose
   delegated tool call is running (hive-agent.tools.caller/*ling-id*), else
   the transport's `_caller_id`. nil when neither names one. The stall
   watchdog keys its waits by the same agent id."
  [{:keys [_caller_id]}]
  (or (some-> caller/*ling-id* str not-empty)
      (some-> _caller_id str not-empty)))

(defn handle-collect
  "Block up to :timeout_ms (default 30000) for member outcomes; fold them.
   :deadline_policy \"sliding\" re-arms the deadline while any member's turn
   count still advances (up to :max_wall_ms, default 6x the timeout), so a
   member granted more turns is not folded as :pending by a fixed clock.

   While it blocks, the calling ling is registered in
   hive-agent.loop.wave-wait with the wave's member pulse, so the stall
   watchdog tells this wait from a stuck run."
  [{:keys [wave_id timeout_ms deadline_policy max_wall_ms return_on] :as params}]
  (let [waiter (collect-waiter params)]
    (when waiter (wave-wait/mark! waiter wave_id))
    (try
      (if-let [outcomes (lw/wave-collect! (wave) wave_id
                                          (cond-> {}
                                            waiter          (assoc :waiter waiter)
                                            return_on       (assoc :return-on (wp/->kw return_on))
                                            timeout_ms      (assoc :timeout-ms (wp/->long "timeout_ms" timeout_ms))
                                            deadline_policy (assoc :deadline-policy (wp/->kw deadline_policy))
                                            max_wall_ms     (assoc :max-wall-ms (wp/->long "max_wall_ms" max_wall_ms))))]
        (mcp-edn {:wave-id wave_id :outcomes outcomes})
        (mcp-error :wave/not-found {:wave-id wave_id}))
      (finally (when waiter (wave-wait/clear! waiter))))))

(defn handle-kill
  "Tear down every member of a wave."
  [{:keys [wave_id]}]
  (if-let [res (lw/wave-kill! (wave) wave_id)]
    (mcp-edn res)
    (mcp-error :wave/not-found {:wave-id wave_id})))

(defn- expected-count
  "`expected` as a positive long, or an mcp-error explaining why it is required.

  It used to default to 0, and a latch of zero expected members reports
  `:complete? true` on its first read. So a caller who could not pass the
  parameter was told the wave had FINISHED before any member started, which is
  worse than an error: it is a wrong answer wearing the shape of a right one."
  [expected verb]
  (let [n (try (long (or expected 0)) (catch Exception _ 0))]
    (if (pos? n)
      n
      (mcp-error :wave/no-expected
                 {:hint (str "Pass :expected, the member count this latch waits for. "
                             "A latch with 0 expected reports complete? true immediately.")
                  :verb verb
                  :note nested-route-note}))))

(defn handle-provision
  "Ensure the per-run counting consumer for :wave_id (the run-id) on HIVE_WAVE
   with :expected member count, so completions accrue before members finish.
   Returns the initial latch-state."
  [{:keys [wave_id expected]}]
  (if (str/blank? (str wave_id))
    (mcp-error :wave/no-wave-id {:hint "Pass :wave_id (the run-id)."})
    (let [n (expected-count expected "provision")]
      (if (map? n) n (mcp-edn (wl/provision! wave_id n))))))

(defn handle-watch
  "One-shot latch read for :wave_id: {:done :expected :pending :complete?}.
   The zero-token BLOCKING poll is bin/wave-watch.sh, not this call."
  [{:keys [wave_id expected]}]
  (if (str/blank? (str wave_id))
    (mcp-error :wave/no-wave-id {:hint "Pass :wave_id (the run-id)."})
    (let [n (expected-count expected "watch")]
      (if (map? n) n (mcp-edn (wl/watch wave_id n))))))

;; =============================================================================
;; Dispatch
;; =============================================================================

(def ^:private command-handlers
  {"dispatch"  #'handle-dispatch
   "status"    #'handle-status
   "collect"   #'handle-collect
   "kill"      #'handle-kill
   "provision" #'handle-provision
   "watch"     #'handle-watch})

(defn handle-ling-wave
  "Top-level dispatcher. Routes on :command; never lets an exception escape."
  [{:keys [command] :as params}]
  (try
    (if-let [h (get command-handlers command)]
      (h params)
      (mcp-error :wave/unknown-command
                 {:command command :available (vec (sort (keys command-handlers)))}))
    (catch Throwable _
      (log/warn "[ling-wave] handler exception" {:command command})
      (mcp-error :wave/exception {:message "Wave operation failed"}))))

;; =============================================================================
;; Tool definition
;; =============================================================================

(def ^:private key-vendors
  "The key providers the router can reach, read once at load for the texts."
  (router/known-provider-keys))

(def auth-property
  "The wave-level `auth` property: text built from the vendor table."
  {:type        "string"
   :enum        ["oauth" "api-key"]
   :default     "oauth"
   :description (vendors/auth-description vendors/seed-table key-vendors)})

(def member-auth-property
  "A member's `auth` property: the wave-level one, described in one line."
  (assoc auth-property :description "Overrides the wave's auth for this member (oauth | api-key)."))

(def tool-def
  {:name "ling-wave"
   :description
   (str "Run N multi-provider subagent (ling) instances as one addressable wave "
        "and control them.\n"
        "  dispatch — fan a task across :providers (each {provider?, model?, auth?, profile?, count?, cwd?, tier?, turn_budget?, token_budget?, time_budget_ms?}); "
        "returns {wave-id, roster}. :strategy replicate|spread|zip. "
        "Members run on their vendor's OAuth subscription unless auth=api-key (wave-level or per member). "
        "Claude members on the direct OAuth route REQUIRE :profile (per-account isolation) unless :allow_shared_profile true. "
        "A member whose provider or model the host cannot route is refused at dispatch, before any member spawns. "
        "A member's turns are a LEASE: turn_budget {initial, hard_cap, max_extensions, "
        "judge (vitals|policy|llm|hivemind), wrap_up, judge_model, warn_pct, escalation_ladder, escalate_after}; "
        "the member is warned once per grant while it still has turns left (warn_pct, default 25) so its "
        "request_turns tool can fire before the run ends. What the lease cannot give, and any minutes, become "
        "a plea to you while the member keeps working: answer it with ss reply (silence is a denial), or extend "
        "a member unasked with ss grant. A member that runs out gets one wrap-up turn to report. "
        "With escalation_ladder (models cheapest-first) a member that burns a whole lease without ever asking "
        "is escalated instead of merely extended: it writes a handover, the run ends, and the result's "
        "budget.escalate_to names the model the work should continue on. "
        "Its token_budget bounds context reconstruction, keeping cheap workers "
        "from inheriting the coordinator's larger context. wave-level token_budget is the default; member-level wins. "
        "time_budget_ms is the member's time lease (absent or 0: the host's, 3 h unless configured). Time queued for a heavy slot "
        "or slept on a rate limit is not charged, and you extend it with minutes. Once it passes, the run gets one tool-less wrap-up turn and ends with termination time-budget (announced truncated, collectable). "
        "tier cheap withholds explicit models so the configured cheap ling default wins; tier frontier permits model selection.\n"
        "  status   — per-member status roster for :wave_id.\n"
        "  collect  — block up to :timeout_ms (default 30000) for member outcomes; fold them. "
        ":deadline_policy sliding re-arms the deadline while members still make progress.\n"
        "  kill     — tear down every member of :wave_id.\n"
        "  provision— ensure the per-run counting consumer for :wave_id + :expected so completions accrue (dispatch auto-runs this when :wave_id is given).\n"
        "  watch    — one-shot latch read for :wave_id: {done, expected, pending, complete?}. Zero-token blocking poll is bin/wave-watch.sh.")
   :inputSchema
   {:type "object"
    :properties
    {"command"   {:type "string" :enum (vec (sort (keys command-handlers)))
                  :description "Operation to perform."}
     "task"      {:type "string" :description "[dispatch] Task for replicate/zip strategies."}
     "tasks"     {:type "array" :items {:type "string"}
                  :description "[dispatch] Task set for spread/zip strategies."}
     "auth"      auth-property
     "providers" {:type "array"
                  :items {:type "object"
                          :properties {"provider" {:type "string"
                                                   :description (vendors/provider-description
                                                                 vendors/seed-table)}
                                       "model"    {:type "string"
                                                   :description (str "Model id or family name (opus, sonnet, k3, "
                                                                     (:default-model (vendors/route-entry vendors/seed-table :openai :substrate/oauth-direct))
                                                                     ", ...); a vendor alias picks that vendor's default model.")}
                                       "auth"     member-auth-property
                                       "profile"  {:type "string"}
                                       "fallback_models" {:type "array" :items {:type "string"}
                                                          :description "Models this member falls back to, in order, when its own model's call fails (a model name is accepted too). Overrides the host's default fallback chain."}
                                       "count"    {:type "integer"}
                                       "cwd"      {:type "string"
                                                   :description "Working directory the member's tools run in (absolute path)."}
                                       "tier"     {:type "string" :enum ["cheap" "frontier"]
                                                   :description "Worker tier. cheap withholds model selection; frontier permits an explicit model."}
                                       "llm_cred" {:type "object" :description "Per-member cloud credentials; never returned in a roster."}
                                       "turn_budget" {:type "object"
                                                      :description "This member's turn lease; overrides the wave-level turn_budget."}
                                       "token_budget" {:type "integer"
                                                       :description "This member's context-reconstruction token budget; overrides wave-level token_budget."}
                                       "time_budget_ms" {:type "integer"
                                                         :description "This member's wall-clock budget in ms; overrides wave-level time_budget_ms. Absent or 0: the host's time lease, 3 h unless configured."}
                                       "effort" (effort-property "This member's reasoning effort; overrides wave-level effort.")}}
                  :description "[dispatch] One member per provider spec (×:count)."}
     "strategy"  {:type "string" :enum ["replicate" "spread" "zip"]
                  :description "[dispatch] How tasks map onto members. Default replicate."}
     "allow_shared_profile" {:type "boolean"
                             :description "[dispatch] Permit Claude direct-OAuth members without :profile (unsafe)."}
     "turn_budget" {:type "object"
                    :properties {"initial"        {:type "integer" :description "First grant of turns (default 80)."}
                                 "hard_cap"       {:type "integer" :description "Ceiling for policy/llm grants (default 4x initial). The vitals judge grows the lease past it, up to ceiling, while the run reads live."}
                                 "ceiling"        {:type "integer" :description "Absolute turn limit even for a live run under the vitals judge (default 20x initial, 1000 when initial is not given)."}
                                 "max_extensions" {:type "integer" :description "How many grants may be recorded (default 3)."}
                                 "judge"          {:type "string" :enum ["vitals" "policy" "llm" "hivemind"]
                                                   :description "Who decides. vitals (default): read the run's vitals; grant a live one, send a stuck or unclear one to the parent hivemind (TURN BUDGET REQUEST ask; silence is a deny). policy: rule chain, denies unasked extensions. llm: a second agent reads the transcript tail. hivemind: always ask the parent coordinator."}
                                 "judge_to"       {:type "array" :items {:type "string"}
                                                   :description "Coordinator ids to ask, in order, instead of the parent (one id as a plain string is accepted too); an asked hivemind may defer to another (at most 4 hops)."}
                                 "wrap_up"        {:type "boolean" :description "One tool-less report turn when finally exhausted (default true)."}
                                 "judge_model"    {:type "string" :description "Model the llm judge uses (default: the router's default)."}}
                    :description "[dispatch] Turn lease for every member that carries none of its own."}
     "token_budget" {:type "integer"
                     :description "[dispatch] Context-reconstruction token budget for every member that carries none of its own."}
     "time_budget_ms" {:type "integer"
                       :description "[dispatch] Wall-clock budget (ms) for every member that carries none of its own. On expiry the run gets one wrap-up turn and ends with termination time-budget. Absent or 0: the host's time lease, 3 h unless configured."}
     "effort"     (effort-property "[dispatch] Reasoning effort for every member that names none of its own; each provider clamps it to the nearest level its wire accepts. An unknown level refuses the whole wave before any member spawns. Absent: each provider's default.")
     "wave_id"    {:type "string" :description "[dispatch/status/collect/kill/provision/watch] The wave/run-id. On dispatch, pre-provisions the latch."}
     "expected"   {:type "integer" :description "[provision/watch] Expected member count (M) for the latch."}
     "timeout_ms" {:type "integer" :description "[collect] Max ms to wait for outcomes. Default 30000."}
     "deadline_policy" {:type "string" :enum ["fixed" "sliding"]
                        :description "[collect] fixed: one deadline of timeout_ms. sliding: the deadline re-arms while any member's turn count advances, up to max_wall_ms."}
     "return_on" {:type "string" :enum ["failure"]
                  :description "[collect] failure: answer as soon as a member is dead (its provider call timed out or it failed) instead of waiting out the other members; the rest show :pending."}
     "max_wall_ms" {:type "integer" :description "[collect] Hard ceiling for a sliding deadline. Default 6x timeout_ms."}
     "member_timeout_ms" {:type "integer" :description "[dispatch] How long each member's loop may run before the backend reports a collect timeout. Default: the backend's headless dispatch timeout."}}
    :required ["command"]}
   :handler handle-ling-wave})

;; =============================================================================
;; Nested-subdomain contribution — `swarm ling-wave <verb>`
;; =============================================================================

(defn- live-leaf
  "A raw-fn leaf that looks `handler-sym` up in this namespace AS IT IS AT CALL
   TIME. The command registry keeps the leaf handed to it at mount; an in-place
   reload (clj-reload) removes and recreates this namespace, minting new Vars,
   so a leaf closed over the mount-time Vars would keep running the old code
."
  [handler-sym]
  (fn [params]
    ((ns-resolve (the-ns 'hive-agent.swarm.mcp-tool) handler-sym) params)))

(def swarm-contribution
  "Contribution map for hive-mcp.extensions.registry/contribute-commands! so the
   wave verbs are also reachable as `swarm ling-wave dispatch|status|collect|kill`
   next to `swarm agent`/`swarm wave`. Leaves are RAW fns (not vars): the swarm
   CLI dispatcher's leaf check is (fn? node), which a var fails. Each leaf
   resolves its handler per call (`live-leaf`), so a reload of this namespace
   is live without re-contributing.

   :params is the standalone tool's own inputSchema properties minus the
   root's `command`. The host folds a contribution's :params into the swarm
   tool's advertised schema (hive-mcp.tools.composite/build-merged-tool);
   without them the nested route has no slot for `providers`, and the MCP
   layer drops any param the schema does not declare, so dispatch through
   `swarm ling-wave` could only ever answer :wave/no-providers."
  {"ling-wave"
   {:handler {:dispatch  (live-leaf 'handle-dispatch)
              :status    (live-leaf 'handle-status)
              :collect   (live-leaf 'handle-collect)
              :kill      (live-leaf 'handle-kill)
              :provision (live-leaf 'handle-provision)
              :watch     (live-leaf 'handle-watch)}
    :params  (dissoc (get-in tool-def [:inputSchema :properties]) "command")
    :description (str "Run N multi-provider lings as one wave: dispatch (fan a "
                      ":task across :providers), status, collect, kill. See the "
                      "standalone `ling-wave` tool for the full param schema.")}})
