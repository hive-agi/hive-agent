;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wave-params
  "L1: MCP params of `ling-wave dispatch` coerced into a wave-spec.

   Pure. MCP JSON delivers strings and string- or keyword-keyed objects, and a
   param the host's schema has no slot for arrives as its JSON text. Every
   refusal is an ex-info whose data names the :param, which the tool surface
   returns to the caller as-is."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.reasoning :as reasoning]))

(defn normalize-effort
  "`effort` as a canonical reasoning-effort keyword; nil stays nil. An unknown
   level throws :reasoning/invalid-effort naming the :param and the accepted
   levels (`reasoning/effort-order`)."
  [v]
  (when (some? v)
    (try (reasoning/canonical-effort v)
         (catch clojure.lang.ExceptionInfo e
           (throw (ex-info (ex-message e) (assoc (ex-data e) :param "effort") e))))))

(defn ->kw
  "Coerce a provider/strategy token to a keyword. Passes keywords through."
  [x]
  (cond
    (keyword? x) x
    (string? x)  (keyword x)
    :else        x))

(defn kget
  "Read k from a map whose keys may be keyword or string."
  [m k]
  (if (contains? m k) (get m k) (get m (name k))))

(defn decode-json-param
  "A structured param the host's schema has no slot for reaches us as its JSON
   TEXT, not as data: the client serializes what the advertised inputSchema does
   not declare. Decode a string; pass data through. Mapping over the raw string
   would walk its characters, which is how `providers` once crashed `kget`."
  [param-name v]
  (if (string? v)
    (try (json/read-str v)
         (catch Exception e
           (throw (ex-info (str "`" param-name "` arrived as a string that is not JSON")
                           {:param param-name :value v} e))))
    v))

(defn ->long
  "An integer param, accepting the numeric string a schema-less route sends."
  [param-name v]
  (cond
    (integer? v) (long v)
    (and (string? v) (parse-long (str/trim v))) (parse-long (str/trim v))
    :else (throw (ex-info (str "`" param-name "` must be an integer")
                          {:param param-name :value v}))))

(defn sequential-param
  "Decode `v` and require an array, so a lone object or scalar is refused by name
   instead of being walked as a collection of map entries or characters."
  [param-name v]
  (let [decoded (decode-json-param param-name v)]
    (when-not (or (nil? decoded) (sequential? decoded))
      (throw (ex-info (str "`" param-name "` must be an array")
                      {:param param-name :value v})))
    decoded))

(defn- pick-first
  "The first of the KEYS present in M whose value is non-nil, else nil.
   Accepts snake and kebab spellings of one key."
  [m & ks]
  (some (fn [k] (let [x (kget m k)] (when (some? x) x))) ks))

(defn- judge-to-value
  "A :judge_to value as the lease carries it: one hivemind id as given, or an
   ordered list of peers coerced to strings."
  [judge-to]
  (if (string? judge-to)
    judge-to
    (mapv str (sequential-param "turn_budget.judge_to" judge-to))))

(defn- wrap-up-value
  "The :wrap-up? boolean for WRAP: true for boolean true or the string
   \"true\", false for anything else the spec carries."
  [wrap]
  (contains? #{true "true"} wrap))

(defn- turn-budget-fields
  "Every lease field M carries, coerced, as a map. A field absent from M is
   absent here. This allowlist IS the tool surface."
  [m]
  (let [initial (pick-first m :initial :max_turns :max-turns)
        cap     (pick-first m :hard_cap :hard-cap)
        maxext  (pick-first m :max_extensions :max-extensions)
        judge   (pick-first m :judge)
        wrap    (pick-first m :wrap_up :wrap-up :wrap_up? :wrap-up?)
        jmodel  (pick-first m :judge_model :judge-model)
        warn    (pick-first m :warn_pct :warn-pct)
        escaft  (pick-first m :escalate_after :escalate-after)
        ladder  (pick-first m :escalation_ladder :escalation-ladder)
        ask-to  (pick-first m :ask_timeout_ms :ask-timeout-ms)
        ceiling (pick-first m :ceiling)
        ;; who a stuck run is put to: one hivemind id, or an ordered list
        ;; of peers (a silent one passes the question to the next)
        judge-to (pick-first m :judge_to :judge-to)]
    (cond-> {}
      (some? ceiling) (assoc :ceiling (->long "turn_budget.ceiling" ceiling))
      (some? judge-to) (assoc :judge-to (judge-to-value judge-to))
      (some? initial) (assoc :initial (->long "turn_budget.initial" initial))
      (some? cap)     (assoc :hard-cap (->long "turn_budget.hard_cap" cap))
      (some? maxext)  (assoc :max-extensions (->long "turn_budget.max_extensions" maxext))
      (some? judge)   (assoc :judge (->kw judge))
      (some? wrap)    (assoc :wrap-up? (wrap-up-value wrap))
      (some? jmodel)  (assoc :judge-model (str jmodel))
      (some? warn)    (assoc :warn-pct (->long "turn_budget.warn_pct" warn))
      (some? escaft)  (assoc :escalate-after (->long "turn_budget.escalate_after" escaft))
      (some? ask-to)  (assoc :ask-timeout-ms (->long "turn_budget.ask_timeout_ms" ask-to))
      (some? ladder)  (assoc :escalation-ladder
                             (mapv str (sequential-param "turn_budget.escalation_ladder" ladder))))))

(defn normalize-turn-budget
  "Coerce a turn-budget spec (JSON object, keyword- or string-keyed, snake or
   kebab) into the lease vocabulary hive-agent.loop.budget/initial reads:
   {:initial :hard-cap :max-extensions :judge :wrap-up? :judge-model :warn-pct
    :escalation-ladder :escalate-after :ask-timeout-ms}.
   nil -> nil, meaning the backend's defaults.

   :ask-timeout-ms is how long a :hivemind judge waits for its grant reply;
   budget/initial carries it untouched and hive-agent.loop.budget.hivemind-judge
   reads it off the budget, falling back to its default-ask-timeout-ms.

   This allowlist IS the tool surface. A lease key missing from it is dropped
   here, and the behaviour it configures is unreachable from `swarm dispatch`
   however well it works inside the kernel."
  [v]
  (when-some [m (decode-json-param "turn_budget" v)]
    (when-not (map? m)
      (throw (ex-info (str "`turn_budget` must be an object "
                           "{initial, hard_cap?, max_extensions?, judge?, wrap_up?, judge_model?, "
                           "warn_pct?, escalation_ladder?, escalate_after?, ask_timeout_ms?}")
                      {:param "turn_budget" :value v})))
    (turn-budget-fields m)))

(defn normalize-tier
  "Normalize a worker role. :cheap deliberately owns no explicit model: the
   backend resolves the configured cheap ling default. :frontier may select a
   model explicitly. nil preserves the legacy direct-wave behavior."
  [v]
  (when-some [tier (->kw v)]
    (if (contains? #{:cheap :frontier} tier)
      tier
      (throw (ex-info "tier must be cheap or frontier"
                      {:param "tier" :value v})))))

(def auth-values
  "The `auth` spellings a caller may send, and what each means."
  {"oauth" :oauth "api-key" :api-key})

(defn normalize-auth
  "`auth` as :oauth or :api-key; nil stays nil (the default, OAuth). Anything
   else is refused naming the accepted values."
  [v]
  (when (some? v)
    (or (get auth-values (if (keyword? v) (name v) v))
        (throw (ex-info "auth must be oauth or api-key"
                        {:param "auth" :got v :available (vec (sort (keys auth-values)))})))))

(defn normalize-member-provider
  "A member's `provider` as a keyword, or a [vendor substrate] keyword pair
   when it is written \"vendor:substrate\" or as a 2-element array. nil stays
   nil (the model names the vendor)."
  [v]
  (cond
    (nil? v)     nil
    (keyword? v) v
    (string? v)  (if-let [i (str/index-of v ":")]
                   [(keyword (subs v 0 i)) (keyword (subs v (inc i)))]
                   (keyword v))
    (and (sequential? v) (= 2 (count v)) (every? #(or (string? %) (keyword? %)) v))
    (mapv ->kw v)
    :else (throw (ex-info "provider must be a name, \"vendor:substrate\" or [vendor, substrate]"
                          {:param "provider" :got v}))))

(defn member-fallbacks
  "The model ids a member falls back to when its own model's call fails, from
   its `fallback_models` (a model name or a list of them), blanks dropped; []
   when it names none. A member's chain wins over the host's default chain
   (provider.ling-route/plan)."
  [p]
  (let [v (or (kget p :fallback_models) (kget p :fallback-models))
        xs (cond (nil? v) [] (string? v) [v] (sequential? v) v
                 :else (throw (ex-info "fallback_models must be a model name or a list of them"
                                       {:param "fallback_models" :got v})))]
    (into [] (comp (map str) (remove str/blank?)) xs)))

(defn- require-object
  "P must be a map, else an ex-info naming PARAM and the expected shape.
   Returns P."
  [p message param]
  (when-not (map? p)
    (throw (ex-info message {:param param})))
  p)

(defn- member-cred
  "The :llm-cred map of P, keyword keys only, or nil. Throws when the value is
   present but not an object."
  [p]
  (let [cred (or (kget p :llm_cred) (kget p :llm-cred))]
    (when (and (some? cred) (not (map? cred)))
      (throw (ex-info "llm_cred must be an object" {:param "llm_cred"})))
    (when (some? cred)
      (into {} (map (fn [[k v]] [(->kw k) v])) cred))))

(defn- member-identity
  "The descriptor's :provider :auth :effort :tier, each absent when nil."
  [p]
  (let [provider (normalize-member-provider (kget p :provider))
        auth     (normalize-auth (kget p :auth))
        effort   (normalize-effort (kget p :effort))
        tier     (normalize-tier (or (kget p :tier) (kget p :role)))]
    (cond-> {}
      (some? provider) (assoc :provider provider)
      (some? auth) (assoc :auth auth)
      (some? effort) (assoc :effort effort)
      (some? tier) (assoc :tier tier))))

(defn- member-budgets
  "The descriptor's optional budgets, each coerced and absent when nil."
  [p]
  (let [tb (or (kget p :turn_budget) (kget p :turn-budget))
        token-budget (or (kget p :token_budget) (kget p :token-budget))
        time-budget (or (kget p :time_budget_ms) (kget p :time-budget-ms))]
    (cond-> {}
      (some? tb) (assoc :turn-budget (normalize-turn-budget tb))
      (some? token-budget) (assoc :token-budget (->long "token_budget" token-budget))
      (some? time-budget) (assoc :time-budget-ms (->long "time_budget_ms" time-budget)))))

(defn- member-placement
  "The descriptor's :model :profile :fallback-models :count :cwd :llm-cred,
   each absent when nil or empty. A cheap member omits its explicit model so
   configured cheap defaults win."
  [p tier]
  (let [fallbacks (member-fallbacks p)]
    (cond-> {}
      (and (kget p :model) (not= :cheap tier)) (assoc :model (kget p :model))
      (kget p :profile) (assoc :profile (kget p :profile))
      (seq fallbacks) (assoc :fallback-models fallbacks)
      (kget p :count) (assoc :count (->long "count" (kget p :count)))
      (kget p :cwd) (assoc :cwd (str (kget p :cwd)))
      (some? (or (kget p :llm_cred) (kget p :llm-cred)))
      (assoc :llm-cred (member-cred p)))))

(defn normalize-provider
  "Coerce one provider descriptor (keyword- or string-keyed) into the shape the
   planner consumes: {:provider? :model? :auth? :profile? :count? :cwd?
   :tier? :turn-budget? :token-budget? :time-budget-ms?}. :provider is optional when :model
   names the vendor. :cwd is the member's working directory, carried to its
   spawn ctx; :turn-budget is the member's turn lease and :token-budget
   bounds context reconstruction for that member; :time-budget-ms is the
   member's optional wall-clock budget (hive-agent.loop.time-budget). A cheap member
   deliberately omits an explicit model so configured cheap defaults win."
  [p]
  (require-object
   p
   "Each provider must be an object {provider?, model?, auth?, profile?, count?, cwd?, tier?, turn_budget?, token_budget?}"
   "providers")
  (let [tier (normalize-tier (or (kget p :tier) (kget p :role)))]
    (merge (member-identity p)
           (member-placement p tier)
           (member-budgets p))))

(defn normalize-strategy
  "Coerce a strategy token into a WaveStrategy kw. Accepts \"replicate\",
   :wave/replicate, \"wave/replicate\". nil → nil (planner defaults)."
  [s]
  (when s
    (let [k (->kw s)]
      (if (= "wave" (namespace k)) k (keyword "wave" (name k))))))

(defn- default-from
  "MEMBERS with K set to V wherever a member has none of its own."
  [members k v]
  (if (some? v)
    (mapv #(update % k (fn [x] (if (some? x) x v))) members)
    members))

(defn wave-spec-from-params
  "The wave-spec a `ling-wave dispatch` call describes. Wave-level
   turn_budget, token_budget, time_budget_ms, auth and effort are defaults; a
   member's own wins. An unknown effort, wave-level or a member's, throws
   :reasoning/invalid-effort. _caller_id, stamped by the transport, becomes
   :spawner."
  [{:keys [task tasks providers strategy allow_shared_profile wave_id member_timeout_ms
           turn_budget token_budget time_budget_ms auth effort _caller_id]}]
  (let [wave-effort (normalize-effort effort)
        providers (sequential-param "providers" providers)
        tasks     (sequential-param "tasks" tasks)
        wave-tb   (normalize-turn-budget turn_budget)
        wave-token-budget (when (some? token_budget)
                            (->long "token_budget" token_budget))
        wave-time-budget (when (some? time_budget_ms)
                           (->long "time_budget_ms" time_budget_ms))
        members   (-> (mapv normalize-provider providers)
                      (default-from :turn-budget wave-tb)
                      (default-from :token-budget wave-token-budget)
                      (default-from :time-budget-ms wave-time-budget)
                      (default-from :auth (normalize-auth auth))
                      (default-from :effort wave-effort))
        ;; The caller the transport stamped on the request is the wave's
        ;; spawner: every member is registered under it, so their shouts
        ;; reach that one coordinator session and no other.
        spawner   (when-not (str/blank? (str _caller_id)) (str _caller_id))]
    (cond-> {:task      task
             :providers members
             :strategy  (normalize-strategy strategy)}
      (seq tasks)                                 (assoc :tasks (vec tasks))
      (contains? #{true "true"} allow_shared_profile) (assoc :allow-shared-profile? true)
      wave_id                                     (assoc :run-id wave_id)
      spawner                                     (assoc :spawner spawner)
      member_timeout_ms                           (assoc :member-timeout-ms
                                                         (->long "member_timeout_ms" member_timeout_ms)))))
