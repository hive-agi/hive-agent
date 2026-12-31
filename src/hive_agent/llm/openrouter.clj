(ns hive-agent.llm.openrouter
  "OpenAI-compatible HTTP BOUNDARY — multi-provider.

   Despite the legacy namespace name, this module speaks to any provider that
   uses the OpenAI /v1/chat/completions shape. It owns the wire: request
   building, headers, retries, SSE streaming, response parsing.

   WHICH provider, WHERE its request goes and WITH WHAT credential is not
   decided here — `hive-agent.llm.provider` answers all three, over
   provider.model (values), provider.policy (pure decisions) and
   provider.collect (config, secret store, environment). The provider-facing
   vars below are back-compat facades over that pipeline.

   Tier-B quirk fields (all optional, back-compat preserved):
     :auth-header-name       - HTTP header name for auth key (default \"Authorization\")
     :auth-scheme            - :bearer (default), :raw, or :api-key
     :url-template           - {:path-extra \"?api-version=...\" :vars #{:deployment}}
     :field-allowlist        - set of string keys to whitelist in request body (Gemini/Mistral strict-mode)
     :tool-incompatible-models - set of model strings OR :all (Venice, Perplexity)
     :response-extras-fn     - qualified symbol that extracts extras from response body (Perplexity citations)"
  (:require [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.core.async :as async]
            [clojure.string :as str]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.provider-schema :as pschema]
            [malli.core :as m]
            [hive-agent.llm.provider :as provider]
            [hive-agent.llm.provider.model :as pmodel]
            [hive-agent.llm.provider.policy :as policy]
            [hive-agent.llm.provider.collect :as collect]
            [hive-agent.llm.cache :as cache]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.config :as cfg]
            [hive-agent.llm.schema :as schema]
            [hive-agent.llm.http-error :as http-error]
            [hive-providers.openai.response :as wire-response]
            [hive-providers.openai.retry :as wire-retry])
  (:import [java.io BufferedReader InputStreamReader]))

;; =============================================================================
;; Reasoning-effort projections (the open multimethod, one method per wire)
;; =============================================================================

(def compat-effort-levels
  "The reasoning-effort levels the OpenAI-compatible wires accept, ascending
   (a subsequence of `reasoning/effort-order`)."
  [:minimal :low :medium :high :xhigh :max])

(defn- compat-effort
  "LEVEL clamped to `compat-effort-levels`, as the wire's string."
  [level]
  (name (reasoning/clamp-effort compat-effort-levels level)))

(defn- reasoning-effort-field
  "The `reasoning_effort` fragment Moonshot and Kimi read, or nil for a nil
   LEVEL."
  [_wire _model level]
  (when (some? level)
    {:reasoning_effort (compat-effort level)}))

;; ---------------------------------------------------------------------------
;; Per-model effort options (the data table)
;; ---------------------------------------------------------------------------

(def effort-option-table
  "provider -> model -> the `reasoning_effort` option each canonical effort
   level maps to on that model. A provider/model ABSENT here has no effort
   control and gets no `reasoning_effort` field (today's behaviour).

   Data, not branches: adding a model that accepts effort levels is a row.
   Source: Venice /api/v1/models, 2026-12-15 — deepseek-v4-1-flash-1214
   reports supportsReasoningEffort=true with reasoningEffortOptions
   [none low high max] and defaultReasoningEffort high. Hive's canonical
   levels are wider, so each clamps to the nearest option the model accepts
   (minimal->low, medium->high, xhigh/max/ultra->max); \"none\" passes
   through."
  {:venice {"deepseek-v4-1-flash-1214"
            {:none "none" :minimal "low" :low "low" :medium "high"
             :high "high" :xhigh "max" :max "max" :ultra "max"}}})

(defn effort-option
  "The accepted `reasoning_effort` string for canonical LEVEL on MODEL of
   PROVIDER, or nil when that provider/model has no entry in
   `effort-option-table`. Pure."
  ([provider model level]
   (effort-option provider model level effort-option-table))
  ([provider model level table]
   (let [opts (get-in table [(keyword provider) (str model)])]
     (when (and opts (some? level))
       (get opts (keyword level))))))

(defmethod reasoning/effort-projection :openrouter
  [_wire _model level]
  (when (some? level)
    {:reasoning {:effort (compat-effort level)}}))

(defmethod reasoning/effort-projection :moonshot
  [wire model level]
  (reasoning-effort-field wire model level))

(defmethod reasoning/effort-projection :kimi
  [wire model level]
  (reasoning-effort-field wire model level))

(defmethod reasoning/effort-projection :venice
  [_wire model level]
  (when-let [opt (effort-option :venice model level)]
    {:reasoning_effort opt}))

;; ---------------------------------------------------------------------------
;; Provider Registry
;; ---------------------------------------------------------------------------

(def provider-registry
  "SEED registry of OpenAI-compatible providers. The DEFINITION is
   `effective-registry`: the host config's :llm-providers extends, overrides
   and removes entries. See `hive-agent.llm.provider.model/seed-registry`."
  pmodel/seed-registry)

(def ^:private max-retries 5)
(def ^:private initial-backoff-ms 1000)
;; ---------------------------------------------------------------------------
;; Provider + Model Resolution
;; ---------------------------------------------------------------------------

(defn config-entry->registry-entry
  "Back-compat facade. See `hive-agent.llm.provider.policy/config-entry->registry-entry`."
  [entry]
  (policy/config-entry->registry-entry entry))

(defn config-providers
  "Back-compat facade. The COLLECTOR is
   `hive-agent.llm.provider.collect/config-providers`, which is the var the
   pipeline calls and the one a test must redefine."
  []
  (collect/config-providers))

(defn effective-registry
  "The seed overlaid with the host config's :llm-providers. Back-compat facade
   over `hive-agent.llm.provider/effective-registry`."
  []
  (provider/effective-registry))

(defn parse-model-prefix
  "Parse a `<provider>:<model>` prefix against the effective registry.
   Back-compat facade over `hive-agent.llm.provider/parse-model-prefix`."
  [model]
  (provider/parse-model-prefix model))

(defn resolve-provider
  "Resolve {:provider :registry :model} for request params.
   Back-compat facade over `hive-agent.llm.provider/resolve-provider`."
  [params]
  (provider/resolve-provider params))

(defn- get-api-key
  "Resolve the credential for a registry entry: explicit :api-key, then the
   hive-mcp secret store, then the entry's :api-key-env. See
   `hive-agent.llm.provider/api-key`."
  [params registry]
  (provider/api-key params registry))

;; ---------------------------------------------------------------------------
;; Tier-B: URL resolution
;; ---------------------------------------------------------------------------

(defn resolve-api-url
  "The effective API URL for a request, interpolating a :url-template when the
   entry carries one. Back-compat facade over
   `hive-agent.llm.provider/resolve-api-url`."
  [registry params]
  (provider/resolve-api-url registry params))

(defn venice-output-budget
  "Bound an explicit Venice completion request against both a conservative
   output cap and the remaining model context. The catalogue and server can
   disagree on context size; minimax-m27 uses the smaller published 198k
   window until an operator supplies a smaller :context-window. Other models
   use the caller/registry window when known. Estimate the serialized prompt
   (including tool schemas) conservatively at two characters per token and
   reserve 2048 tokens for framing and estimation error. No explicit budget
   means no :max_tokens field, preserving the provider's own default."
  [params model registry messages]
  (when-let [requested (:max_tokens params)]
    (if (and (= :venice (:provider registry))
             (number? requested)
             (pos? requested))
      (let [configured (or (:context-window params) (:context-window registry))
            known-window (when (and (number? configured) (pos? configured)) configured)
            window (if (= model "minimax-m27")
                     (min 198000 (or known-window 198000))
                     known-window)
            prompt (if window
                     (quot (inc (count (json/write-str {:messages messages
                                                       :tools (:tools params)}))) 2)
                     0)
            remaining (if window (max 1 (- window prompt 2048)) 16384)]
        (long (min requested 16384 remaining)))
      requested)))

;; ---------------------------------------------------------------------------
;; Request building
;; ---------------------------------------------------------------------------

(defn- build-request-body
  "Build the JSON request body. Accepts a pre-resolved :model string.

   The message array is passed through `message-integrity/normalize` first.
   An OpenAI-compatible API rejects a tool_call with no answering tool result
   just as Anthropic does, so this is the same boundary repair the Anthropic
   codec applies — here it covers every OpenAI-compat provider in the registry.

   Prompt caching: an entry that declares `:cache-control :anthropic-style`
   (OpenRouter) forwards a block marker to an Anthropic model unchanged, so the
   breakpoints are placed HERE for those requests — otherwise the system prompt,
   which is the largest stable span a ling sends, is re-read at full price on
   every turn of the loop. Any other provider/model pair is left untouched:
   `cache-control-style` answers nil and the body goes out as before.

   Tier-B quirk handling:
   - If :field-allowlist is present in registry, filter body keys to the allowlist.
   - If :tool-incompatible-models matches the current model, drop :tools and warn."
  ([params model registry]
   (let [prov     (:provider registry)
         messages (mapv #(reasoning/outbound-message prov %) (mi/normalize (:messages params)))
         messages (if (pmodel/cache-control-style registry model)
                    (cache/mark-openai-messages messages (:cache-policy params))
                    messages)
         effort    (or (:effort params) (get-in params [:reasoning :effort]))
         projected (when effort
                     (reasoning/effort-projection (some-> prov keyword) (str model) effort))
         base-body
         (cond-> {:model    model
                  :messages messages}
           (some? (:stream params))       (assoc :stream (boolean (:stream params)))
           (seq (:tools params))          (assoc :tools (:tools params))
           (:temperature params)          (assoc :temperature (:temperature params))
           (:max_tokens params)           (assoc :max_tokens (venice-output-budget params model registry messages))
           (:top_p params)                (assoc :top_p (:top_p params))
           (:stop params)                 (assoc :stop (:stop params))
           projected                      (merge projected))
         _ (when (and (:effort params) (nil? projected))
             (reasoning/note-ignored-effort (some-> prov keyword) model (:effort params)))

         ;; Strip tools for incompatible models
         base-body (if (and (:tools base-body)
                            (pmodel/tool-incompatible? registry model))
                     (do
                       (println (format "[openrouter] WARNING: model \"%s\" is incompatible with tool calling on provider %s — dropping :tools"
                                        model (:provider registry)))
                       (dissoc base-body :tools))
                     base-body)

         ;; Apply field allowlist (Gemini, Mistral strict-mode).
         ;; Allowlist spec uses strings for documentation clarity, but
         ;; base-body keys are keywords — coerce at select time.
         final-body (if-let [allowlist (:field-allowlist registry)]
                      (select-keys base-body (map keyword allowlist))
                      base-body)]
     final-body))
  ;; Back-compat arity: original call without registry (uses no quirk filtering)
  ([params model]
   (build-request-body params model {})))

(defn- with-cache-policy
  "Resolve the prompt-cache policy for this request at the boundary: an explicit
   `:cache-policy` on the params wins, otherwise the operator's config decides.
   Only read once per request, and only consulted by a provider that declares a
   cache-control dialect."
  [params]
  (if (contains? params :cache-policy)
    params
    (assoc params :cache-policy (cfg/resolve-cache-policy))))

(defn- with-reasoning
  "PARAMS with the reasoning options the request runs under: its own
   :reasoning, else the operator's :openai-compat entry; validated. The
   spawn's own :effort is projected later, per resolved provider, in
   build-request-body."
  [params]
  (let [opts (reasoning/for-wire :openai-compat params (cfg/resolve-reasoning))]
    (if opts (assoc params :reasoning opts) (dissoc params :reasoning))))

(defn- build-headers
  "Build HTTP headers for the request. Accepts optional extra headers from
   the provider registry (e.g. OpenRouter's HTTP-Referer).

   Tier-B quirk handling via :auth-header-name and :auth-scheme:
   - :bearer (default) — emit {\"Authorization\" \"Bearer <key>\"}
   - :api-key          — emit {<auth-header-name> <key>} e.g. {\"api-key\" <key>}
   - :raw              — emit {<auth-header-name> <key>} without prefix (same as :api-key but signals
                         that the key should be sent as-is, no scheme prefix)"
  ([api-key extra-headers auth-header-name auth-scheme]
   (let [header-name (or auth-header-name "Authorization")
         scheme      (or auth-scheme :bearer)
         auth-pair   (when api-key
                       (case scheme
                         :bearer  ["Authorization" (str "Bearer " api-key)]
                         :api-key [header-name api-key]
                         :raw     [header-name api-key]))]
     (cond-> {"Content-Type" "application/json"}
       auth-pair            (assoc (first auth-pair) (second auth-pair))
       (map? extra-headers) (merge extra-headers))))
  ;; Back-compat arity: defaults to Bearer scheme
  ([api-key extra-headers]
   (build-headers api-key extra-headers "Authorization" :bearer)))

(defn- request-headers
  "Headers for one request: the registry entry's, then the request's own
   :extra-headers over them (a provider adapter's per-request identity, e.g.
   the Kimi CLI client headers). A request without :extra-headers sends
   exactly the registry's headers."
  [api-key registry params]
  (build-headers api-key
                 (merge (:extra-headers registry) (:extra-headers params))
                 (:auth-header-name registry)
                 (:auth-scheme registry)))

;; ---------------------------------------------------------------------------
;; Response parsing
;; ---------------------------------------------------------------------------

(defn- parse-tool-call
  "Canonical tool call (arguments as JSON text), per hive-providers. The
   stream :index stays off: this namespace's consumers merge by id."
  [tc]
  (dissoc (wire-response/tool-call tc) :index))

(defn- extract-message
  [choice]
  (let [msg (:message choice)]
    (cond-> (merge {:role    (or (:role msg) "assistant")
                    :content (:content msg)}
                   (reasoning/from-openai-compat msg))
      (seq (:tool_calls msg))
      (assoc :tool_calls (mapv parse-tool-call (:tool_calls msg))))))

(defn parse-response
  "Parse a complete (non-streaming) OpenAI-compat response body."
  [body-str]
  (let [parsed (json/read-str body-str :key-fn keyword)
        choice (first (:choices parsed))]
    (when choice
      (-> (extract-message choice)
          (assoc :usage (:usage parsed) :usage-raw (:usage parsed))
          (assoc :model (:model parsed))))))

;; ---------------------------------------------------------------------------
;; Tier-B: Response extras extraction (Perplexity, etc.)
;; ---------------------------------------------------------------------------

(defn extract-perplexity-extras
  "Extract Perplexity-specific fields from the raw response body.
   Called when :response-extras-fn is set on a Perplexity registry entry.
   Returns a map of extra fields (citations, search_results, etc.)."
  [body-str]
  (let [parsed (json/read-str body-str :key-fn keyword)]
    (cond-> {}
      (:citations parsed)       (assoc :citations (:citations parsed))
      (:search_results parsed)  (assoc :search_results (:search_results parsed))
      (:return_images parsed)   (assoc :return_images (:return_images parsed)))))

(defn- extract-response-extras
  "If the registry has a :response-extras-fn, require and invoke it on the raw
   response body, returning a map of extra fields."
  [registry body-str]
  (when-let [sym (:response-extras-fn registry)]
    (try
      (let [ns-sym (symbol (namespace sym))
            fn-sym (symbol (name sym))]
        (require ns-sym)
        (let [f (resolve (symbol (str ns-sym)) fn-sym)]
          (if f
            (f body-str)
            (do
              (println (format "[openrouter] WARNING: response-extras-fn %s not found" sym))
              {}))))
      (catch Exception e
        (println (format "[openrouter] ERROR: failed to call response-extras-fn %s: %s"
                         sym (.getMessage e)))
        {}))))

;; ---------------------------------------------------------------------------
;; SSE streaming
;; ---------------------------------------------------------------------------

(defn- parse-sse-line
  "The JSON chunk of an SSE data LINE, or nil for anything else ([DONE], a
   comment, a keep-alive, unparseable data)."
  [line]
  (let [d (wire-response/sse-data line)]
    (when (map? d) d)))

(defn- extract-delta
  [chunk]
  (let [choice (first (:choices chunk))
        delta  (:delta choice)]
    (cond-> (merge {:role (or (:role delta) "assistant")}
                   (reasoning/from-openai-compat delta))
      (:content delta)
      (assoc :content (:content delta))

      (seq (:tool_calls delta))
      (assoc :tool_calls (mapv parse-tool-call (:tool_calls delta)))

      (:finish_reason choice)
      (assoc :finish_reason (:finish_reason choice)))))

(defn- stream-sse->channel
  [input-stream ch]
  (async/thread
    (try
      (with-open [rdr (BufferedReader. (InputStreamReader. input-stream "UTF-8"))]
        (loop []
          (when-let [line (.readLine rdr)]
            (when-let [chunk (parse-sse-line line)]
              (let [delta (extract-delta chunk)]
                (async/>!! ch delta)))
            (recur))))
      (catch Exception e
        (async/>!! ch {:error (.getMessage e)}))
      (finally
        (async/close! ch)))))

;; ---------------------------------------------------------------------------
;; Rate-limit / retry with exponential backoff
;; ---------------------------------------------------------------------------

(defn- sleep-ms [ms] (Thread/sleep (long ms)))

(defn- backoff-ms
  [attempt]
  (let [base (* initial-backoff-ms (Math/pow 2 attempt))
        jitter (rand-int (max 1 (int (/ base 4))))]
    (long (+ base jitter))))

(def ^:private retryable-statuses
  "Statuses treated as transient — retry w/ exponential backoff.
   429 = rate limit, 529 = overloaded, 402 = insufficient credits (transient
   when upstream balance restored)."
  #{429 529 402})

(defn- rate-limited?
  [response]
  (contains? retryable-statuses (:status response)))

(defn- parse-retry-after
  "Parse Retry-After header (seconds). Returns ms or nil."
  [resp]
  (wire-retry/retry-after-ms resp))

;; ---------------------------------------------------------------------------
;; Core HTTP calls
;; ---------------------------------------------------------------------------

(def default-timeouts
  "Connect and read deadlines for one HTTP attempt, in milliseconds.

   Without these the JDK waits forever, and a provider that accepts a
   connection and then stops writing hangs the whole agent run: the loop's
   abort flag is only read BETWEEN turns, so nothing downstream can rescue a
   blocked socket. Measured 2026-09-14, one Venice completion in a sixteen-run
   experiment never returned and stalled the experiment for the rest of the
   session.

   The read deadline is generous on purpose (a long completion is not a hang),
   and overridable per run through `:timeouts` on the request params, or per
   deployment through AGENT_LLM_CONNECT_TIMEOUT_MS / AGENT_LLM_READ_TIMEOUT_MS."
  {:conn-timeout   (or (some-> (System/getenv "AGENT_LLM_CONNECT_TIMEOUT_MS") parse-long) 15000)
   :socket-timeout (or (some-> (System/getenv "AGENT_LLM_READ_TIMEOUT_MS") parse-long) 300000)})

(defn resolve-timeouts
  "Deadlines for this request: caller's `:timeouts` over the registry's over the
   defaults. A nil or non-positive value means 'no deadline' and is dropped, so
   the old unbounded behaviour stays reachable but has to be asked for."
  [registry params]
  (->> (merge default-timeouts (:timeouts registry) (:timeouts params))
       (filter (fn [[_ v]] (and (number? v) (pos? v))))
       (into {})))

(defn- do-request
  [api-url headers body-map stream? timeouts]
  (let [opts (cond-> (merge {:headers headers
                             :body    (json/write-str body-map)
                             :throw-exceptions false}
                            (select-keys timeouts [:conn-timeout :socket-timeout]))
               stream? (assoc :as :stream))]
    (http/post api-url opts)))

(defn- timed-request
  "Run do-request and return [resp latency-ms]. Never throws: on network
   exception, including a timeout, returns [nil latency-ms exception-instance]."
  [api-url headers body-map stream? timeouts]
  (let [start (System/nanoTime)]
    (try
      (let [resp (do-request api-url headers body-map stream? timeouts)
            elapsed (long (/ (- (System/nanoTime) start) 1000000))]
        [resp elapsed nil])
      (catch Exception e
        (let [elapsed (long (/ (- (System/nanoTime) start) 1000000))]
          [nil elapsed e])))))

(defn- http-failure
  "The ex-info a terminal non-2xx RESPONSE becomes: the api error message and
   the detail map. A 429 also carries its Retry-After (`parse-retry-after`)
   so a 429 that spent its retries still tells rate-limit-park how long the
   provider asked to wait, instead of parking on the default. Pure."
  [provider-name resp attempt wall-ms]
  (let [body (http-error/error-body (:body resp))
        wait (when (= 429 (:status resp)) (parse-retry-after resp))]
    (ex-info (http-error/api-error-message provider-name (:status resp) body)
             (cond-> {:status (:status resp) :provider provider-name :attempts (inc attempt)
                      :body body :latency-ms wall-ms}
               wait (assoc :retry-after-ms wait)))))

(defn- do-request-with-retry
  "HTTP POST with retry on transient statuses. Throws ex-info whose message is
   `http-error/api-error-message` or `http-error/network-error-message`, preserving:
     :status     — HTTP status code
     :provider   — provider keyword
     :attempts   — retry count (1-based)
     :body       — response body text (`http-error/error-body`), every provider
     :latency-ms — total wall-time across all attempts
     :cause      — network failure message (`http-error/shown-text`), nil on HTTP errors

   A read or connect timeout arrives here as a network exception, so it is
   retried like any other transient failure and then surfaced with its latency,
   rather than hanging the caller forever."
  [api-url provider-name headers body-map stream? timeouts]
  (let [wall-start (System/nanoTime)]
    (loop [attempt 0]
      (let [[resp _ex-latency cause] (timed-request api-url headers body-map stream? timeouts)
            wall-ms (long (/ (- (System/nanoTime) wall-start) 1000000))]
        (cond
          ;; Network exception — not HTTP: surface immediately w/ latency
          (and cause (>= attempt max-retries))
          (throw (ex-info (http-error/network-error-message provider-name (.getMessage cause))
                          {:status     nil
                           :provider   provider-name
                           :attempts   (inc attempt)
                           :body       ""
                           :latency-ms wall-ms
                           :cause      (http-error/shown-text (.getMessage cause))}))
          cause
          (do (sleep-ms (backoff-ms attempt))
              (recur (inc attempt)))

          (and (rate-limited? resp) (< attempt max-retries))
          (let [wait (or (parse-retry-after resp) (backoff-ms attempt))]
            (sleep-ms wait)
            (recur (inc attempt)))

          (and (not (rate-limited? resp))
               (<= 200 (:status resp) 299))
          resp

          :else
          (throw (http-failure provider-name resp attempt wall-ms)))))))

;; ---------------------------------------------------------------------------
;; Public API
;; ---------------------------------------------------------------------------

(defn chat-completion
  "Send a non-streaming chat completion request to any OpenAI-compat provider.

   Params:
     :messages   — required, vec of {:role ... :content ...}
     :model      — optional. Accepts bare model or 'provider:model' prefix.
     :provider   — optional keyword; overrides prefix detection
                   (:openrouter, :venice, :groq, :together, :fireworks,
                    :openai, :ollama-compat, :perplexity)
     :tools      — optional, vec of tool definitions
     :api-key    — optional, overrides env-var resolution
     :temperature, :max_tokens, :top_p, :stop — optional

   Returns:
     {:role \"assistant\" :content \"...\" :tool_calls [...]
      :usage {...} :model \"...\" [:extras {citations ...}]}"
  [params]
  (let [{:keys [provider registry model]} (resolve-provider params)
        api-key  (get-api-key params registry)
        api-url  (if (= :kimi provider)
                   (or (:kimi/api-url params) (resolve-api-url registry params))
                   (resolve-api-url registry params))
        headers  (request-headers api-key registry params)
        body-map (build-request-body (-> params with-cache-policy with-reasoning) model registry)
        resp     (do-request-with-retry api-url provider headers body-map false (resolve-timeouts registry params))
        body-str (if (instance? java.io.InputStream (:body resp))
                   (slurp (:body resp))
                   (:body resp))
        result   (parse-response body-str)]
    (if (:response-extras-fn registry)
      (assoc result :extras (extract-response-extras registry body-str))
      result)))

(defn chat-completion-stream
  "Streaming variant. Same params as `chat-completion`. Returns a core.async
   channel yielding delta chunks."
  [params]
  (let [{:keys [provider registry model]} (resolve-provider params)
        api-key  (get-api-key params registry)
        api-url  (if (= :kimi provider)
                   (or (:kimi/api-url params) (resolve-api-url registry params))
                   (resolve-api-url registry params))
        headers  (request-headers api-key registry params)
        body-map (build-request-body (-> (assoc params :stream true) with-cache-policy with-reasoning)
                                     model registry)
        resp     (do-request-with-retry api-url provider headers body-map true (resolve-timeouts registry params))
        ch       (async/chan 64)]
    (stream-sse->channel (:body resp) ch)
    ch))

(defn available-providers
  "Provider keywords callable right now: keyless, or with their environment
   variable set. Back-compat facade over
   `hive-agent.llm.provider/available-providers`."
  []
  (provider/available-providers))

;; =============================================================================
;; Contracts — the provider seam, stated once
;; =============================================================================

(m/=> parse-model-prefix
      [:=> [:cat [:maybe :any]] pschema/ModelPrefix])

(m/=> resolve-provider
      [:=> [:cat pschema/RequestParams] pschema/ResolvedProvider])

(m/=> resolve-api-url
      [:=> [:cat pschema/RegistryEntry [:maybe :map]] [:maybe :string]])

;; nil is a real answer here: a body whose :choices is empty parses to nothing,
;; and the callers branch on it. Typing it [:maybe ...] keeps that branch honest.
(m/=> parse-response
      [:=> [:cat :string] [:maybe pschema/ParsedResponse]])

(m/=> extract-perplexity-extras
      [:=> [:cat :string] pschema/ResponseExtras])

(m/=> available-providers
      [:=> [:cat] [:sequential pschema/ProviderKey]])

(m/=> build-request-body
      [:function
       [:=> [:cat schema/BuilderParams :string [:maybe :map]] schema/OpenAIBody]
       [:=> [:cat schema/BuilderParams :string] schema/OpenAIBody]])
