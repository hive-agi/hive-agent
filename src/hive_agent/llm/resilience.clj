;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.llm.resilience
  "Railway-oriented resilience for a single provider call.

   One LLM call is a railway: attempt → on failure classify the rejection
   into a recovery rail → apply the rail's effect, emit a hive-event, and
   retry within a per-rail budget, or terminate loudly. The rails:

     :auth         401/403 — token rejected (typically revoked by a Claude
                   Code /login that rotated the credentials file under us).
                   Ask the ITokenAuthority to drop its cache and re-read the
                   credentials (single-flighted per account), then retry ONCE.
                   The retry re-runs `prepare-request`, which re-resolves auth
                   (fresh Bearer token) AND re-applies the Claude-Code spoof
                   system block. A second 401, or no credentials after the
                   re-read, is terminal on the :auth rail (re-login required).
     :rate-limited 429/quota — backoff (honoring guidance already attached by
                   the FSM) then retry.
     :overloaded   5xx / timeout / connection — backoff then retry.
     :malformed    400 — a request-shape rejection (commonly an orphaned
                   tool_use/tool_result pair left by KG-compression). NOT
                   auth-recoverable; refreshing would re-POST the same bad
                   body. Terminate with a tool-pair diagnosis + captured
                   request so the failure is never opaque.
     :permanent    everything else (model-not-found, context-overflow, …).

   Policy only. The effectful attempt is injected as `attempt-fn` so this ns
   depends on auth/errors/retry — never on the loop layer (no cycle).

   Event emission is best-effort via requiring-resolve of the loop bridge:
   a missing handler must never mask the underlying LLM result."
  (:require [clojure.string :as str]
            [hive-agent.auth.oauth :as oauth]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.rate-limit-wait :as rate-limit-wait]
            [hive-agent.loop.retry :as retry]
            [hive-dsl.result :as r]
            [hive-agent.llm.error-evidence :as ee]
            [hive-agent.auth.credential-source :as csrc]
            [hive-agent.llm.auth-recovery :as ar]))

;; =============================================================================
;; Pure — recovery classification
;; =============================================================================

(defn recovery-class
  "Map an Err result detail to its recovery rail. Pure.

   `err` is the Err map produced by the injected attempt-fn. When the
   attempt already classified its failure (bb-provider/ex->error-detail sets
   :recovery/class from hive-agent.llm.error-evidence), that verdict is the
   rail. Otherwise a :connection error uses :overloaded, or the err's own
   fields are classified by the same table (error-evidence/classify):
   :status, :message, :body, :provider-error-type, :error/type and any carried
   :evidence. A failure with no evidence at all rides :unknown, a transient
   rail with a small budget, never :permanent."
  [err]
  (let [hint (:recovery/class err)]
    (cond
      (contains? ee/rails hint) hint
      (= :connection (:error/type err)) :overloaded
      :else (:recovery/rail
             (ee/classify (merge (:evidence err)
                                 (select-keys err [:status :message :body :provider-error-type :error/type])))))))

;; =============================================================================
;; Best-effort event emission (loop bridge via requiring-resolve)
;; =============================================================================

(defn- emit!
  "Resolve and call a loop-bridge emit verb, swallowing any failure so a
   missing/unregistered handler never masks the LLM result."
  [verb payload]
  (try
    (when-let [f (requiring-resolve (symbol "hive-agent.loop.events.bridge" (name verb)))]
      (f payload))
    (catch Throwable _ nil)))

;; =============================================================================
;; Recovery rails — each returns {:action :retry} or {:action :terminal :result …}
;; =============================================================================

(def ^:private default-budgets
  "Max recovery attempts per rail. :malformed is 0 — a 400 is a body defect,
   not a transient condition, so it fails loudly on first sight. :auth is 1 —
   one credential re-read + retry; a second 401 means the re-read token is
   rejected too, so the call fails on the :auth rail (re-login required).
   :unknown is 2 — a failure with no evidence (no status, no provider type,
   no known exception) is asked again twice with backoff, then ends with
   :recovery/exhausted true. Not capped by :max-retries, which bounds the
   transient rails whose cause is known."
  {:auth 1 :rate-limited 5 :overloaded 5 :unknown 2 :malformed 0 :permanent 0})

(defn- recover-auth!
  "A 401/403 most often means the cached access token was revoked under us —
   Claude Code `/login` rotates the token family and rewrites the credentials
   file while this JVM still serves the old token. Ask the token authority
   (ITokenAuthority, injected as `:token-authority`, default the process-wide
   one) to drop its cache and re-read the credentials, then signal ONE retry.
   The retry re-runs prepare-request → resolve-auth, which picks up the
   re-read token and re-applies the spoof system block.

   The re-read is single-flighted per account by the authority: N lings that
   401 together cause one cache drop + disk read, never N refresh exchanges.
   No token at all after the re-read → terminal (re-login required)."
  [{:keys [agent-id profile turn token-authority]} attempt err]
  (let [authority (or token-authority (oauth/token-authority))
        token     (oauth/reread authority profile)
        success   (boolean token)]
    (emit! :llm-auth-refreshed! {:agent-id agent-id :turn turn
                                 :attempt attempt :success? success
                                 :spoof-reapplied? success})
    (if success
      {:action :retry}
      {:action :terminal
       :result (r/map-err err #(assoc % :recovery/rail :auth
                                      :error/type :auth
                                      :recovery/exhausted :auth-unrecoverable
                                      :recovery/hint "No OAuth credentials after re-read — re-login required (auth login)."))})))

(defn- terminal-malformed
  "Build the loud terminal for a 400. Attaches the tool-pair diagnosis and the
   message count of the rejected request so the opaque empty-body 400 becomes
   actionable (it points at the compaction path when tool pairs are unbalanced)."
  [{:keys [agent-id turn]} params err]
  (let [diag (mi/tool-pair-diagnosis (:messages params))]
    (emit! :llm-request-malformed! {:agent-id agent-id :turn turn
                                    :status (:status err)
                                    :orphan-count (+ (count (:dangling-calls diag))
                                                     (count (:orphan-results diag)))
                                    :detail diag})
    {:action :terminal
     :result (r/map-err err #(assoc % :recovery/rail :malformed
                                    :recovery/tool-pair-diagnosis diag
                                    :recovery/hint
                                    (if (:balanced? diag)
                                      "400 with balanced tool pairs — inspect request body / token budget."
                                      "400 with unbalanced tool_use/tool_result — KG-compression likely dropped a turn (EPOCH-T6).")))}))

;; =============================================================================
;; The railway
;; =============================================================================

(defn terminal-detail
  "The Err detail a call ends with on `rail` after `budget` attempts: it
   names the rail, whether a retry budget was spent (:recovery/exhausted
   true, :recovery/attempts n), and keeps :error/type and the evidence. Pure."
  [err rail budget]
  (cond-> (assoc err
                 :recovery/rail rail
                 :recovery/exhausted (when (pos? budget) true))
    (pos? budget)                (assoc :recovery/attempts (inc budget))
    (= rail :auth)               (assoc :error/type :auth)
    (nil? (:error/type err))     (assoc :error/type (if (= rail :unknown) :unknown rail))))

(defn- default-progress!
  "The default progress port: one hivemind :progress line (hive-mcp's
   hivemind, lazily resolved; absent outside the host). Best-effort."
  [{:keys [agent-id message] :as data}]
  (try
    (when-let [shout! (requiring-resolve 'hive-mcp.hivemind.core/shout!)]
      (shout! (or agent-id "hive-agent") :progress (assoc data :message message)))
    (catch Throwable _ nil)))

(defn- credential-source
  "The ICredentialSource the auth-recovery rail reloads for this call: the
   injected `:credential-source` when the opts name one (nil disables the
   rail), else the request's OAuth subscription's own source."
  [opts params]
  (if (contains? opts :credential-source)
    (:credential-source opts)
    (csrc/source-for params)))

(defn- snapshot
  "The fingerprint of `src`'s current credential, or nil. Never a token."
  [src]
  (when src (ar/fingerprint (csrc/current src))))

(defn- recover-credential!
  "The auth-recovery rail's effect. Invalidate + reload the credential behind
   a 4xx (refreshing an expired one), compare fingerprints, report one
   progress line, and answer the pure verdict (auth-recovery/decide):
   :retry or :fall-through, with the fingerprint reloaded."
  [{:keys [agent-id turn progress-fn]} src params before tried result]
  (let [after   (ar/fingerprint (csrc/reload! src))
        verdict (ar/decide before after tried)
        status  (or (:status result) (get-in result [:evidence :status]))
        line    (ar/progress-line {:provider (csrc/oauth-provider-key params)
                                   :status status :before before :after after
                                   :verdict verdict})]
    ((or progress-fn default-progress!)
     {:agent-id agent-id :turn turn :event :llm/auth-recovery
      :status status :verdict verdict
      :before-hash (:token-hash before) :after-hash (:token-hash after)
      :account-changed? (boolean (and before after (not= (:account before) (:account after))))
      :message line})
    {:verdict verdict :after after}))

(defn- railway-context
  "Collect the call's recovery policy and effect ports without changing their
   precedence. The value of :opts is the original options with only :profile
   defaulted from the request."
  [provider params {:keys [max-retries budgets sleep-fn connection-min-wait-ms] :as opts}]
  (let [attempt-fn (:attempt-fn opts)
        sleep-fn (or sleep-fn (fn [ms] (Thread/sleep (long ms))))
        opts (update opts :profile #(or % (:profile params)))
        budgets (merge default-budgets
                       (when max-retries {:rate-limited max-retries :overloaded max-retries})
                       budgets)
        minimum (or connection-min-wait-ms 60000)
        src (credential-source opts params)]
    {:provider provider :params params :opts opts :attempt-fn attempt-fn
     :sleep-fn sleep-fn :budgets budgets :minimum minimum :src src}))

(defn- recover-credential-episode!
  "Apply at most one credential reload for this failure's status episode."
  [{:keys [opts src params]} {:keys [before tried result episodes]}]
  (let [episode (or (:status result) (get-in result [:evidence :status]))
        reload? (and src
                     (= :reload (ar/action result))
                     (not (contains? episodes episode)))
        recovery (when reload?
                   (recover-credential! opts src params before tried result))
        episodes (cond-> episodes reload? (conj episode))]
    {:recovery recovery :episodes episodes}))

(defn- recovery-decision
  "Classify a failed attempt and decide whether its rail is exhausted."
  [{:keys [budgets minimum]} {:keys [result used waited recovery]}]
  (let [rail (recovery-class result)
        seen (get used rail 0)
        budget (get budgets rail 0)
        connection? (= :connection (:error/type result))
        capped-limit? (and (= rail :rate-limited)
                           (or (:reset result) (:claim result)
                               (> (or (:retry-after-ms result) 0) 120000)))
        reloaded-auth? (and recovery (= rail :auth))
        exhausted? (>= seen budget)]
    {:rail rail :seen seen :budget budget :connection? connection?
     :capped-limit? capped-limit? :reloaded-auth? reloaded-auth?
     :exhausted? exhausted?
     :terminal? (or capped-limit? reloaded-auth?
                    (and exhausted? (not (and connection? (< waited minimum)))))}))

(def max-listed-models
  "Most configured model names a model-rejection message lists inline."
  12)

(def ^:private unknown-model-pattern
  #"(?i)model_not_found|unknown model|model .{0,80}(does not exist|not found|not supported|is not available)")

(defn model-rejected?
  "True when ERR is a provider's 400 or 404, or, carrying no HTTP status, its
   message or body names an unknown model. Pure."
  [err]
  (let [status (or (:status err) (get-in err [:evidence :status]))]
    (if (integer? status)
      (contains? #{400 404} status)
      (boolean (some #(and (string? %) (re-find unknown-model-pattern %))
                     [(:message err) (:body err) (get-in err [:evidence :body])])))))

(def ^:private slash-prefixed
  "Providers whose adapters also strip a `<provider>/` routing prefix."
  #{:chatgpt :codex :kimi :kimi-code :gemini :google})

(defn sent-model
  "{:provider p :model id} for the request MODEL: a leading `<provider>:`
   routing prefix naming one of PROVIDERS (a set of keywords), or a
   `chatgpt/`, `codex/`, `kimi/`, `kimi-code/`, `gemini/` or `google/`
   prefix, is stripped, as the adapters strip it before the request is sent.
   Pure."
  [model providers]
  (when (some? model)
    (let [s (str model)
          [_ prefix sep tail] (re-find #"^([A-Za-z0-9_-]+)([:/])(.+)$" s)
          k (some-> prefix str/lower-case keyword)]
      (if (and prefix
               (or (and (= ":" sep) (contains? (set providers) k))
                   (and (= "/" sep) (contains? slash-prefixed k))))
        {:provider (case k :kimi-code :kimi :google :gemini k)
         :model    (:model (sent-model tail (disj (set providers) k)))}
        {:model s}))))

(defn model-rejection
  "What ERR, a provider rejection, says about the model: {:model/sent
   :model/provider :model/requested :model/available :model/available-more},
   nil values dropped. REQUEST is {:model :provider :requested-model
   :available-models :providers}; :model/requested is kept only when it
   differs from the id sent, and :model/available holds at most
   `max-listed-models` names. Pure."
  [err {:keys [model provider requested-model available-models providers]}]
  (let [{sent :model prefix-provider :provider} (sent-model model providers)
        prov      (or (some-> provider keyword) prefix-provider (some-> (:provider err) keyword))
        requested (some-> (or requested-model model) str)
        names     (vec (distinct (map str available-models)))]
    (into {}
          (remove (comp nil? val))
          {:model/sent           sent
           :model/provider       prov
           :model/requested      (when (and requested (not= requested sent)) requested)
           :model/available      (when (seq names) (vec (take max-listed-models names)))
           :model/available-more (let [n (- (count names) max-listed-models)]
                                   (when (pos? n) n))})))

(defn model-rejection-line
  "The sentence a terminal error carries for REJECTION (`model-rejection`). Pure."
  [{:model/keys [sent provider requested available available-more]}]
  (str "model \"" sent "\" sent to provider " (some-> provider name)
       (when requested (str " (requested \"" requested "\")"))
       (when (seq available)
         (str "; configured models for " (some-> provider name) ": "
              (str/join ", " available)
              (when available-more (str " (+" available-more " more)"))))))

(defn with-model-rejection
  "ERR naming the model it was rejected for, as data and in :message, when it
   is a `model-rejected?` failure with a known model. Otherwise ERR. Pure."
  [err request]
  (let [rejection (when (and (model-rejected? err) (nil? (:model/sent err)))
                    (model-rejection err request))]
    (if (:model/sent rejection)
      (let [line (model-rejection-line rejection)]
        (-> (merge err rejection)
            (assoc :message (if (str/blank? (:message err))
                              line
                              (str (:message err) " | " line)))))
      err)))

(defn- known-providers
  "Every provider keyword the router admits, or a fixed set when the router
   cannot load."
  []
  (try
    (set ((requiring-resolve 'hive-agent.llm.router/known-provider-keys)))
    (catch Throwable _
      #{:anthropic :chatgpt :codex :kimi :gemini :bedrock :vertex :openrouter :venice})))

(defn configured-models
  "PROVIDER's :available-models in the effective provider registry, or nil."
  [provider]
  (when provider
    (try
      (seq (get-in ((requiring-resolve 'hive-agent.llm.provider/effective-registry))
                   [(keyword provider) :available-models]))
      (catch Throwable _ nil))))

(defn- rejection-request
  "The request facts `with-model-rejection` reads, from PARAMS and OPTS."
  [err params opts]
  (let [providers (conj (known-providers) :codex)
        provider  (or (some-> (:provider params) keyword)
                      (:provider (sent-model (:model params) providers))
                      (some-> (:provider err) keyword))]
    {:model            (:model params)
     :provider         provider
     :requested-model  (or (:requested-model opts) (:requested-model params))
     :available-models (or (seq (:available-models opts))
                           (seq (:available-models params))
                           (configured-models provider))
     :providers        providers}))

(defn- terminal-recovery!
  "Run the terminal boundary for a failed attempt. A 400 or 404 (or an
   unknown-model answer) also names the model sent, its provider, the name
   requested and the provider's configured models (`with-model-rejection`)."
  [{:keys [opts params]} result {:keys [rail budget capped-limit? reloaded-auth?]}]
  (let [terminal (if (= rail :malformed)
                   (:result (terminal-malformed opts params result))
                   (r/map-err result #(terminal-detail % rail (if (or capped-limit? reloaded-auth?) 0 budget))))]
    (r/map-err terminal #(with-model-rejection % (rejection-request % params opts)))))

(defn- retry-timing
  "Calculate the next attempt number and delay for a retryable failure."
  [minimum waited {:keys [seen connection? exhausted?] :as decision}]
  (let [attempt (inc seen)
        delay-ms (retry/calculate-retry-delay (dec attempt) retry/default-llm-retry-opts)
        delay-ms (if (and connection? exhausted?)
                   (max delay-ms (- minimum waited)) delay-ms)]
    (assoc decision :attempt attempt :delay-ms delay-ms)))

(defn- recover-backoff!
  "Emit and perform the sleep for a transient recovery."
  [{:keys [opts sleep-fn]} {:keys [rail attempt delay-ms]}]
  (emit! :llm-retry-scheduled!
         {:agent-id (:agent-id opts) :turn (:turn opts)
          :model (:model opts) :attempt attempt
          :delay-ms delay-ms :category rail})
  (rate-limit-wait/sleep! (= :rate-limited rail) #(sleep-fn delay-ms))
  {:action :retry})

(defmulti ^:private recover-rail!
  "Apply one rail's recovery at the effect boundary. Unknown and permanent
   rails retain the original result, as before."
  (fn [_ctx _result {:keys [rail]}]
    (if (contains? #{:rate-limited :overloaded :unknown} rail)
      :transient
      rail)))

(defmethod recover-rail! :auth
  [{:keys [opts]} result {:keys [attempt]}]
  (recover-auth! opts attempt result))

(defmethod recover-rail! :transient
  [ctx _result timing]
  (recover-backoff! ctx timing))

(defmethod recover-rail! :default
  [_ctx result _timing]
  {:action :terminal :result result})

(defn- classified-attempt!
  "Finish a failed attempt after its credential recovery has fallen through."
  [{:keys [minimum] :as ctx} {:keys [result used waited] :as attempt} recovery]
  (let [attempt (assoc attempt :recovery recovery)
        decision (recovery-decision ctx attempt)]
    (if (:terminal? decision)
      {:result (terminal-recovery! ctx result decision)}
      (let [timing (retry-timing minimum waited decision)
            step (recover-rail! ctx result timing)]
        (if (= :retry (:action step))
          {:state {:used (update used (:rail decision) (fnil inc 0))
                   :waited (if (:connection? decision)
                             (+ waited (:delay-ms timing)) waited)
                   :episodes (:episodes attempt) :tried (:tried attempt)}}
          {:result (:result step)})))))

(defn- recover-failed-attempt!
  "Run credential recovery, then either retry with it or use the usual rail."
  [ctx {:keys [used waited tried] :as attempt}]
  (let [{:keys [recovery episodes]} (recover-credential-episode! ctx attempt)
        attempt (assoc attempt :episodes episodes)]
    (if (= :retry (:verdict recovery))
      {:state {:used used :waited waited :episodes episodes
               :tried (conj tried (:after recovery))}}
      (classified-attempt! ctx attempt recovery))))

(defn- attempt-railway!
  "Take one provider attempt; answer a Result or the next railway state."
  [{:keys [src attempt-fn provider params] :as ctx} state]
  (let [before (snapshot src)
        result (attempt-fn provider params)]
    (if (r/ok? result)
      {:result result}
      (recover-failed-attempt! ctx (assoc state :before before :result result)))))

(defn run-railway
  "Run one provider call as a recovery railway. Returns a Result.

   `attempt-fn` is `(fn [provider params] -> Result)` — the injected effectful
   single call (bb-provider/chat-once!). `opts` carries `:agent-id`, optional
   `:profile` (falls back to the request's `:profile`), `:turn`, `:model`,
   `:max-retries` (caps the transient rails whose cause is known), `:budgets`
   (per-rail override), `:token-authority` (ITokenAuthority for the :auth
   rail, default the process-wide one), `:credential-source`
   (ICredentialSource for the auth-recovery rail; default the request's
   OAuth subscription's source, nil disables it), `:progress-fn` (the
   recovery's progress port, default a hivemind :progress line), `:sleep-fn`
   (test seam, default Thread/sleep), and `:connection-min-wait-ms` (default
   60000).

   On an ok call the railway short-circuits. On an err, first the
   auth-recovery rail: a 4xx that names auth or quota (auth-recovery/action)
   from an OAuth subscription reloads the credential ONCE per episode (per
   status); when the token, expiry or account changed it retries at once,
   spending no budget, at most once per distinct credential. Otherwise it
   falls through to the rails below, unchanged, except that an :auth rail
   whose credential was just reloaded unchanged ends at once (the re-read
   the :auth rail would do has been done).

   Then it classifies the rail, and either applies the rail's recovery
   (re-read / backoff) and retries within budget, or terminates with an
   enriched error (terminal-detail). :unknown backs off like :overloaded,
   within its own small budget. A connection fault may retry beyond its
   usual budget until cumulative wait reaches the minimum; a capped rate
   limit with reset/claim or a long Retry-After fails fast rather than
   sleeping through a quota reset."
  [provider params opts]
  (let [ctx (railway-context provider params opts)]
    (loop [state {:used {} :waited 0 :episodes #{} :tried #{}}]
      (let [transition (attempt-railway! ctx state)]
        (if (contains? transition :result)
          (:result transition)
          (recur (:state transition)))))))
