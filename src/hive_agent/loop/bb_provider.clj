;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.bb-provider
  "Adapter: ILLMProvider → bb-ling :llm-fn.

   Seam between two orthogonal axes:
     - Loop algorithm axis  : bb-ling, transparent-loop, claude-sdk, …
     - Provider/model axis  : Anthropic (OAuth/API-key), OpenAI-compat,
                              future bb-only stubs, …

   Both compose via narrow protocols (ISP) and are substitutable (LSP).
   This namespace owns the adapter that lets a bb-ling kernel (which only
   knows `(fn [ctx state] response-map)`) consume any `ILLMProvider`.

   Stratification (CPPB):
     L1  calculations  : initial-messages, extend-history, build-request
                         — pure, no I/O
     L2  boundary      : chat-once! — single effectful chat-completion call
     L3  orchestration : provider->llm-fn — composes L1+L2 in a per-spawn
                         closure that owns one transcript ref

   Each level reads like a story; nothing crosses a stratum implicitly."
  (:require [hive-agent.llm.entitlement-ledger :as ledger]
            [hive-agent.llm.errors :as errors]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.resilience :as resilience]
            [hive-agent.loop.retry :as retry]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.loop.empty-reply :as er]
            [hive-dsl.result :as r]
            [hive-agent.llm.message :as msg]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-agent.llm.error-evidence :as evidence]
            [hive-agent.llm.output-budget :as output-budget]
            [hive-agent.llm.turn-deadline :as td]
            [hive-agent.loop.observe :as observe]
            [hive-agent.loop.stall-probe :as stall-probe]
            [hive-agent.llm.stream-fold :as stream-fold]
            [hive-agent.loop.llm-worker :as worker]
            [hive-agent.cost :as cost]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.run-context :as run-context]
            [malli.core :as m]))

;; =============================================================================
;; L1 — Pure calculations (CPPB: Promote / Pipeline)
;; =============================================================================

(defn initial-messages
  "Seed history from a task description: the run's system message when it
   has one (the spawn's preset, see hive-agent.context.core/
   preset-system-message), then one :user message with the task. A nil or
   blank system message adds nothing, so a spawn without a preset sends the
   task alone. Provider-agnostic. Pure."
  ([task] (initial-messages task nil))
  ([task system-message]
   (cond-> []
     (not (str/blank? (some-> system-message :content str)))
     (conj system-message)
     true
     (conj {:role "user" :content (or task "")}))))

(defn start-history
  "The history a run's first call is built from. A resumed or branched run
   (`seed-history`, its recorded conversation) starts from exactly that, so
   a preset its parent already recorded is never sent twice; a fresh run
   starts from `initial-messages`. Pure."
  [seed-history task system-message]
  (if (seq seed-history)
    (vec seed-history)
    (initial-messages task system-message)))

(defn assistant-message
  "Project an OpenRouter-format provider response into a transcript-ready
   :assistant message. Drops keys the kernel/protocol never reads. What the
   provider counted for the request stays with it (cp/with-prompt-tokens). Pure."
  [response]
  (cp/with-prompt-tokens
   (cond-> {:role "assistant"}
     (:content response)    (assoc :content    (:content response))
     (:tool_calls response) (assoc :tool_calls (:tool_calls response)))
   (cost/usage-prompt-tokens (:usage response))))

(defn extend-history
  "Append the assistant turn to a history vector. Pure."
  [history response]
  (conj history (assistant-message response)))

(defn- repair-message
  "One history entry made canonical, or nil when nothing can be salvaged.
   A known role passes untouched. A role-less map with a :tool_call_id is a
   tool result; one with text content is user text; anything else is dropped."
  [m]
  (let [r (msg/role m)]
    (cond
      (msg/known-role? r)                          m
      (not (map? m))                               nil
      (msg/tool-call-id m)                         (assoc (dissoc m "role") :role "tool")
      (not (str/blank? (msg/text-of (msg/content m)))) {:role "user" :content (msg/content m)}
      :else                                        nil)))

(defn canonical-history
  "`history` with every entry canonical: returns {:history h :repairs [..]}
   where each repair names the index, the entry's keys and what was done
   (:repaired-as <role> or :dropped). Pure; the caller logs the repairs."
  [history]
  (reduce-kv (fn [acc i m]
               (let [fixed (repair-message m)]
                 (cond-> (update acc :history (fn [h] (if fixed (conj h fixed) h)))
                   (or (nil? fixed) (not (identical? fixed m)))
                   (update :repairs conj {:index  i
                                          :keys   (when (map? m) (vec (keys m)))
                                          :action (if fixed
                                                    [:repaired-as (:role fixed)]
                                                    [:dropped])}))))
             {:history [] :repairs []}
             (vec history)))

(defn cut-tool-calls
  "`response` without its tool calls when the provider stopped it at the
   output-token limit (hive-agent.loop.empty-reply/length-stop?): the last
   call's arguments may be cut mid-JSON (half a file write), so none of them
   run and none enter the history. The dropped calls' names ride on the
   metadata as ::cut-tool-calls. Any other response is unchanged. Pure."
  [response]
  (if (and (er/length-stop? response) (seq (:tool_calls response)))
    (-> (dissoc response :tool_calls)
        (vary-meta assoc ::cut-tool-calls
                   (mapv #(get-in % [:function :name]) (:tool_calls response))))
    response))

(defn build-request
  "Build the chat-completion request from base params + current history.
   Pure. The base-params decide everything except :messages — model,
   tools, temperature, api-key, etc. — preserving the producer's intent."
  [base-params history]
  (assoc base-params :messages history))

;; =============================================================================
;; L2 — Boundary (CPPB: Boundary — single effect ring)
;; =============================================================================

(defn ex->error-detail
  "Project a provider exception into the kernel's error-map shape.

   The evidence is read over the whole cause chain
   (hive-agent.llm.error-evidence/exception->evidence): a failure that
   hive.events.fsm rewrapped as \"handler error\" still names its status,
   the provider's error.type, its exception classes and a body snippet.
   The classification (error-evidence/classify) gives :error/type and the
   :recovery/class rail hint the resilience railway runs on; the raw
   evidence rides along as :evidence so the run's exit can name the cause.
   Retry-After, reset and claim evidence also ride on the detail for the
   railway's rate-limit decision. Semantic overrides from
   hive-agent.llm.errors (context overflow, user retry rules) still win
   for :error/type. Pure."
  [^Exception e]
  (let [data (ex-data e)
        evidence (evidence/exception->evidence e)
        verdict (evidence/classify evidence)
        legacy (:error/type (errors/classify-error
                             {:status (:status evidence)
                              :body (when (string? (:body data)) (:body data))
                              :message (ex-message e)}))]
    (cond-> {:reason :llm/call-failed
             :message (ex-message e)
             :class (.getName (class e))
             :error-class (evidence/rail->class (:recovery/rail verdict))
             :error/type (if (= :context-overflow legacy) legacy (:error/type verdict))
             :recovery/class (:recovery/rail verdict)
             :evidence (dissoc evidence :body)}
      (:status evidence) (assoc :status (:status evidence))
      (:retry-after-ms evidence) (assoc :retry-after-ms (:retry-after-ms evidence))
      (:reset evidence) (assoc :reset (:reset evidence))
      (:claim evidence) (assoc :claim (:claim evidence))
      (:rate-limit/account data) (assoc :rate-limit/account (:rate-limit/account data))
      (:guidance data) (assoc :guidance (:guidance data))
      (:body evidence) (assoc :body (:body evidence)))))

(defn chat-once!
  "Single effectful provider call. Returns a Result so failures are values,
   not exceptions crossing the DSL. Err carries the full error detail
   (status, guidance, retry classification) — never an opaque keyword."
  [provider params]
  (try
    (r/ok (proto/chat-completion provider params))
    (catch InterruptedException ie (throw ie))
    (catch Exception e
      (r/err :llm/call-failed (ex->error-detail e)))))

(defn stamp-call
  "An Err of a provider call, stamped with the :provider and :model the
   request named (when the error carries none of its own), so the run's
   exit can say which call failed. Ok passes through. Pure."
  [result params]
  (if (r/err? result)
    (r/map-err result (fn [e]
                        (cond-> e
                          (and (nil? (:provider e)) (some? (:provider params)))
                          (assoc :provider (:provider params))
                          (and (nil? (:model e)) (some? (:model params)))
                          (assoc :model (:model params)))))
    result))

(defn configured-deadline-ms
  "The host's LLM call deadline: config.edn [:services :agent
   :llm-turn-deadline-ms] > AGENT_LLM_TURN_DEADLINE_MS > nil (the policy
   default then applies). Read softly; never throws."
  []
  (or (try (let [v ((requiring-resolve 'hive-agent.config/config-edn-value)
                    [:services :agent :llm-turn-deadline-ms])]
             (when (integer? v) v))
           (catch Throwable _ nil))
      (some-> (System/getenv "AGENT_LLM_TURN_DEADLINE_MS") parse-long)))

(defn- notify-attempt!
  "Tell the call observers about attempt `n` of `request`, answered by `result`
   after `latency-ms`. `n` counts from 1 over all windows of the call, so the
   turn and the attempt together name one request, whichever window sent it. An
   attempt that was given up is told to nobody and leaves a gap."
  [{:keys [agent-id run-id]} request {:keys [n latency-ms result]}]
  (when (seq (observe/observers))
    (observe/notify-llm-call!
     (observe/call-record
      {:agent-id agent-id :run-id run-id
       :turn (:turn request) :attempt n
       :provider (:provider request) :model-requested (:model request)
       :latency-ms latency-ms}
      (if (r/ok? result) (:ok result) {:error true})))))

(defn- attempt-call!
  "One railway attempt of `deadline-window!`: chat-once! with the attempt
   counter, the last error and the observers of `window`
   (hive-agent.loop.llm-worker) kept up to date. A closed window starts no new
   attempt, and an answer that comes in after it expired is dropped
   (worker/claim!): nobody is told of it. Either way the railway ends on a
   terminal rail."
  [{:keys [attempts last-error] :as window} opts p request]
  (let [over (r/err :llm/call-failed {:message "LLM call deadline expired"
                                      :recovery/class :permanent})]
    (if (worker/closed? window)
      over
      (let [n       (swap! attempts inc)
            started (System/nanoTime)
            result  (chat-once! p request)]
        (if (worker/claim! window result)
          (do (when (r/err? result) (reset! last-error result))
              (notify-attempt! opts request {:n n :latency-ms (worker/elapsed-ms started) :result result})
              result)
          over)))))

(defn- railway-thunk
  "The recovery railway as a thunk, registered as the run's :llm work so a
   stall probe (hive-agent.loop.stall-probe) reads this thread's stack."
  [provider params {:keys [agent-id max-retries] :as opts} call!]
  (fn []
    (stall-probe/call-registered
     agent-id :llm
     #(resilience/run-railway
       provider params
       (assoc (dissoc opts :llm-deadline-ms :recorder-ms-fn :run-lapsed-fn)
              :attempt-fn  call!
              :agent-id    agent-id
              :max-retries (or max-retries (:max-retries retry/default-llm-retry-opts)))))))

(defn- deadline-expired-err
  "The Err a window answers when its deadline passes (td/expired-detail,
   naming the time the chat-point recorder held the turn), logged as a warning."
  [{:keys [attempts last-error]} params {:keys [deadline-ms t0]} {:keys [agent-id] :as opts}]
  (let [detail (td/expired-detail
                {:provider    (:provider params)
                 :model       (some-> (:model params) str)
                 :attempts    @attempts
                 :elapsed-ms  (quot (- (System/nanoTime) t0) 1000000)
                 :deadline-ms deadline-ms
                 :last-error  @last-error
                 :recorder-ms (when-let [f (:recorder-ms-fn opts)] (f))})]
    (log/warn "[bb-provider] LLM call deadline expired"
              {:agent-id agent-id :turn (:turn opts)
               :provider (:provider detail) :model (:model detail)
               :attempts (:attempts detail) :elapsed-ms (:elapsed-ms detail)})
    (r/err :llm/call-failed detail)))

(defn- deadline-window!
  "One deadline window of `chat-with-retry!`: chat-once! wrapped in the recovery
   railway (hive-agent.llm.resilience), the whole railway bounded by ONE
   deadline.

   Branches by failure class instead of a single transient counter:
     :auth         → force-refresh OAuth + retry
     :rate-limited → backoff + retry
     :overloaded   → backoff + retry
     :malformed    → loud terminal with tool-pair diagnosis (no blind retry)
     :permanent    → terminal

   `max-retries` caps the transient (rate-limited/overloaded) rails. Returns
   Result; an Err names the request's provider/model (stamp-call).

   Deadline (BRIDGE-HANG F1): the call, its HTTP retries and every railway
   retry and backoff run inside `:llm-deadline-ms` (opts), nil for none. It
   counts from the last event a stream delivered (stream-fold/*on-event*), so a
   long reply that still arrives is not cut; a provider that does not stream
   gives no such sign and is counted from the start. Past it the run gets an
   exhausted Err (td/expired-detail, :reason :llm/turn-deadline). Without a
   deadline the railway runs unbounded on the caller's thread.

   `call` is what all windows of one call share (hive-agent.loop.llm-worker)."
  [provider params {:keys [llm-deadline-ms] :as opts} call]
  (let [window   (worker/window call)
        railway! (railway-thunk provider params opts (partial attempt-call! window opts))
        expired! (let [t0 (System/nanoTime)]
                   #(deadline-expired-err window params {:deadline-ms llm-deadline-ms :t0 t0} opts))]
    (stamp-call
     (if llm-deadline-ms
       (let [result (binding [stream-fold/*on-event* #(worker/alive! window)]
                      (worker/run-within! railway! llm-deadline-ms window expired!))]
         (if @(:over-limit? window)
           (assoc (expired!) :over-limit? true)
           result))
       (railway!))
     params)))


(defn timeout-expiry?
  "True when RESULT is an Err that ended on a call deadline whose last failure
   was not a rate limit: a no-answer timeout, which is transient. Pure."
  [result]
  (and (r/err? result)
       (= :llm/turn-deadline (:reason result))
       (= :timeout (:error/type result))))

(defn- vendor-key
  "The ledger key of the request's provider, or nil. Pure."
  [params result]
  (let [p (or (:provider params) (when (r/err? result) (:provider result)))]
    (when (or (keyword? p) (string? p))
      (keyword (name (keyword p))))))

(defn- note-entitlement!
  "Record a 402/403 Err, or clear the vendor on success, in the entitlement
   ledger, so the next spawn onto it can refuse up front. Never throws."
  [params result]
  (when-let [k (vendor-key params result)]
    (cond
      (r/ok? result)                     (ledger/clear-vendor! k)
      (ledger/entitlement-error? result) (ledger/record! k result))))

(defn- announce-retry!
  "Tell the run's progress port that a call gave no answer and is tried again,
   so the wait is seen while it lasts. Never throws."
  [params {:keys [progress-fn turn agent-id]} {:keys [attempt window-ms next-ms]}]
  (let [message (str "LLM call " (some-> (:provider params) name) "/" (:model params) " gave no answer in "
                     (quot window-ms 1000) " s; trying again for up to " (quot next-ms 1000) " s")]
    (log/warn "[bb-provider]" message {:agent-id agent-id :attempt attempt})
    (when progress-fn
      (try (progress-fn {:reason :llm/no-answer :turn turn :attempt attempt :message message})
           (catch Throwable _best-effort nil)))))

(defn- window-planner
  "(fn [result n]) -> what follows `result`, a window that expired without an
   answer after `n` retries: td/after-silence's {:next-ms} or {:ended-by}, with
   the facts of the whole `call` the end is told with (td/ended-detail)."
  [{:keys [max-retries run-lapsed-fn recorder-ms-fn]} first-ms {:keys [attempts t0 limit-ms]}]
  (let [retries (if (integer? max-retries) (long max-retries) td/default-retries)]
    (fn [result n]
      (let [facts {:attempts @attempts :elapsed-ms (worker/elapsed-ms t0)
                   :retried n :retries retries :limit-ms limit-ms}]
        (merge facts
               (when recorder-ms-fn {:recorder-ms (recorder-ms-fn)})
               (td/after-silence
                (assoc facts :window-ms first-ms
                       :over-limit? (boolean (:over-limit? result))
                       :run-lapsed? (boolean (when run-lapsed-fn (run-lapsed-fn))))))))))

(defn chat-with-retry!
  "`deadline-window!` plus retry of a no-answer timeout under `:max-retries`
   (the spawn's llm_retries; td/default-retries when nobody named one, and an
   explicit 0 is none). A call whose window expired on a timeout starts
   another, longer one, with backoff, until its retries or `:llm-call-limit-ms`
   (default td/default-call-limit-ms), shared by all its windows, are used up,
   and never once `:run-lapsed-fn` says the run is out of time. The first window
   is `:llm-deadline-ms`, else the host's configured-deadline-ms, else
   td/default-deadline-ms; non-positive means no deadline.

   Each new window is announced through `:progress-fn`. The Err that finally
   ends the call is exhausted, carries :ended-by and :timeout-retries (windows
   retried), and its message names the attempts, the time and the bound that
   ended it. A 429 or 5xx is retried inside the window by the railway. A final
   402/403 is noted in the entitlement ledger (spawn preflight)."
  [provider params {:keys [sleep-fn llm-call-limit-ms] :as opts}]
  (let [first-ms (td/resolve-deadline-ms (:llm-deadline-ms opts) (configured-deadline-ms))
        call     {:attempts (atom 0) :t0 (System/nanoTime)
                  :limit-ms (when first-ms
                              (max first-ms (or llm-call-limit-ms td/default-call-limit-ms)))}
        plan     (window-planner opts first-ms call)
        sleep!   (or sleep-fn #(Thread/sleep (long %)))]
    (loop [n 0 window-ms first-ms]
      (let [result (deadline-window! provider params (assoc opts :llm-deadline-ms window-ms) call)
            {:keys [next-ms ended-by] :as told} (when (timeout-expiry? result) (plan result n))]
        (if next-ms
          (do (announce-retry! params opts {:attempt (inc n) :window-ms window-ms :next-ms next-ms})
              (sleep! (retry/calculate-retry-delay n retry/default-llm-retry-opts))
              (recur (inc n) next-ms))
          (let [result (cond-> (dissoc result :over-limit?)
                         ended-by                       (td/ended-detail told)
                         (and (r/err? result) (pos? n)) (assoc :timeout-retries n))]
            (note-entitlement! params result)
            result))))))

;; =============================================================================
;; L3 — Orchestration: per-spawn closure
;; =============================================================================

(def ^:dynamic *phase-fn*
  "The run's phase port, `(fn [phase])`, bound by the loop around each
   llm-fn call (hive-agent.loop.bb-agentic/wrap-llm-fn). provider->llm-fn
   calls it as the turn enters the provider call ({:phase :llm :turn
   :provider :model}) and the tool batch ({:phase :tools :turn :tools}).
   nil (unbound) reports nothing."
  nil)

(defn- enter-phase!
  "Report `phase` through *phase-fn*. Never throws into the turn."
  [phase]
  (when-let [f *phase-fn*]
    (try (f phase)
         (catch Throwable t
           (log/debug t "[bb-provider] phase report soft-failed")))))

(defn- canonical-history!
  "`canonical-history` of `history`, warning (naming them) about the entries
   it repaired. -> the repaired history."
  [retry-opts history]
  (let [{history :history repairs :repairs} (canonical-history history)]
    (when (seq repairs)
      (log/warn "[bb-provider] non-canonical history entries repaired before the call"
                {:agent-id (:agent-id retry-opts) :repairs repairs}))
    history))

(defn- call-history!
  "The history one call to TARGET {:model :provider} sends: `history` repaired
   (`canonical-history!`), with the notice that the run gets full when it is due
   (run-context/with-notice)."
  [retry-opts target history]
  (run-context/with-notice target (canonical-history! retry-opts history)))

(defn- begin-llm-call!
  "Before the LLM call of `turn`: reset the recorder clock and name the :llm
   phase."
  [recorder* turn request]
  (reset! recorder* {:since nil :ms 0})
  (enter-phase! {:phase :llm :turn turn
                 :provider (:provider request) :model (some-> (:model request) str)}))

(defn- recorder-ms
  "Milliseconds the chat-point recorder has been running (its :since), else
   the duration of its last run (its :ms)."
  [{:keys [since ms]}]
  (if since
    (quot (- (System/nanoTime) since) 1000000)
    ms))

(defn- enter-tools-phase!
  "Name the tool run of `turn` as the phase, with the tools it runs."
  [turn tool-calls]
  (enter-phase! {:phase :tools :turn turn
                 :tools (mapv #(str (or (msg/mget (or (msg/mget % :function) %) :name)
                                        "unknown"))
                              tool-calls)}))

(defn- notify-tool-results!
  "Tell the observers about each tool result of `turn`, paired with its call."
  [retry-opts turn tool-calls results]
  (doseq [tr results]
    (when (seq (observe/observers))
      (observe/notify-tool-result!
       (observe/tool-result-record
        {:agent-id (:agent-id retry-opts) :run-id (:run-id retry-opts) :turn turn}
        (first (filter #(= (msg/mget % :id) (msg/tool-call-id tr)) tool-calls)) tr)))))

(defn- warn-unrecorded!
  "Say so when RESULT, what the chat-point recorder answered for TURN, is a
   failure. The recorder sends the messages again with the next turn; those of
   a run's last turn are lost."
  [result turn]
  (when-let [error (:error result)]
    (log/warn "[bb-provider] turn" turn "is not recorded in the chat-point store:"
              error (:message result))))

(defn- record-history!
  "Hand the full history to the chat-point recorder `on-history` (when there
   is one), keeping `recorder*` {:since :ms} current for the LLM deadline's
   classifier. The recorder takes the chat-point store lock, which a
   maintenance pass or a slow disk can hold for long, and it runs after the
   LLM call has returned. Name it as the phase, so a stall here is not
   reported as the model hanging. A turn it could not record is logged."
  [on-history recorder* history turn]
  (when on-history
    (enter-phase! {:phase :recorder :turn turn})
    (let [t0 (System/nanoTime)]
      (reset! recorder* {:since t0 :ms 0})
      (try (warn-unrecorded! (on-history history turn) turn)
           (finally
             (reset! recorder* {:since nil
                                :ms (quot (- (System/nanoTime) t0) 1000000)}))))))

(defn- turn-request
  "Keep the normal request and the selected wire history distinct. Reserve
   a small output budget and turn off forced tool choice for the handover.
   A call the kernel already made final (time or turn wrap-up) keeps its
   own lease: the handover only ever replaces a normal request."
  [{:keys [params history state turn agent-id]}]
  (let [handover (when-not (:budget/final? state)
                   (run-context/handover-request params history))
        wire (if handover (:send handover) history)
        base (if handover
               (-> params (dissoc :tool_choice :thinking)
                   (assoc :max_tokens (min run-context/report-tokens
                                          (or (:max_tokens params) run-context/report-tokens))))
               (output-budget/boost-params params (:llm/output-boost state)))]
    {:handover handover
     :request (when wire
                (assoc (build-request base wire) :turn turn :agent-id agent-id))}))

(m/=> turn-request [:=> [:cat :map] :map])

(defn- context-response
  "Mark a final context turn without letting a failed report become a normal
   fatal response. No request was made when even the compact report would not fit."
  [result]
  (assoc (cond
           (nil? result) {:content "Wrap-up skipped: the context estimate leaves no room for a report."}
           (r/err? result) {:content "Wrap-up failed; inspect the worktree and recorded run for the handover."}
           :else (dissoc (cut-tool-calls (:ok result)) :tool_calls))
         :context/final? true :context/request-sent? (some? result)))

(m/=> context-response [:=> [:cat [:maybe :map]] :map])

(defn- send-turn!
  "Send the chosen request, if it fits. A context report gets no outer timeout retry."
  [{:keys [provider request recorder* turn retry-opts state handover]}]
  (when request
    (begin-llm-call! recorder* turn request)
    (chat-with-retry! provider request
                      (cond-> (assoc retry-opts :turn turn
                                     :run-lapsed-fn (:time/lapsed-fn state)
                                     :recorder-ms-fn #(recorder-ms @recorder*))
                        handover (assoc :max-retries 0 :run-lapsed-fn nil)))))

(m/=> send-turn! [:=> [:cat :map] [:maybe :map]])

(defn- finish-turn!
  "Finish a provider turn and record a full, append-only conversation even
   when the final wire request omitted part of the last tool batch."
  [{:keys [history* history recorder* on-history turn request handover final? tool-executor retry-opts]} result]
  (let [response (if handover (context-response result) (cut-tool-calls (:ok result)))
        tool-calls (:tool_calls response)
        results (when (and tool-executor (seq tool-calls) (not final?))
                  (enter-tools-phase! turn tool-calls)
                  (tool-executor tool-calls))
        ;; A count for a shortened wire request is not a count for the archive.
        archived (cond-> response
                   (and handover (not (identical? (:send handover) (:recorded handover))))
                   (dissoc :usage))
        next-hist (into (extend-history (or (:recorded handover) history) archived) results)]
    (notify-tool-results! retry-opts turn tool-calls results)
    (reset! history* next-hist)
    (record-history! on-history recorder* next-hist turn)
    (-> response
        (vary-meta merge (cond-> {}
                           request (assoc ::request (dissoc request :llm-cred))
                           handover (assoc ::recorded-history next-hist ::recorded-turn turn)))
        (rb/with-tool-results results))))

(m/=> finish-turn! [:=> [:cat :map [:maybe :map]] :map])

(defn provider->llm-fn
  "Build a bb-ling llm-fn from an ILLMProvider and base params. Each call
   canonicalizes the history, applies kernel notices and output boost, and
   appends the answer and any executed tool results. A budget final call is
   tool-less. A context handover replaces the next normal request at the
   same boundary and tells the kernel to exit even if no report fits.

   Options: :seed-history for a resumed conversation, :system-message for a
   fresh one, :on-history to record every exchange, and the retry options.
   The request and tool results ride on the response metadata for observers."
  ([provider base-params] (provider->llm-fn provider base-params nil))
  ([provider base-params tool-executor] (provider->llm-fn provider base-params tool-executor {}))
  ([provider base-params tool-executor opts]
   (let [history* (atom nil)
         recorder* (atom {:since nil :ms 0})
         {:keys [seed-history system-message on-history]} opts
         retry-opts (dissoc opts :seed-history :on-history :system-message)]
     (fn llm-fn [_ctx state]
       (let [history (call-history! retry-opts base-params
                                    (into (or @history* (start-history seed-history (:task state) system-message))
                                          (:budget/notices state)))
             turn (inc (or (:turn state) 0))
             plan (turn-request {:params base-params :history history :state state
                                 :turn turn :agent-id (:agent-id retry-opts)})
             exchange (merge plan {:provider provider :recorder* recorder* :turn turn
                                   :retry-opts retry-opts :state state :history* history*
                                   :history history :on-history on-history :tool-executor tool-executor
                                   :final? (:budget/final? state)})
             result (send-turn! exchange)]
         (if (and (not (:handover plan)) (r/err? result))
           {:error (dissoc result :ok)}
           (finish-turn! exchange result)))))))

;; =============================================================================
;; EchoProvider — stub `ILLMProvider` for tests/verification (no network).
;; =============================================================================

(defrecord EchoProvider [script-atom]
  proto/ILLMProvider
  (chat-completion [_ _params]
    (let [[head & tail] @script-atom]
      (reset! script-atom (or tail []))
      (or head {:role "assistant" :content "echo: done"})))
  (chat-completion-stream [_ _params]
    (throw (ex-info "EchoProvider does not implement streaming"
                    {:provider :echo}))))

(defn ->echo
  "Construct an EchoProvider.

   With no script: returns `{:role \"assistant\" :content \"echo: done\"}`
   for every call.

   With a script vector: each call pops and returns the next entry; falls
   back to the default once the script is exhausted.

   Each entry is in OpenRouter response shape, e.g.
     {:tool_calls [{:id \"t1\" :type \"function\"
                    :function {:name \"read\" :arguments \"{}\"}}]}
     {:content \"final answer\"}"
  ([]
   (->EchoProvider (atom [])))
  ([script]
   (->EchoProvider (atom (vec script)))))
