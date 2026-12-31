(ns hive-agent.loop.turn.llm
  "LLM call orchestration with retry + single-fallback-hop.

   Stratification (CPPB):
     Boundary  — hive-agent.loop.turn.llm.boundary  : the external LLM I/O
                 seam; returns a hive-dsl Result.
     Policy    — hive-agent.loop.turn.llm.policy    : pure error→RetryAction.
     Events    — hive-agent.loop.turn.llm.events    : observability emit shims.
     This ns   — orchestration. Composes boundary + policy + events into
                 a per-model retry loop (`run-model`) and a single-fallback-hop
                 outer (`call-llm`).

   Design:
     - Boundary captures every throwable into a Result. Nothing else uses
       try/catch for control flow.
     - `run-model` is a tail-recursive reduce over `boundary/call-once`,
       choosing next state via `policy/classify-and-decide` and dispatching
       its `RetryAction` ADT. Returns a `ModelOutcome` ADT.
     - `call-llm` runs primary, then optional fallback. Pure dispatch over
       `ModelOutcome` — no exceptions, no nested try/catch, no shared state.

   Stalled-loop fix (2026-05-06): the prior idle-retry cycle slept
   60s/5min/20min and recycled the model chain on every-model-404 — making
   lings appear stuck for ~26min. Removed: when both primary and the single
   fallback exhaust, return error map immediately so the headless monitor
   surfaces :spawn/failed for the coordinator."
  (:require [hive-agent.tools.bridge :as bridge]
            [taoensso.timbre :as log]
            [hive-agent.loop.retry :refer [default-llm-retry-opts]]
            [hive-agent.loop.turn.llm.boundary :as boundary]
            [hive-agent.loop.turn.llm.policy :as policy]
            [hive-agent.loop.turn.llm.events :as events]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-dsl.adt :as adt]
            [hive-dsl.result :as r]
            [hive-agent.loop.observe :as observe]))

;; ---------------------------------------------------------------------------
;; Helpers — sleep + legacy error shape
;; ---------------------------------------------------------------------------

(defn cancellable-sleep
  "Sleep `delay-ms` total, polling `abort-flag` every ~100ms. `abort-flag`
   may be a deref-able (atom, volatile, promise) or nil. Returns true on
   normal completion, false if the abort-flag became truthy mid-sleep."
  [delay-ms abort-flag]
  (loop [remaining delay-ms]
    (cond
      (and abort-flag (deref abort-flag)) false
      (<= remaining 0)                    true
      :else (let [chunk (min remaining 100)]
              (Thread/sleep (long chunk))
              (recur (- remaining chunk))))))

(defn- error-result
  "Legacy error-shape map. Single seam — every terminal failure path in
   `call-llm` funnels through here. Future callers that pattern-match on
   ModelOutcome via `run-model` directly do not need this shape."
  [err-msg]
  {:content       (str "Error calling model: " err-msg)
   :error         true
   :error-message err-msg})

;; ---------------------------------------------------------------------------
;; Backward-compat shim — single throwing call
;; ---------------------------------------------------------------------------

(defn call-llm-once
  "Single LLM call returning a response map; throws on failure to preserve
   the legacy throwing contract. New code should call `boundary/call-once`
   directly and consume the Result."
  [router messages model tool-schemas provider api-key]
  (let [result (boundary/call-once router messages model
                                   tool-schemas provider api-key)]
    (if (r/ok? result)
      (:ok result)
      (throw (or (:exception result)
                 (ex-info (or (:message result) "LLM call failed")
                          (dissoc result :exception)))))))

;; ---------------------------------------------------------------------------
;; Per-model orchestration — Result → RetryAction → ModelOutcome
;; ---------------------------------------------------------------------------

(defn- attempt-step
  "One iteration: boundary/call-once + classify + emit. Pure data-out:
   either `[:continue next-attempt]` (recur), or a terminal `ModelOutcome`.

   Splitting this out keeps `run-model` a thin loop, isolates the side
   effect (sleep) into its own branch, and makes the dispatch testable
   without a real router. The agent id goes with the request so providers
   that key a prompt cache by it (ChatGPT) reuse the agent's prefix."
  [router model event-ctx
   {:keys [messages tool-schemas provider api-key abort-flag effort] :as _opts}
   policy-opts attempt]
  (let [{:keys [agent-id turn]} event-ctx
        _ (events/request-started! agent-id turn model attempt)
        started (System/nanoTime)
        result (boundary/call-once router messages model
                                   tool-schemas provider api-key agent-id effort)
        _ (when (seq (observe/observers))
            (observe/notify-llm-call!
             (observe/call-record
              {:agent-id agent-id :run-id (:run-id event-ctx) :turn turn
               :attempt (inc attempt) :provider provider :model-requested model
               :latency-ms (quot (- (System/nanoTime) started) 1000000)}
              (if (r/ok? result) (:ok result) {:error true}))))]
    (if (r/ok? result)
      (outcomes/model-outcome :model/ok {:response (:ok result)})
      (let [e      (or (:exception result)
                       (ex-info (or (:message result) "err") {}))
            action (policy/classify-and-decide e attempt policy-opts)]
        (log/warn {:event :loop/llm-error
                   :turn turn :attempt attempt :model model
                   :error-message (ex-message e)
                   :action (first action)})
        (adt/adt-case outcomes/RetryAction action
          :retry-action/retry
          (let [{:keys [delay-ms next-attempt category]} action]
            (events/retry-scheduled! agent-id turn model
                                     next-attempt delay-ms category)
            (if (cancellable-sleep delay-ms abort-flag)
              [:continue next-attempt]
              (outcomes/model-outcome :model/aborted {})))

          :retry-action/fallback
          (outcomes/model-outcome :model/exhausted
                                  {:reason (:reason action)})

          :retry-action/fail
          (let [err-msg (:error-message action)]
            (events/request-failed! agent-id turn model
                                    (inc attempt) err-msg)
            (outcomes/model-outcome :model/failed
                                    {:error-message err-msg})))))))

(defn run-model
  "Drive ONE model through retry → policy → ModelOutcome.

   Tail-recursive over `attempt-step`. Zero exceptions used for control
   flow — all branching is ADT dispatch.

   Args:
     router    — LLM router (satisfies `hive-agent.llm.protocol/IChatCompletion`).
     model     — provider/model id (e.g. \"anthropic/claude-opus-4-7\").
     event-ctx — {:agent-id .. :turn ..}; emit-only, both fields optional.
     opts      — {:messages :tool-schemas :provider :api-key
                  :retry-opts :abort-flag}.

   Returns one of:
     [:model/ok        {:response m}]
     [:model/exhausted {:reason :model-fallback|:transient-exhausted|:unknown-exhausted}]
     [:model/failed    {:error-message s}]
     [:model/aborted   {}]"
  [router model event-ctx opts]
  (let [policy-opts (merge default-llm-retry-opts (:retry-opts opts))]
    (loop [attempt 0]
      (let [step (attempt-step router model event-ctx opts policy-opts attempt)]
        (if (and (vector? step) (= :continue (first step)))
          (recur (second step))
          step)))))

;; ---------------------------------------------------------------------------
;; Outer — primary then optional single fallback hop
;; ---------------------------------------------------------------------------

(defn- handle-exhausted
  "Primary exhausted: emit + run fallback if configured, else fail.
   Returns a response map (success) or the legacy error-result map."
  [router messages model fallback event-ctx opts primary-reason]
  (let [{:keys [agent-id turn]} event-ctx]
    (if-not fallback
      (let [msg (str "Primary model exhausted (" (name primary-reason)
                     "); no fallback configured")]
        (log/error {:event :loop/llm-no-fallback :model model :reason primary-reason})
        (events/request-failed! agent-id turn model 1 msg)
        (error-result msg))
      (do
        (log/info {:event :loop/model-fallback-hop
                   :from model :to fallback :reason primary-reason})
        (events/model-fallback! agent-id turn model fallback primary-reason)
        (let [fb-outcome (run-model router fallback event-ctx
                                    (assoc opts :messages messages))]
          (adt/adt-case outcomes/ModelOutcome fb-outcome
            :model/ok        (:response fb-outcome)
            :model/aborted   (error-result "Aborted during fallback retry")
            :model/failed    (do
                               (events/request-failed! agent-id turn fallback 1
                                                       (:error-message fb-outcome))
                               (error-result (:error-message fb-outcome)))
            :model/exhausted (let [r (:reason fb-outcome)
                                   msg (str "Fallback model also exhausted ("
                                            (name r) "); no further fallback")]
                               (log/error {:event :loop/fallback-exhausted
                                           :primary model :fallback fallback
                                           :reason r})
                               (events/request-failed! agent-id turn fallback 1 msg)
                               (error-result msg))))))))

(defn call-llm
  "Call LLM with retry + single fallback-model hop.

   Behaviour:
     - Run primary `model` via `run-model`.
     - On :model/ok        → return response map.
     - On :model/failed    → return legacy error-result (no hop).
     - On :model/aborted   → return legacy error-result.
     - On :model/exhausted → if `fallback-models` provides a non-primary
                             entry, run it once via `run-model`; otherwise
                             return error.

   Zero exceptions for control flow. The legacy error-shape
   `{:content :error :error-message}` is the single seam to maintain
   compat with non-ROP callers — direct ROP consumers can call
   `run-model` and dispatch on `ModelOutcome` themselves.

   Args:
     router messages model tool-schemas provider api-key turn
     & [{:keys [agent-id fallback-models retry-opts abort-flag]}]"
  [router messages model tool-schemas provider api-key turn
   & [{:keys [agent-id run-id fallback-models retry-opts abort-flag effort]}]]
  (let [event-ctx {:agent-id agent-id :run-id run-id :turn turn}
        opts      {:messages     messages
                   :tool-schemas tool-schemas
                   :provider     provider
                   :api-key      api-key
                   :retry-opts   retry-opts
                   :abort-flag   abort-flag
                   :effort       effort}
        primary   (run-model router model event-ctx opts)
        fallback  (first (remove #{model} (or fallback-models [])))]
    (adt/adt-case outcomes/ModelOutcome primary
      :model/ok        (:response primary)
      :model/failed    (error-result (:error-message primary))
      :model/aborted   (error-result "Aborted during retry sleep")
      :model/exhausted (handle-exhausted router messages model fallback
                                         event-ctx opts (:reason primary)))))

;; ---------------------------------------------------------------------------
;; Tool execution — unchanged
;; ---------------------------------------------------------------------------

(defn execute-tools
  "Execute tool calls from an LLM response. Returns vector of tool result messages.
   `budget` (optional) is the run's TurnBudget atom, handed to the ToolContext
   so `request_turns` extends the same value the loop reads its limit from."
  ([tool-calls cwd agent-id turn] (execute-tools tool-calls cwd agent-id turn nil))
  ([tool-calls cwd agent-id turn budget]
   (execute-tools tool-calls cwd agent-id turn budget nil))
  ([tool-calls cwd agent-id turn budget tool-policy]
   (let [tool-ctx (bridge/make-context (merge {:cwd cwd :agent-id agent-id :budget budget}
                                              tool-policy))]
     (try
       (bridge/execute-tool-calls tool-ctx tool-calls)
       (catch Exception e
         (println (format "[loop] Turn %d tool execution error: %s" turn (.getMessage e)))
         (mapv (fn [tc]
                 {:role         "tool"
                  :tool_call_id (:id tc)
                  :content      (str "Error: " (.getMessage e))})
               tool-calls))))))
