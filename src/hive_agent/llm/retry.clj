;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.retry
  "Provider-agnostic retry envelope for LLM calls.

   Ported from eca.llm-api/maybe-retry (clones-ref/eca/src/eca/llm_api.clj).
   Wraps any thunk that may throw an `ex-info` whose data carries
   `{:status :body}` (the convention used by both
   `hive-agent.llm.request-fsm` and `hive-agent.llm.openrouter`).

   Why this exists:
     1. Both anthropic.clj (via request-fsm) and openrouter.clj implement
        retry independently. This ns consolidates the policy in one
        place so user retry-rules + telemetry events apply uniformly.
     2. eca + claude-code-haha both retry at the API layer above the
        provider — this is the validated pattern. Provider-internal
        retries remain as a defense in depth for short bursts but the
        long-window policy lives here.

   Public API:
     `(with-retry thunk opts)` — invoke thunk, retrying on retryable
     errors per opts. Returns thunk's value on success; rethrows on
     non-retryable or retry-exhaust.

   Defaults match claude-code-haha's SSE transport:
     :max-retries     8     ;; covers ~4min window when capped
     :base-delay-ms   2000
     :backoff-mult    2
     :max-delay-ms    60000 ;; cap individual sleep

   Callbacks (all optional):
     :on-retry       (fn [{:keys [attempt max-retries delay-ms error-data
                                  classified]}] ...)
     :cancelled?     (fn []) — return truthy to bail out mid-sleep
     :emit-event!    (fn [event-map]) — receives a `:llm/retry-scheduled`
                      event built via hive-agent.events.builders. The
                      caller is responsible for routing it to the
                      hive-events bus (this ns has no event-bus
                      dependency)."
  (:require [hive-agent.events.builders :as eb]
            [hive-agent.llm.errors :as errs]))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(def ^:private default-opts
  {:max-retries   8
   :base-delay-ms 2000
   :backoff-mult  2
   :max-delay-ms  60000})

(defn- compute-delay-ms
  "Exponential backoff with jitter, capped at `max-delay-ms`."
  [{:keys [base-delay-ms backoff-mult max-delay-ms]} attempt]
  (let [base   (long (* base-delay-ms (Math/pow backoff-mult (long attempt))))
        capped (min base max-delay-ms)
        jitter (long (* capped (rand)))]
    (+ (quot capped 2) jitter)))

(defn- sleep-with-cancel!
  "Sleep `duration-ms`, polling `cancelled?` every 100ms.
   Returns true on full sleep, false if cancelled."
  [duration-ms cancelled?]
  (let [poll-ms 100]
    (loop [remaining duration-ms]
      (cond
        (and cancelled? (cancelled?)) false
        (<= remaining 0)              true
        :else (let [chunk (min remaining poll-ms)]
                (Thread/sleep (long chunk))
                (recur (long (- remaining chunk))))))))

(defn- exception->error-data
  "Extract the error-data shape consumed by `errors/classify-error` from
   any Throwable. Falls back to `:message` from `ex-message` when the
   exception carries no HTTP-shaped data."
  [^Throwable t]
  (let [d (ex-data t)]
    (cond-> {:exception t
             :message   (ex-message t)}
      (:status d) (assoc :status (:status d))
      (:body d)   (assoc :body (:body d)))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn- run-attempt
  "Run the thunk once, answering [result nil] on success or [nil throwable]."
  [thunk]
  (try [(thunk) nil]
       (catch Throwable t [nil t])))

(defn- safely!
  "Run THUNK, catching anything it throws and reporting WHICH callback threw.
   A telemetry hook must never be the reason a retry is abandoned."
  [what thunk]
  (try (thunk)
       (catch Throwable e
         (println what (ex-message e)))))

(defn- notify-retry!
  "Tell the caller's telemetry hooks that a retry was scheduled: the on-retry
   callback first, then the bus event. Each is isolated; neither can throw."
  [ctx {:keys [on-retry emit-event! agent-id turn model]}]
  (when on-retry
    (safely! "with-retry on-retry callback threw:" #(on-retry ctx)))
  (when emit-event!
    (safely! "with-retry emit-event! threw:"
             #(emit-event!
               (eb/llm-retry-scheduled
                {:agent-id agent-id
                 :turn     turn
                 :model    model
                 :attempt  (:attempt ctx)
                 :delay-ms (:delay-ms ctx)
                 :category (:error/type (:classified ctx))})))))

(defn- retry-context
  "The retry attempt's description, as the telemetry hooks read it. ATTEMPT is
   0-based, so the reported attempt is 1-based."
  [opts* attempt error-data classified]
  {:attempt     (inc attempt)
   :max-retries (:max-retries opts*)
   :delay-ms   (compute-delay-ms opts* attempt)
   :error-data error-data
   :classified classified})

(defn- retry?
  "True when another attempt is worth making: the failure classified as
   retryable, the budget is not spent, and the caller has not cancelled.
   CANCELLED is the value `:cancelled?` answered for this attempt."
  [error-data opts* attempt cancelled]
  (and (not cancelled)
       (errs/retryable? error-data (:retry-rules opts*))
       (< attempt (:max-retries opts*))))

(defn- retry-step
  "Hand THROWABLE, the failure of ATTEMPT, either by rethrowing it or by
   sleeping through the backoff and answering :retry. A sleep the caller
   cancels mid-way still rethrows."
  [opts* attempt throwable cancelled]
  (let [retry-rules (:retry-rules opts*)
        error-data  (exception->error-data throwable)
        classified  (errs/classify-error error-data retry-rules)]
    (when-not (retry? error-data opts* attempt cancelled)
      (throw throwable))
    (let [ctx (retry-context opts* attempt error-data classified)]
      (notify-retry! ctx opts*)
      (when-not (sleep-with-cancel! (:delay-ms ctx) (:cancelled? opts*))
        (throw throwable))
      :retry)))


(defn with-retry
  "Invoke `thunk` (a 0-arity fn), retrying on retryable errors.

   Options (all optional — defaults documented at top of ns):
     :max-retries    long              How many retries before giving up.
     :base-delay-ms  long              First backoff base.
     :backoff-mult   number            Exponent base; default 2.
     :max-delay-ms   long              Per-sleep cap.
     :retry-rules    [rule-map]        User-defined classification rules
                                       (see errors/classify-error).
     :cancelled?     0-arg fn → bool   Bail out cooperatively.
     :on-retry       1-arg callback    Telemetry hook.
     :emit-event!    1-arg callback    Bus-route the retry event.
     :agent-id       any               Attached to retry events.
     :turn           long              Attached to retry events.
     :model          string            Attached to retry events.

   On retryable error: classify, sleep, recurse. On non-retryable or
   retry-exhaust: rethrow the original exception."
  ([thunk] (with-retry thunk {}))
  ([thunk opts]
   (let [{:keys [cancelled?] :as opts*} (merge default-opts opts)]
     (loop [attempt 0]
       (let [[result throwable] (run-attempt thunk)]
         (if (nil? throwable)
           result
           (do (retry-step opts* attempt throwable (when cancelled? (cancelled?)))
               (recur (inc attempt)))))))))
