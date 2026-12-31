(ns hive-agent.loop.retry
  (:require [clojure.string :as str]))

(declare default-llm-retry-opts classify-llm-error calculate-retry-delay)

(def default-llm-retry-opts
  "Default retry configuration for LLM calls."
  {:max-retries        3
   :initial-delay-ms   1000
   :max-delay-ms       30000
   :backoff-multiplier 2.0
   :jitter-factor      0.2})

(defn classify-llm-error
  "Classify an LLM exception into :transient, :model-fallback, :permanent, or :unknown."
  [^Exception e]
  (let [data   (ex-data e)
        msg    (str/lower-case (str (ex-message e)))
        status (:status data)]
    (cond
      ;; A provider that classified the failure itself is believed: it knows
      ;; more than a message match does. :chatgpt/stream-failed is a stream
      ;; the provider cut short (stalled, truncated, or broken mid-body),
      ;; which an earlier bug report showed must retry on the
      ;; transient rail, not the two-try :unknown one.
      (contains? #{:rate-limited :overloaded :retryable-custom
                   :premature-stop :chatgpt/stream-failed}
                 (:error/type data))
      :transient

      ;; Rate limit / overloaded / quota
      (or (= 429 status) (= 529 status)
          (str/includes? msg "rate limit")
          (str/includes? msg "too many requests")
          (str/includes? msg "quota exceeded")
          (str/includes? msg "overloaded"))
      :transient

      ;; Timeout
      (or (instance? java.net.SocketTimeoutException e)
          (instance? java.net.SocketTimeoutException (.getCause e))
          (str/includes? msg "timed out")
          (str/includes? msg "timeout"))
      :transient

      ;; Server errors (5xx)
      (and status (<= 500 status 599))
      :transient

      ;; Model not found / unavailable → try fallback
      (or (= 404 status)
          (str/includes? msg "model not found")
          (str/includes? msg "not available")
          (str/includes? msg "does not exist")
          (str/includes? msg "empty response"))
      :model-fallback

      ;; Auth errors → permanent, don't retry
      (or (= 401 status) (= 403 status)
          (str/includes? msg "unauthorized")
          (str/includes? msg "invalid api key")
          (str/includes? msg "forbidden"))
      :permanent

      :else :unknown)))

(defn calculate-retry-delay
  "Exponential backoff with jitter. Returns delay in ms."
  [attempt {:keys [initial-delay-ms max-delay-ms backoff-multiplier jitter-factor]}]
  (let [base   (* initial-delay-ms (Math/pow backoff-multiplier attempt))
        capped (min base max-delay-ms)
        jitter (* capped jitter-factor (rand))]
    (long (+ capped jitter))))
