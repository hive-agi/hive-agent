;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.error-evidence
  "Provider failure evidence and its classification into a recovery rail.

   Two pure steps, kept apart so the table is testable without a network:

     exception->evidence  a thrown provider failure -> plain evidence map
     classify             evidence map -> {:error/type t :recovery/rail r}

   Why evidence is gathered from the WHOLE cause chain: hive.events.fsm
   rewraps any exception a state handler throws as
   (ex-info \"handler error\" {:current-state-id .. :data .. :error ex}).
   The real failure (a socket timeout, a connection reset) sits in ex-data
   :error, not in .getCause, so a reader of the outer exception sees only the
   words \"handler error\", no status and no body. Live 2026-10-03 18:24 that
   is what several Anthropic lings died on: :unknown, put on the :permanent
   rail, never retried.

   Rails (hive-agent.llm.resilience runs them):
     :rate-limited  429, rate_limit_error            transient
     :overloaded    5xx, overloaded_error, api_error,
                    timeouts, connection resets      transient
     :unknown       no evidence at all               transient, small bound
     :auth          401/403, authentication_error    one credential re-read
     :malformed     400, invalid_request_error       terminal, diagnosed
     :permanent     context overflow, 404, permission_error, other 4xx

   An evidence-free failure is never :permanent: it rides :unknown.")

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def rails
  "Every recovery rail `classify` may return."
  #{:rate-limited :overloaded :unknown :auth :malformed :permanent})

(def rail->class
  "The coarse retry class of each rail: may asking again succeed?"
  {:rate-limited :transient
   :overloaded   :transient
   :unknown      :transient
   :auth         :permanent
   :malformed    :permanent
   :permanent    :permanent})

(def provider-error-types
  "Anthropic (and Anthropic-shaped) `error.type` -> classification."
  {"overloaded_error"      {:error/type :overloaded       :recovery/rail :overloaded}
   "api_error"             {:error/type :api-error        :recovery/rail :overloaded}
   "rate_limit_error"      {:error/type :rate-limited     :recovery/rail :rate-limited}
   "timeout_error"         {:error/type :timeout          :recovery/rail :overloaded}
   "authentication_error"  {:error/type :auth             :recovery/rail :auth}
   "permission_error"      {:error/type :permission       :recovery/rail :permanent}
   "invalid_request_error" {:error/type :invalid-request  :recovery/rail :malformed}
   "not_found_error"       {:error/type :not-found        :recovery/rail :permanent}
   "request_too_large"     {:error/type :context-overflow :recovery/rail :permanent}})

(def ^:private context-overflow-patterns
  [#"(?i)prompt is too long" #"(?i)too many tokens" #"(?i)context.length.exceeded"
   #"(?i)maximum context length" #"(?i)input is too long" #"(?i)request too large"])

(def ^:private message-table
  "Free-text signals, first match wins. Used only when no status, provider
   type or exception class decided."
  [[[#"(?i)unauthorized" #"(?i)invalid api key" #"(?i)forbidden"]
    {:error/type :auth :recovery/rail :auth}]
   [[#"(?i)rate.?limit" #"(?i)too many requests" #"(?i)quota" #"(?i)throttl"]
    {:error/type :rate-limited :recovery/rail :rate-limited}]
   [[#"(?i)overloaded"]
    {:error/type :overloaded :recovery/rail :overloaded}]
   [[#"(?i)timed out" #"(?i)timeout"]
    {:error/type :timeout :recovery/rail :overloaded}]
   [[#"(?i)connection" #"(?i)reset by peer" #"(?i)broken pipe" #"(?i)host is unreachable"
     #"(?i)handshake" #"(?i)premature eof" #"(?i)internal server error"]
    {:error/type :connection :recovery/rail :overloaded}]])

(def ^:private exception-classes
  "Exception class name in the cause chain -> classification."
  [["java.net.SocketTimeoutException"            {:error/type :timeout :recovery/rail :overloaded}]
   ["java.net.http.HttpTimeoutException"         {:error/type :timeout :recovery/rail :overloaded}]
   ["java.net.http.HttpConnectTimeoutException"  {:error/type :timeout :recovery/rail :overloaded}]
   ["java.util.concurrent.TimeoutException"      {:error/type :timeout :recovery/rail :overloaded}]
   ["java.net.ConnectException"                  {:error/type :connection :recovery/rail :overloaded}]
   ["java.net.SocketException"                   {:error/type :connection :recovery/rail :overloaded}]
   ["java.net.UnknownHostException"              {:error/type :connection :recovery/rail :overloaded}]
   ["javax.net.ssl.SSLException"                 {:error/type :connection :recovery/rail :overloaded}]
   ["java.io.EOFException"                       {:error/type :connection :recovery/rail :overloaded}]])

;; =============================================================================
;; Pure: classification
;; =============================================================================

(defn provider-error-type
  "The provider's `error.type` (\"overloaded_error\", ...) named in `s`, a
   JSON body or SSE data line, or nil. A regex, not a parse: a truncated
   snippet still names its type."
  [s]
  (when (string? s)
    (second (re-find #"\"type\"\s*:\s*\"([a-z_]+_error|request_too_large)\"" s))))

(def ^:private status-table
  "The HTTP statuses whose classification is exact."
  {429 {:error/type :rate-limited     :recovery/rail :rate-limited}
   503 {:error/type :overloaded       :recovery/rail :overloaded}
   529 {:error/type :overloaded       :recovery/rail :overloaded}
   408 {:error/type :timeout          :recovery/rail :overloaded}
   504 {:error/type :timeout          :recovery/rail :overloaded}
   401 {:error/type :auth             :recovery/rail :auth}
   403 {:error/type :auth             :recovery/rail :auth}
   400 {:error/type :invalid-request  :recovery/rail :malformed}
   413 {:error/type :context-overflow :recovery/rail :permanent}
   404 {:error/type :not-found        :recovery/rail :permanent}})

(defn- by-status
  "The classification an HTTP STATUS carries: the exact table first, then the
   two catch-all ranges every other 5xx and 4xx fall into."
  [status]
  (when (integer? status)
    (or (get status-table status)
        (cond
          (<= 500 status 599) {:error/type :api-error    :recovery/rail :overloaded}
          (<= 400 status 499) {:error/type :client-error :recovery/rail :permanent}
          :else nil))))

(defn- texts [{:keys [message messages body]}]
  (filter string? (concat [message] messages [body])))

(defn- matches? [ts patterns]
  (some (fn [t] (some #(re-find % t) patterns)) ts))


(def ^:private verdict-table
  "The explicit `:error/type` verdicts a caller already reached that outrank
   any evidence read off the wire: the caller knows what a status cannot."
  {:rate-limited      {:error/type :rate-limited      :recovery/rail :rate-limited}
   :request-too-large {:error/type :request-too-large :recovery/rail :permanent}})

(defn- context-overflow
  "A message saying the request was over the model's context limit. Read off
   the text, so a request refused before any status arrived still classifies."
  [ts]
  (when (matches? ts context-overflow-patterns)
    {:error/type :context-overflow :recovery/rail :permanent}))

(defn- by-send-failure
  "The peer would not take a body the provider limit accepts: the connection
   closed mid-upload, so the same request may yet succeed."
  [ev]
  (when (= :request-send-failed (:error/type ev))
    {:error/type :request-send-failed :recovery/rail :overloaded}))

(defn- by-provider-type
  "The classification of the provider's own `error.type`, when it named one."
  [ts ev]
  (get provider-error-types (or (:provider-error-type ev) (some provider-error-type ts))))

(defn- by-exception-class
  "The classification of the first exception class in the cause chain the
   table names."
  [ev]
  (some (fn [[cls c]] (when (some #{cls} (:exception-classes ev)) c)) exception-classes))

(defn- by-message
  "The classification of the first free-text signal the messages carry."
  [ts]
  (some (fn [[ps c]] (when (matches? ts ps) c)) message-table))

(defn classify
  "Classify provider failure `evidence` into {:error/type t :recovery/rail r}.
   Pure and total: r is always one of `rails`.

   `evidence` keys (all optional): :status, :provider-error-type, :body,
   :message, :messages (the cause chain's), :exception-classes, :error/type.
   Precedence: explicit :rate-limited, :request-too-large or
   :request-send-failed verdict > context overflow > provider error.type >
   HTTP status > exception class > message words > :unknown. A request body
   over the provider limit (hive-agent.llm.request-fsm/send-failure) is
   :permanent: the same history is refused the same way on every retry. A
   smaller body the peer would not take (`Error writing to server`: the
   connection closed mid-upload) is a dropped connection, :overloaded."
  [evidence]
  (let [ev (if (map? evidence) evidence {})
        ts (texts ev)
        ;; Strongest evidence first; each rule answers nil when it has no
        ;; verdict, so the first non-nil decides and the last is the default.
        rules [(fn [ev] (get verdict-table (:error/type ev)))
               (fn [_]  (context-overflow ts))
               (fn [ev] (by-send-failure ev))
               (fn [ev] (by-provider-type ts ev))
               (fn [ev] (by-status (:status ev)))
               (fn [ev] (by-exception-class ev))
               (fn [_]  (by-message ts))
               (constantly {:error/type :unknown :recovery/rail :unknown})]]
    (some (fn [rule] (rule ev)) rules)))

(defn evidence-free?
  "True when `evidence` names nothing `classify` recognises."
  [evidence]
  (= :unknown (:error/type (classify evidence))))

;; =============================================================================
;; Pure: evidence from a thrown failure
;; =============================================================================

(def ^:private max-chain 8)
(def ^:private snippet-chars 500)

(defn snippet
  "`s` cut to a short carried copy, or nil."
  [s]
  (when (string? s) (subs s 0 (min snippet-chars (count s)))))

(defn cause-chain
  "`e` and the failures behind it: ex-data :error (hive.events.fsm's handler
   wrapper) or .getCause, whichever names a Throwable. Bounded, cycle-safe."
  [^Throwable e]
  (loop [t e acc []]
    (if (or (nil? t) (>= (count acc) max-chain) (some #(identical? t %) acc))
      acc
      (let [nested (:error (ex-data t))]
        (recur (if (instance? Throwable nested) nested (.getCause ^Throwable t))
               (conj acc t))))))

(defn exception->evidence
  "The evidence a thrown provider failure carries, gathered over its cause
   chain: {:status :error/type :retry-after-ms :reset :claim
   :provider-error-type :body :message :messages :exception-classes
   :latency-ms :fsm-state}, nil values dropped."
  [^Throwable e]
  (let [chain (cause-chain e)
        datas (keep ex-data chain)
        body (some #(let [b (:body %)] (when (and (string? b) (not= "<stream>" b)) b)) datas)
        msgs (vec (keep ex-message chain))]
    (into {}
          (remove (comp nil? val))
          {:status (some #(when (integer? (:status %)) (:status %)) datas)
           :error/type (some :error/type datas)
           :retry-after-ms (some :retry-after-ms datas)
           :reset (some :reset datas)
           :claim (some :claim datas)
           :provider-error-type (or (some :provider-error-type datas)
                                    (some provider-error-type (cons body msgs)))
           :body (snippet body)
           :message (ex-message e)
           :messages (when (next chain) msgs)
           :exception-classes (mapv #(.getName (class %)) chain)
           :latency-ms (some :latency-ms datas)
           :fsm-state (some #(some-> (:current-state-id %) str) datas)})))
