;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.request-fsm
  "FSM-driven HTTP request lifecycle with retry.

   States: ::request → ::success | ::retryable → ::wait → ::request | ::error

   Replaces the imperative do-request-with-retry loop in anthropic.clj
   with a declarative FSM using hive.events.fsm.

   Resources (injected at run time):
     :headers    — HTTP headers map
     :body-map   — request body as Clojure map
     :stream?    — boolean, stream mode

   Data (flows through FSM states):
     :attempt    — current attempt number (0-based)
     :response   — last HTTP response
     :wait-ms    — milliseconds to wait before retry
     :error      — error info on terminal failure"
  (:require [hive.events.fsm :as fsm]
            [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.auth.oauth :as oauth]
            [hive-dsl.result :refer [rescue]]
            [hive-agent.llm.errors :as errs]
            [hive-agent.llm.http-error :as http-error]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.llm.rate-limit-wait :as rate-limit-wait]
            [malli.core :as m]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def ^:private api-url "https://api.anthropic.com/v1/messages")
(def ^:private max-retries 5)
(def ^:private initial-backoff-ms 1000)
;; =============================================================================
;; Pure Helpers
;; =============================================================================

(defn- success? [status] (<= 200 status 299))

(defn- response->error-data
  "Shape an HTTP response into the error-data map consumed by
   `hive-agent.llm.errors/classify-error`. Body is included only when
   it is already a string (non-stream path) — stream bodies are
   InputStreams we must not consume here. Status alone still
   classifies 429/401/5xx correctly."
  [{:keys [status body]}]
  (cond-> {:status status}
    (string? body) (assoc :body body)))

(defn- retryable?
  "Decide whether an HTTP attempt should be retried.
   Delegates classification to `hive-agent.llm.errors/retryable?`
   so SSE-stream patterns and user retry-rules are respected.
   The attempt-count gate stays here (FSM-local concern)."
  [response attempt]
  (and (errs/retryable? (response->error-data response))
       (< attempt max-retries)))

(defn backoff-ms
  "Exponential backoff with jitter. Pure function of attempt number."
  [attempt]
  (let [base (* initial-backoff-ms (Math/pow 2 attempt))]
    (long (+ base (rand-int (max 1 (int (/ base 4))))))))

(defn parse-retry-after
  "Parse Retry-After header (seconds -> ms). Returns ms or nil."
  [resp]
  (rescue nil
    (when-let [raw (get-in resp [:headers "retry-after"])]
      (* (Long/parseLong (str/trim (str raw))) 1000))))

(defn rate-limit-window
  "What a rate-limited RESPONSE says about its window, straight off the
   headers: {:retry-after-ms :reset :claim}. :reset is epoch seconds (the
   Anthropic unified headers) and :claim the representative claim; a value the
   headers do not name is nil. Pure.

   Read on the TERMINAL path too, not only when the wait exceeds the cap, so
   a 429 that exhausted the retry budget still carries the provider's
   Retry-After into rate-limit-park (hive-agent.loop.rate-limit-park) instead
   of parking on the 15 min default."
  [response]
  (let [headers (into {} (map (fn [[k v]] [(str/lower-case (name k)) v]) (:headers response)))
        header (fn [suffix] (get headers (str "anthropic-ratelimit-unified-" suffix)))]
    {:retry-after-ms (parse-retry-after (assoc response :headers headers))
     :reset (rescue nil (some-> (or (header "reset")
                                    (header "7d-reset") (header "5h-reset"))
                                str Long/parseLong))
     :claim (header "representative-claim")}))

(m/=> rate-limit-window [:=> [:cat :map] [:map
                                          [:retry-after-ms [:maybe :int]]
                                          [:reset [:maybe :int]]
                                          [:claim [:maybe :string]]]])

(defn wait-decision
  "Pure retry decision: rejected quota or a provider wait above the cap fails fast.
   A 429 that is only over the cap carries its Retry-After alone: Anthropic
   sends the unified reset and representative claim on EVERY response, an
   'allowed' one included, and reading them as a spent quota would park a
   short throttle until the reset and make the railway fail on its first
   attempt. They ride on the :fail decision
   only when the unified status says rejected."
  [response attempt {:keys [max-wait-ms]}]
  (let [headers (into {} (map (fn [[k v]] [(str/lower-case (name k)) v]) (:headers response)))
        header (fn [suffix] (get headers (str "anthropic-ratelimit-unified-" suffix)))
        rejected? (some #(= "rejected" (some-> (header %) str str/lower-case))
                        ["status" "7d-status" "5h-status"])
        {:keys [retry-after-ms reset claim]} (rate-limit-window response)
        wait-ms (or retry-after-ms (backoff-ms attempt))]
    (if (or rejected? (> wait-ms (or max-wait-ms 120000)))
      {:fail {:error/type :rate-limited
              :retry-after-ms retry-after-ms
              :reset (when rejected? reset)
              :claim (when rejected? claim)}}
      {:wait-ms wait-ms})))

;; =============================================================================
;; FSM State Handlers
;; =============================================================================

(def ^:dynamic *http-post*
  "The HTTP POST `request-handler` sends through, (fn [url opts]) -> response.
   Read at call time; defaults to `clj-http.lite.client/post`."
  (fn [url opts] (http/post url opts)))

(def ^:dynamic *backoff-shout*
  "Run-scoped progress port, bound by the ling's existing safe-shout path."
  nil)

(def ^:dynamic *http-timeouts*
  "Connect and read timeouts (ms) for every LLM POST. Without them clj-http.lite
   (HttpURLConnection) waits forever: on 2026-10-04 ChatGPT stream connections
   that stopped sending (response headers, or the SSE body mid-way) froze lings
   until killed. The read timeout also bounds each read of a streamed body, so a
   stalled SSE stream fails instead of hanging. Env
   HIVE_AGENT_LLM_CONNECT_TIMEOUT_MS / HIVE_AGENT_LLM_READ_TIMEOUT_MS override
   the defaults."
  (let [env-ms (fn [k default]
                 (or (some-> (System/getenv k) parse-long) default))]
    {:conn-timeout   (env-ms "HIVE_AGENT_LLM_CONNECT_TIMEOUT_MS" 15000)
     :socket-timeout (env-ms "HIVE_AGENT_LLM_READ_TIMEOUT_MS" 180000)}))

(def max-request-bytes
  "The largest request body a provider accepts (the Anthropic Messages API
   limit, 32 MB). A larger body is refused, often by the server closing the
   connection mid-upload, which HttpURLConnection reports only as
   `Error writing to server`."
  (* 32 1024 1024))

(defn- cause-chain
  "Distinct `Class: message` strings of E and its causes, outermost first.
   HttpURLConnection chains the real socket error (Broken pipe, Connection
   reset) under a generic `Error writing to server`."
  [^Throwable e]
  (->> (iterate #(.getCause ^Throwable %) e)
       (take-while some?)
       (take 8)
       (map #(str (.getName (class %)) ": " (ex-message %)))
       distinct
       vec))

(defn- url-target
  "scheme://host[:port]/path of URL, without the query string."
  [url]
  (or (rescue nil
        (let [u (java.net.URI. (str url))]
          (str (.getScheme u) "://" (.getHost u)
               (when (pos? (.getPort u)) (str ":" (.getPort u)))
               (.getPath u))))
      (str url)))

(defn send-failure
  "The ex-info a POST to URL that failed with I/O error E becomes: the target,
   E's cause chain and the size of the request body (BODY-BYTES), so the
   failure names where, why and what was being sent. `Error writing to server`
   means the peer closed the connection while the body was uploading: a body
   past max-request-bytes is :request-too-large, which no retry of the same
   history can fix; a smaller one is :request-send-failed (a dropped
   connection, retried by the loop's transient rail). Pure."
  ([e body-bytes] (send-failure e body-bytes nil))
  ([^Exception e body-bytes url]
   (let [too-large? (> body-bytes max-request-bytes)
         size       (format "%.1f MB (%d bytes)" (/ body-bytes 1048576.0) body-bytes)
         target     (some-> url url-target)
         chain      (cause-chain e)]
     (ex-info (str (ex-message e)
                   (when target (str " sending POST " target))
                   "; request body " size
                   (when (next chain) (str "; cause: " (str/join " <- " (rest chain))))
                   (if too-large?
                     (str ", over the " (quot max-request-bytes 1048576) " MB provider limit:"
                          " retrying the same history fails the same way")
                     ", under the provider limit: the peer closed the connection mid-request"))
              (cond-> {:error/type    (if too-large? :request-too-large :request-send-failed)
                       :request-bytes body-bytes
                       :cause-chain   chain}
                target (assoc :target target))
              e))))

(defn- timeout? [e]
  (or (instance? java.net.SocketTimeoutException e)
      (instance? java.net.http.HttpTimeoutException e)))

(defn request-handler
  "Execute HTTP POST to `:url` (default Anthropic). Stores response in data.
   Every request carries `*http-timeouts*`. An I/O failure other than a
   timeout is rethrown as `send-failure`, naming the target, the cause chain
   and the body size."
  [{:keys [headers body-map stream? url]} data]
  (let [target (or url api-url)
        body   (json/write-str body-map)
        resp   (try (*http-post* target
                                 (cond-> (merge {:headers          headers
                                                 :body             body
                                                 :throw-exceptions false}
                                                *http-timeouts*)
                                   stream? (assoc :as :stream)))
                    (catch java.io.IOException e
                      (if (timeout? e)
                        (throw e)
                        (throw (send-failure e (alength (.getBytes body "UTF-8")) target)))))]
    (assoc data :response resp)))

(defn success-handler
  "Terminal success state. Response is in data, pass through."
  [_resources data]
  data)

(def ^:private max-reset-s
  "The largest reset (epoch seconds) read as a time: year 9999. A bigger
   value is malformed, and taken as no reset."
  253402300799)

(defn rate-limit-evidence
  "What a 429 RESPONSE says about itself, for the rate-limit ledger: the
   Anthropic representative claim, the model BODY-MAP named, the unified
   reset (epoch ms) and the extra-usage (overage) state. Only those four
   values are read; no header is copied whole. Total: a malformed, negative
   or out-of-range reset is no reset, and nothing here throws (it runs
   outside record-429!'s guard, in the request path). Pure."
  [response body-map]
  (or (rescue nil
        (let [headers (into {} (map (fn [[k v]] [(str/lower-case (name k)) v]) (:headers response)))
              header  (fn [suffix] (some-> (get headers (str "anthropic-ratelimit-unified-" suffix))
                                           str str/trim not-empty))
              raw     (or (header "reset") (header "7d-reset") (header "5h-reset"))
              reset-s (some-> raw parse-long)
              reset-s (when (and reset-s (<= 0 reset-s max-reset-s)) reset-s)
              overage (some-> (header "overage-status") str/lower-case)
              model   (some-> (:model body-map) str not-empty)]
          (cond-> {}
            (header "representative-claim") (assoc :claim (header "representative-claim"))
            model   (assoc :model model)
            reset-s (assoc :reset-ms (* 1000 reset-s))
            (or (header "overage-disabled-reason") (= "rejected" overage)) (assoc :extra-usage :disabled)
            (and overage (str/starts-with? overage "allowed")) (assoc :extra-usage :enabled))))
      {}))

(m/=> rate-limit-evidence
      [:=> [:cat :any :any]
       [:map
        [:claim {:optional true} :string]
        [:model {:optional true} :string]
        [:reset-ms {:optional true} :int]
        [:extra-usage {:optional true} [:enum :enabled :disabled]]]])


(defn- release-body!
  "Close RESPONSE's body when it is an open stream nobody will read."
  [response]
  (when (instance? java.io.Closeable (:body response))
    (rescue nil (.close ^java.io.Closeable (:body response)))))

(defn throttle-ms
  "How long a 429 RESPONSE's DECISION (`wait-decision`) says the vendor is
   throttled, as of NOW (epoch ms): the chosen wait, or the longer of
   Retry-After and a rejected quota's reset. Nil when neither is known. Pure."
  [decision now]
  (let [{:keys [retry-after-ms reset]} (:fail decision)]
    (or (:wait-ms decision)
        (when reset (max (long (or retry-after-ms 0)) (- (* 1000 (long reset)) (long now))))
        retry-after-ms)))

(defn retryable-handler
  "Calculate wait duration from Retry-After header or exponential backoff.
   A rejected unified quota or a wait beyond the configured cap becomes a
   terminal rate-limit failure. The abandoned response's stream body is closed.
   A 429 is noted in the rate-limit ledger under the resources' :vendor, so a
   spawn onto that subscription can back off (hive-agent.swarm.spawn-gate)."
  [{:keys [vendor body-map account-id]} {:keys [response attempt config] :as data}]
  (release-body! response)
  (let [decision (wait-decision response attempt config)]
    (when (= 429 (:status response))
      (ledger/record-429! vendor (throttle-ms decision (ledger/*now*))
                          (assoc (rate-limit-evidence response body-map) :account-id account-id)))
    (if-let [failure (:fail decision)]
      (assoc data :terminal-failure failure)
      (assoc data :wait-ms (:wait-ms decision)))))

(defn sleep-ms!
  "Default sleep implementation. Can be redef'd in tests."
  [ms]
  (Thread/sleep (long ms)))

(defn backoff-notice
  "The progress line a retry wait announces, or nil when it is not worth one:
   every wait after HTTP 429 (a rate limit is the cause of a stall, however
   short this wait; unannounced, ~10 throttled lings on one subscription
   looked like silent multi-minute hangs, an earlier bug report),
   and any other wait over five seconds. Pure."
  [{:keys [wait-ms attempt response]}]
  (let [status (:status response)]
    (cond
      (= 429 status)
      {:reason :llm/backoff :wait-ms wait-ms :status status :attempt attempt
       :rate-limited? true
       :message (str "LLM rate-limited (HTTP 429): retry " (inc attempt) "/" max-retries
                     " in " wait-ms " ms")}

      (> wait-ms 5000)
      {:reason :llm/backoff :wait-ms wait-ms :status status :attempt attempt
       :message (str "LLM backoff: " wait-ms " ms after HTTP " status)})))

(defn wait-handler
  "Announce the wait through the injected shout port when `backoff-notice`
   names one, then sleep for the calculated wait duration and increment the
   attempt counter. The injected sleep port defaults to sleep-ms!."
  [_resources {:keys [wait-ms attempt sleep-fn shout-fn response] :as data}]
  (when-let [shout (or shout-fn *backoff-shout*)]
    (when-let [notice (backoff-notice data)]
      (try (shout notice) (catch Throwable _best-effort-progress-line nil))))
  (rate-limit-wait/sleep! (= 429 (:status response)) #((or sleep-fn sleep-ms!) wait-ms))
  (assoc data :attempt (inc attempt)))

(defn- terminal-window
  "The rate-limit window evidence a terminal RESPONSE of `status` carries: {}
   unless it is a 429. When the FSM retried a short Retry-After out (the
   `retryable?` path, under the cap so no terminal-failure was ever made),
   the headers' Retry-After would otherwise be lost, and rate-limit-park
   would park the run on its 15 min default instead of the wait the provider
   asked for. Of the headers only the Retry-After is taken here: Anthropic
   sends the unified reset and representative claim on EVERY response, an
   'allowed' 429 included, so those two ride on the detail only as
   `wait-decision` put them there (a rejected unified status), never merely
   because the headers mention them. Keys the decision already named win.
   Pure."
  [status response terminal-failure]
  (if (= 429 status)
    (into {}
          (filter (comp some? val))
          (merge (select-keys (rate-limit-window response) [:retry-after-ms])
                 terminal-failure))
    (into {} (filter (comp some? val)) terminal-failure)))

(defn- terminal-account [status vendor account-id]
  (when (and (= 429 status) vendor account-id)
    {:vendor vendor :id account-id}))

(defn terminal-error-handler
  "Terminal error state. Clears OAuth cache on 401, attaches error info,
   including any terminal rate-limit evidence from the retry decision and,
   for a 429 whose retries were spent, the window its headers name
   (`rate-limit-window`, so the park still honours the provider's
   Retry-After).
   For rate-limit errors, attaches `:guidance` (see
   `hive-agent.llm.errors/rate-limit-guidance`) so callers can surface
   the 'enable extra-usage' / 'switch profile' next-steps without a
   second classification round-trip."
  [{:keys [stream? url on-401 vendor account-id]} {:keys [response terminal-failure] :as data}]
  (let [status (:status response)
        body (cond
               ;; A failed streamed response is an error document, not an
               ;; event stream: read it (bounded) so a provider 400 keeps its
               ;; body. error-body closes
               ;; the stream itself, exactly once.
               stream? (let [b (http-error/error-body (:body response))]
                         (if (str/blank? b) "<stream>" b))
               ;; clj-http.lite returns :body as String in non-stream mode;
               ;; slurp on a String opens it as a file path and throws.
               (string? (:body response)) (:body response)
               :else (rescue "" (slurp (:body response))))
        account (terminal-account status vendor account-id)
        err (cond-> (merge {:status status :body body}
                           (terminal-window status response terminal-failure))
              account (assoc :rate-limit/account account))
        err+ (if-let [g (when-not url
                          (errs/rate-limit-guidance err (rescue nil (oauth/read-credentials))))]
               (assoc err :guidance g)
               err)]
    (when (= 401 status) ((or on-401 oauth/clear-cache!)))
    (assoc data :error err+)))

;; =============================================================================
;; FSM Spec
;; =============================================================================

(def request-lifecycle-spec
  "FSM spec for HTTP request lifecycle with retry.

   Flow: start(request) → success | retryable → wait → request | error;
   retryable → error when the wait decision is terminal.
   Dispatch predicates are pure functions of response status + attempt count
   or the retryable state's terminal-failure verdict."
  {:fsm {::fsm/start
         {:handler    request-handler
          :dispatches [[::success   (fn [{:keys [response]}]
                                      (success? (:status response)))]
                       [::retryable (fn [{:keys [response attempt]}]
                                      (retryable? response attempt))]
                       [::error     (constantly true)]]}

         ::success
         {:handler    success-handler
          :dispatches [[::fsm/end (constantly true)]]}

         ::retryable
         {:handler    retryable-handler
          :dispatches [[::error (fn [{:keys [terminal-failure]}]
                                  (some? terminal-failure))]
                       [::wait  (constantly true)]]}

         ::wait
         {:handler    wait-handler
          :dispatches [[::fsm/start (constantly true)]]}

         ::error
         {:handler    terminal-error-handler
          :dispatches [[::fsm/end (constantly true)]]}}
   :opts {:max-trace 20}})

;; =============================================================================
;; Compiled FSM (singleton)
;; =============================================================================

(def compiled-fsm
  "Pre-compiled request lifecycle FSM."
  (fsm/compile request-lifecycle-spec))

;; =============================================================================
;; Public API
;; =============================================================================

(defn do-request
  "Execute HTTP request with FSM-driven retry.

   Arguments:
     headers  — HTTP headers map
     body-map — request body as Clojure map
     stream?  — boolean, whether to stream response
     opts     — optional :url, :on-401, :label, :sleep-fn, :shout-fn,
                :max-wait-ms (default 120000) and :vendor, the subscription
                vendor a 429 is recorded under in the rate-limit ledger
                (default :anthropic when no :url is given, else none)

   Returns: HTTP response map (on success)
   Throws:  ex-info on non-retryable or terminal rate-limit error

   The FSM handles:
   - Exponential backoff with jitter
   - Retry-After header honoured up to the wait cap
   - Rejected unified quota failing fast as :rate-limited
   - OAuth cache invalidation on 401
   - Max retry limit (5 attempts)
   - Injected sleep and progress shout ports for waits over five seconds"
  ([headers body-map stream?] (do-request headers body-map stream? {}))
  ([headers body-map stream? {:keys [url on-401 label sleep-fn shout-fn max-wait-ms vendor account-id]}]
   (let [vendor    (or vendor (when-not url :anthropic))
         resources (cond-> {:headers headers :body-map body-map :stream? stream?}
                     account-id (assoc :account-id account-id)
                     url (assoc :url url)
                     on-401 (assoc :on-401 on-401)
                     vendor (assoc :vendor vendor))
         result (fsm/run compiled-fsm resources
                         {:data {:attempt 0 :sleep-fn sleep-fn :shout-fn shout-fn
                                 :config {:max-wait-ms max-wait-ms}}})]
     (if-let [error (:error result)]
       (throw (ex-info (http-error/api-error-message (or label "Anthropic") (:status error) (:body error))
                       error))
       (:response result)))))
