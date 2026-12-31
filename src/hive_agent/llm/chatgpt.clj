;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.chatgpt
  "ChatGPT-subscription provider: the Codex Responses backend, authenticated
   with the codex CLI's OAuth login (`hive-agent.auth.chatgpt`).

   Implements ILLMProvider over the canonical (OpenRouter-format) shape. The
   backend only streams, so `chat-completion` folds the stream."
  (:require [clojure.core.async :as async]
            [clojure.string :as str]
            [hive-agent.auth.chatgpt :as auth]
            [hive-agent.auth.quota-account :as quota]
            [hive-agent.llm.codec.responses :as codec]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.request-fsm :as request-fsm]
            [taoensso.timbre :as log]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.config :as cfg]
            [hive-agent.llm.concurrency-gate :as gate]
            [hive-agent.llm.stream-fold :as stream-fold])
  (:import))

(def responses-url "https://chatgpt.com/backend-api/codex/responses")

(def client-version
  "Codex CLI version the request identity claims. Must be at least the
   minimal client version of the newest model to be reachable."
  "0.155.1")

(defn model-id
  "Bare model id: a `chatgpt:` / `chatgpt/` / `codex:` routing prefix removed."
  [model]
  (str/replace (str model) #"^(chatgpt|codex)[:/]" ""))

(defn headers
  "Request headers for ACCESS ({:token :account-id}) in turn TURN-ID."
  [{:keys [token account-id]} turn-id lite?]
  (cond-> {"Authorization"       (str "Bearer " token)
           "content-type"        "application/json"
           "accept"              "text/event-stream"
           "Originator"          "codex_cli_rs"
           "User-Agent"          (str "codex_cli_rs/" client-version)
           "Session-ID"          turn-id
           "Thread-ID"           turn-id
           "x-client-request-id" turn-id}
    account-id (assoc "ChatGPT-Account-ID" account-id)
    lite?      (assoc "x-openai-internal-codex-responses-lite" "true")))

;; =============================================================================
;; Stream deadlines
;; =============================================================================

(def ^:dynamic *stream-deadlines*
  "How long one ChatGPT SSE fold waits for evidence of PROGRESS, in ms.

   A socket read timeout bounds one read, not the fold: a body that keeps
   delivering bytes no longer trips it. an earlier bug report
   (2026-11-17 ~14:05Z) is exactly that shape. Lings on gpt-6.1-sol stopped
   completing turns -- ip02-obituary-r4-review sat 304 s after turn 67 with no
   turn and no error, and a resume of the same run finished zero turns in
   300 s, while kimi and venice lings ran normally. A proxy (or an idle Codex
   backend) holds the connection open with SSE comments like `: ping`; every
   read succeeds, no terminal event ever arrives, and the old loop never ended.

   :idle-ms -- how long to wait for a PARSED event. Byte-level keepalives do
               not count: they are what a dead turn looks like, not progress.
               Default 180000, the same value as the LLM read timeout, so the
               socket-timeout case (a body that goes completely silent) is
               unchanged and this only adds coverage.
   :max-ms  -- ceiling on the whole stream, so a backend dribbling one event
               every :idle-ms forever still ends. Default 900000. nil disables.

   HIVE_AGENT_CHATGPT_STREAM_IDLE_MS / HIVE_AGENT_CHATGPT_STREAM_MAX_MS
   override the defaults; 0 disables that deadline."
  (let [env-ms (fn [k default]
                 (if-let [n (some-> (System/getenv k) str .trim parse-long)]
                   (when (pos? n) n)
                   default))]
    {:idle-ms (env-ms "HIVE_AGENT_CHATGPT_STREAM_IDLE_MS" 180000)
     :max-ms  (env-ms "HIVE_AGENT_CHATGPT_STREAM_MAX_MS" 900000)}))

(defn stall
  "The deadline the fold has missed as of NOW (epoch ms), or nil while it is
   still inside them. STARTED is when the fold began; LAST-EVENT is the epoch ms
   of the last PARSED event (nil before the first one). Pure. See
   `hive-agent.llm.stream-fold/stall`."
  [deadlines started last-event now]
  (stream-fold/stall {:provider :chatgpt :deadlines deadlines
                      :started started :last-event last-event :now now}))

(defn failure-delta
  "The terminal delta that reports why a stream ended without completing. It
   carries `:error-detail` so `chat-completion` can throw an ex-info the retry
   policy reads: a stalled or cut stream is a FAILED turn worth retrying, never
   a short answer to accept. Pure. See
   `hive-agent.llm.stream-fold/failure-delta`."
  [detail message]
  (stream-fold/failure-delta :chatgpt detail message))

(defn put-terminal!
  "Put the terminal DELTA on CH, waiting at most `stream-fold/terminal-put-ms`.
   Returns true when it landed."
  [ch delta]
  (stream-fold/put-terminal! ch delta))



(defn- stream->channel
  "Fold the SSE body through the codec, putting canonical deltas on CH.
   RELEASE (the concurrency-gate slot this call holds) runs once the stream
   ends, however it ends — a capped call holds its slot until the stream ends.

   The fold itself is `stream-fold/stream->channel`. ChatGPT's share of it is
   the codec, the deadlines, and that an EOF without a terminal event is a cut
   connection, not an answer: the old fold accepted the partial text."
  [input-stream ch release]
  (stream-fold/stream->channel
   input-stream ch
   {:provider        :chatgpt
    :parse           codec/parse-data-line
    :known?          codec/known-event?
    :step            codec/step
    :initial-state   codec/initial-state
    :deadlines       *stream-deadlines*
    :eof-fails?      true
    :on-finish       release
    :default-message "stream ended without a terminal event"}))

(defn- force-refresh!
  "Force-refresh the codex login's token. A failed refresh is logged (class
   and error key only, never the message) and does not throw: the retry that
   follows then fails with the login's own 401."
  []
  (try (auth/refresh! (auth/auth-file) true)
       (catch Exception e
         (log/warn {:event :chatgpt/refresh-failed
                    :exception (.getName (class e))
                    :error (:error (ex-data e))})
         nil)))

(defn- request!
  "One Responses request with ACCESS ({:token :account-id}), through the
   request FSM. Returns the HTTP response; throws the FSM's ex-info. A 429 is
   recorded against the :openai subscription in the rate-limit ledger.

   The read timeout is clamped to the stream's idle deadline: a body that goes
   completely silent must fail at the same bound as one that talks but says
   nothing, instead of waiting out the generic read timeout."
  [access model turn-id body on-401]
  (let [idle    (:idle-ms *stream-deadlines*)
        current (:socket-timeout request-fsm/*http-timeouts*)
        ;; Only ever TIGHTEN a finite timeout: an operator who asked for an
        ;; unbounded read keeps it, and one who set a shorter read keeps theirs.
        read    (if (and idle current (pos? current)) (min idle current) current)]
    (binding [request-fsm/*http-timeouts*
              (assoc request-fsm/*http-timeouts* :socket-timeout read)]
      (request-fsm/do-request
       (headers access turn-id (codec/lite? model)) body true
       {:url    responses-url
        :label  "ChatGPT"
        :vendor :openai
        :account-id (quota/chatgpt-id (:token access) (:account-id access))
        :on-401 on-401}))))

(defn- open-stream
  "[channel-of-deltas model] for PARAMS. A 401 runs ON-401 and the request is
   sent once more with a fresh (ACCESS-FN); any other failure, or a second
   401, throws. With a concurrency cap configured
   (hive-agent.llm.concurrency-gate) the call first takes a subscription
   slot, held until its stream ends."
  ([params] (open-stream params auth/access! force-refresh!))
  ([params access-fn on-401]
   (let [model   (model-id (:model params))
         turn-id (str (random-uuid))
         body    (codec/build-body (assoc params :model model
                                          :reasoning (reasoning/resolve-for-wire
                                                      :responses model params (cfg/resolve-reasoning)))
                                   {:cache-key (some-> (:agent-id params) str)})
         cap     (gate/resolve-chatgpt-cap)
         release (gate/acquire! (gate/gate ::subscription cap) cap "ChatGPT"
                                request-fsm/*backoff-shout*)
         resp    (try
                   (try
                     (request! (access-fn) model turn-id body on-401)
                     (catch clojure.lang.ExceptionInfo e
                       (if (= 401 (:status (ex-data e)))
                         (request! (access-fn) model turn-id body on-401)
                         (throw e))))
                   (catch Throwable t
                     (release)
                     (throw t)))
         ch      (async/chan 64)]
     (stream->channel (:body resp) ch release)
     [ch model])))

(defn- open-stream-for
  "open-stream with the credential seam PROVIDER carries: `:access-fn`
   (-> {:token :account-id}) and `:on-401`, defaulting to the codex CLI login.
   A test injects them so it never reads or refreshes the operator's
   ~/.codex/auth.json."
  [provider params]
  (open-stream params
               (or (:access-fn provider) auth/access!)
               (or (:on-401 provider) force-refresh!)))

(defrecord ChatGPTProvider []
  proto/ILLMProvider
  (chat-completion [this params]
    (let [[ch model] (open-stream-for this params)
          deltas     (loop [acc []]
                       (if-let [d (async/<!! ch)] (recur (conj acc d)) acc))
          out        (codec/accumulate deltas model)]
      ;; The stream's own failure detail, when it aborted. A codec `:error`
      ;; delta (response.failed, a model refusal) carries none, so those keep
      ;; classifying by status and message exactly as before.
      (when-let [e (:error out)]
        (let [detail (some :error-detail (filter :error-detail deltas))]
          (throw (ex-info (str "ChatGPT API error: " e)
                          (cond-> (merge {:error :chatgpt/stream-failed} detail)
                            (nil? (:error/type detail))
                            (assoc :error/type :chatgpt/stream-failed)
                            true (assoc :message e :body nil))))))
      (cond-> (dissoc out :finish_reason :error)
        (empty? (:tool_calls out)) (dissoc :tool_calls))))

  (chat-completion-stream [this params]
    (first (open-stream-for this params))))

(defn make-provider
  "A ChatGPT provider. OPTS may carry :access-fn and :on-401, the credential
   seam; omitted, the codex CLI login is used."
  ([] (->ChatGPTProvider))
  ([opts] (merge (->ChatGPTProvider) (select-keys opts [:access-fn :on-401]))))
