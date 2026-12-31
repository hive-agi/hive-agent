;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.anthropic
  "Anthropic Messages API HTTP client.

   Implements ILLMProvider. Supports:
   - OAuth authentication (Max/Pro billing via ~/.claude/.credentials.json)
   - API key authentication (pay-as-you-go)
   - Prompt caching (cache_control markers on system, tools, messages)
   - Non-streaming and streaming (SSE) requests
   - Automatic format conversion to/from OpenRouter canonical format

   Pure request/response shaping (body codec, SSE parsing, tool buffering)
   lives in `hive-agent.llm.codec.anthropic-body`. This namespace owns auth
   resolution, header construction, HTTP transport, and the ILLMProvider
   record.

   Auth resolution delegates to `hive-agent.auth.oauth/resolve-auth`, which
   returns a closed `AuthType` ADT value. This module dispatches on the
   variant via `adt-case` to decide header keys and beta flags — no fragile
   `contains?`/string sniffing of header maps."
  (:require [clojure.core.async :as async]
            [clojure.string :as str]
            [hive-agent.auth.oauth :as oauth]
            [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.request-fsm :as request-fsm]
            [hive-dsl.adt :refer [adt-case]]
            [hive-agent.config :as cfg]
            [hive-agent.llm.cache :as cache]
            [hive-agent.llm.output-budget :as output-budget]
            [hive-agent.llm.reasoning :as reasoning])
  (:import [java.io BufferedReader InputStreamReader]))

(defmethod reasoning/effort-projection :anthropic
  [_wire _model level]
  (when (some? level)
    {:effort (reasoning/clamp-effort [:low :medium :high :xhigh :max] level)}))

;; =============================================================================
;; Headers — dispatch on AuthType variant
;; =============================================================================

(defn- auth->header-map
  "Convert an AuthType ADT value to the single auth header entry."
  [auth]
  (adt-case oauth/AuthType auth
    :auth/oauth   {"Authorization" (str "Bearer " (:token auth))}
    :auth/api-key {"x-api-key" (:key auth)}))

(defn- auth->betas
  "Return the beta header list, injecting oauth-beta only for OAuth auth and
   the extended-cache-ttl beta only when the policy asks for a 1h stable
   prefix — an unrequested beta is a header the API need not have honoured."
  ([auth] (auth->betas auth nil))
  ([auth policy]
   (cond-> (adt-case oauth/AuthType auth
             :auth/oauth   [codec/claude-code-beta codec/prompt-caching-beta codec/oauth-beta]
             :auth/api-key [codec/claude-code-beta codec/prompt-caching-beta])
     (cache/extended-ttl? policy) (conj cache/extended-ttl-beta))))

(defn- build-headers
  "Build HTTP headers from an AuthType ADT value. Pure — no string sniffing.
   Merges in `cfg/resolve-anthropic-fingerprint` (opt-in via config.edn)
   so operators can set User-Agent / x-app / X-Claude-Code-Session-Id
   to land in the max-plan-friendly rate-limit pool. Default (no
   masquerade configured): empty map → no behavior change.

   The 2-arity carries the cache policy, which decides whether the
   extended-cache-ttl beta rides along."
  ([auth] (build-headers auth nil))
  ([auth policy]
   (merge (auth->header-map auth)
          {"content-type"      "application/json"
           "anthropic-version" codec/anthropic-version
           "anthropic-beta"    (str/join "," (auth->betas auth policy))}
          (cfg/resolve-anthropic-fingerprint))))

;; =============================================================================
;; SSE Streaming — Reader Thread (IO-bound; codec handles per-line dispatch)
;; =============================================================================

(defn- stream-sse->channel
  "Read Anthropic SSE from InputStream, put OpenRouter-format deltas on channel."
  [input-stream ch]
  (async/thread
    (try
      (with-open [rdr (BufferedReader. (InputStreamReader. input-stream "UTF-8"))]
        (let [tool-buffers (volatile! {})]
          (loop [current-event nil]
            (when-let [line (.readLine rdr)]
              (recur (codec/process-sse-line line current-event tool-buffers ch))))))
      (catch java.io.IOException _)
      (catch Exception e
        (async/>!! ch {:error (.getMessage e)}))
      (finally
        (async/close! ch)))))

;; =============================================================================
;; ILLMProvider Implementation
;; =============================================================================

(defn- oauth-auth?
  "True when the resolved AuthType is the OAuth variant."
  [auth]
  (adt-case oauth/AuthType auth
    :auth/oauth   true
    :auth/api-key false))

(def ^:private emit-request-started!
  "Best-effort :llm/request-started emitter. No-op when the events layer
   cannot load (hive-mcp absent from the classpath); never throws."
  (let [f (delay
            (try
              (when-let [emit (requiring-resolve 'hive-agent.events.core/emit!)]
                (when-let [build (requiring-resolve
                                  'hive-agent.events.core/llm-request-started)]
                  (fn [stats] (emit (build stats)))))
              (catch Throwable _ nil)))]
    (fn [stats]
      (when-let [g @f]
        (try (g stats) (catch Throwable _ nil))))))

(defn- prepare-request
  "Common request preparation: auth → headers → body.

   The cache policy is resolved HERE, at the impure boundary: an explicit
   `:cache-policy` on the params wins, otherwise the operator's config
   (`cfg/resolve-cache-policy`) decides, otherwise the built-in default. The
   codec below it stays pure and is handed a policy it does not have to look up.

   Emits :llm/request-started with request-built stats (message count,
   cache_control block count). Fire-and-forget; never throws; no-op when
   the events layer is absent from the classpath."
  [params stream?]
  (let [auth    (oauth/resolve-auth params)
        pol     (if (contains? params :cache-policy)
                  (:cache-policy params)
                  (cfg/resolve-cache-policy))
        body    (codec/build-request-body (assoc params
                                                 :stream stream?
                                                 :cache-policy pol
                                                 :spoof-system? (oauth-auth? auth)
                                                 :reasoning (reasoning/resolve-for-wire
                                                              :anthropic (:model params) params
                                                              (cfg/resolve-reasoning))))
        headers (let [h     (build-headers auth pol)
                      extra (reasoning/anthropic-betas body)]
                  (cond-> h
                    (seq extra) (update "anthropic-beta" #(str/join "," (cons % extra)))))]
    (emit-request-started! {:agent-id     (:agent-id params)
                            :turn         (:turn params)
                            :model        (:model params)
                            :messages     (count (:messages body))
                            :cache-blocks (codec/cache-block-count body)})
    [headers body (when (oauth-auth? auth)
                    (oauth/request-quota-account-id (:profile params) (:token auth)))]))

(defn non-stream-timeouts
  "The HTTP timeouts a non-streamed request BODY needs. A non-streamed reply
   sends no byte until it is whole, so a body carrying max_tokens gets a
   read timeout that covers the generation (output-budget/read-timeout-ms),
   never below `*http-timeouts*`'s own and never past
   output-budget/read-timeout-ceiling-ms, so a hung socket is still noticed.
   A configured read timeout tighter than that scaled one (or 0) is raised
   to it, up to the ceiling; the bb turn deadline still ends a slow call first.
   A body without max_tokens keeps `*http-timeouts*`."
  [body]
  (let [t  request-fsm/*http-timeouts*
        mt (:max_tokens body)]
    (if (int? mt)
      (update t :socket-timeout #(output-budget/read-timeout-ms mt (max 0 (long (or % 0)))))
      t)))

(defrecord AnthropicProvider []
  proto/ILLMProvider

  (chat-completion [_ params]
    (let [[headers body account-id] (prepare-request params false)
          resp (binding [request-fsm/*http-timeouts* (non-stream-timeouts body)]
                 (request-fsm/do-request headers body false {:account-id account-id}))]
      (codec/parse-response (:body resp))))

  (chat-completion-stream [_ params]
    (let [[headers body account-id] (prepare-request params true)
          resp (request-fsm/do-request headers body true {:account-id account-id})
          ch   (async/chan 64)]
      (stream-sse->channel (:body resp) ch)
      ch)))

;; =============================================================================
;; Factory
;; =============================================================================

(defn make-provider
  "Create an Anthropic LLM provider instance."
  []
  (->AnthropicProvider))