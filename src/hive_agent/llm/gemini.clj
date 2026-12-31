;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.gemini
  "Gemini provider: Google Code Assist `v1internal` backend, authenticated
   with Gemini CLI's OAuth login (`hive-agent.auth.gemini`).

   Implements `ILLMProvider` over the canonical (OpenRouter-format) shape.

   Two ways to be credentialed, checked per call, never both:
     1. a Gemini CLI login (`~/.gemini/oauth_creds.json`, or an injected
        `:access-fn` / `:llm-cred` OAuth token) — the Code Assist backend;
     2. `GEMINI_API_KEY` / `GOOGLE_API_KEY` / the hive secret
        `:gemini-api-key` — the OpenAI-compatible shim
        (`:gemini-openai-shim`), exactly as Google's own OpenAI endpoint and
        ECA's `google.clj` (`:api-fn (constantly :openai-chat)`) do.

   The login always wins: it is the subscription Gemini was named for. Only
   with no login at all is the key used, so a stray `GEMINI_API_KEY` in the
   environment cannot silently move an OAuth run onto paid API billing."
  (:require [clojure.core.async :as async]
            [clojure.string :as str]
            [hive-agent.auth.gemini :as auth]
            [hive-agent.llm.codec.gemini :as codec]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.llm.request-fsm :as request-fsm]
            [hive-agent.provider.vendors :as vendors]
            [taoensso.timbre :as log]
            [hive-agent.llm.stream-fold :as stream-fold])
  (:import))

(defn model-prefixes
  "Routing prefixes a Gemini model id may arrive wearing; none is part of the id."
  []
  (vendors/model-prefixes vendors/seed-table :google))

(def default-model
  "The Gemini model a request naming none gets: the vendor table's :google
   OAuth default."
  (get-in vendors/seed-table [:google :routes :substrate/oauth-direct :default-model]))

(defn model-id
  "The bare Gemini model id for MODEL: every leading `model-prefixes` entry
   stripped, `default-model` when nil or blank. Idempotent."
  [model]
  (let [s (vendors/strip-prefixes (model-prefixes) (str (or model default-model)))]
    (if (str/blank? s) default-model s)))

(defn endpoint-url
  "Code Assist `v1internal` URL for BASE-ENDPOINT and STREAM?."
  [base-endpoint stream?]
  (let [base (str/replace (or base-endpoint auth/default-endpoint) #"/+$" "")]
    (str base (if stream? ":streamGenerateContent?alt=sse" ":generateContent"))))

;; =============================================================================
;; Credential resolution — the login, else an API key
;; =============================================================================

(def api-key-envs
  "Environment variables that may supply a Gemini API key, in precedence order.
   GOOGLE_API_KEY is the spelling ECA and `google.clj` use."
  ["GEMINI_API_KEY" "GOOGLE_API_KEY"])

(def ^:dynamic *env*
  "Environment seam: (fn [env-var] -> string-or-nil)."
  (fn [k] (System/getenv k)))

(def ^:dynamic *stored-secret*
  "Host secret-store seam: (fn [secret-key] -> string-or-nil, nil off-host)."
  (fn [k]
    (try (when-let [g (requiring-resolve 'hive-agent.llm.provider.collect/stored-secret)]
           (g k))
         (catch Throwable _ nil))))

(defn- present [v] (when-not (str/blank? v) v))

(defn api-key
  "The API key this request would bill, or nil: PARAMS' own :api-key, then
   `GEMINI_API_KEY`, then `GOOGLE_API_KEY`, then the hive secret
   `:gemini-api-key`. Blank counts as absent; never throws."
  [params]
  (or (present (:api-key params))
      (some (comp present *env*) api-key-envs)
      (present (*stored-secret* :gemini-api-key))))

(defn- port
  "PROVIDER's port K, or DEFAULT when the provider carries none."
  [provider k default]
  (or (get provider k) default))

(defn- login-present?
  "True when PROVIDER's credential store holds a Gemini CLI login carrying a
   token. An unreadable credentials file counts as absent, so the caller
   falls through to a key."
  [provider]
  (boolean (try ((port provider :read-auth auth/read-auth)
                 (:file ((port provider :location auth/location))))
                (catch Throwable _ nil))))

(defn credential-mode
  "How this request is credentialed: `:oauth`, `:api-key` or `:none`.

   An injected credential pins `:oauth` — the provider's own `:access-fn`, or
   an OAuth token in `:llm-cred`. Otherwise the login file decides and only
   its absence lets an API key count, so a stray key in the environment never
   moves a signed-in run onto paid API billing."
  [provider params]
  (cond
    (or (:access-fn provider) (present (:token (:llm-cred params)))) :oauth
    (login-present? provider)                                         :oauth
    (some? (api-key params))                                          :api-key
    :else                                                             :none))

(defn headers
  "Request headers for ACCESS ({:token}) and STREAM?."
  [{:keys [token]} stream?]
  {"Authorization" (str "Bearer " token)
   "content-type"  "application/json"
   "accept"        (if stream? "text/event-stream" "application/json")})

(def ^:dynamic *stream-deadlines*
  "Idle and total stream deadlines in ms for Gemini SSE folds."
  (let [env-ms (fn [k default]
                 (if-let [n (some-> (System/getenv k) str .trim parse-long)]
                   (when (pos? n) n)
                   default))]
    {:idle-ms (env-ms "HIVE_AGENT_GEMINI_STREAM_IDLE_MS" 180000)
     :max-ms  (env-ms "HIVE_AGENT_GEMINI_STREAM_MAX_MS" 900000)}))

(defn- stream->channel
  "Fold the SSE body through the codec, putting canonical deltas on CH.

   The fold itself is `stream-fold/stream->channel`. Gemini's share of it is
   the codec, the deadlines, and that an EOF with no terminal event is NOT a
   failed turn: the Code Assist stream can end after its last event, and a
   stream that got its deltas is an answer, not an abort."
  [input-stream ch]
  (stream-fold/stream->channel
   input-stream ch
   {:provider      :gemini
    :parse         codec/parse-data-line
    :known?        codec/known-event?
    :step          codec/step
    :initial-state codec/initial-state
    :deadlines     *stream-deadlines*
    :eof-fails?    false
    :default-message "stream ended unexpectedly"}))



(defn- force-refresh! []
  (try (auth/refresh! (auth/location) true)
       (catch Exception e
         (log/warn {:event :gemini/refresh-failed
                    :exception (.getName (class e))
                    :error (:error (ex-data e))})
         nil)))

(defn- request! [send access body stream? on-401]
  (send
   (headers access stream?)
   body
   stream?
   {:url    (endpoint-url (:endpoint access) stream?)
    :label  "Gemini"
    :vendor :google
    :on-401 on-401}))

(defn- send-with-refresh! [provider params stream?]
  (let [llm-cred  (:llm-cred params)
        access-fn (or (:access-fn provider)
                      (when (present (:token llm-cred))
                        (constantly (cond-> {:token (:token llm-cred)
                                             :endpoint auth/default-endpoint}
                                      (:project-id llm-cred)
                                      (assoc :project-id (:project-id llm-cred)))))
                      (port provider :access auth/access!))
        on-401    (port provider :on-401 force-refresh!)
        send      (port provider :request request-fsm/do-request)
        model     (model-id (:model params))
        thinking  (codec/thinking-config model (:effort params))
        _         (when (and (:effort params) (nil? thinking))
                    (reasoning/note-ignored-effort :gemini model (:effort params)))
        call      (fn []
                    (let [access (access-fn)
                          body   (codec/build-body (assoc params
                                                          :model model
                                                          :thinking-config thinking)
                                                   access)]
                      [(request! send access body stream? on-401) model]))]
    (try
      (call)
      (catch clojure.lang.ExceptionInfo e
        (if (= 401 (:status (ex-data e)))
          (call)
          (throw e))))))

(defn- no-credential!
  "The explicit failure of a Gemini request with neither a login nor a key."
  []
  (throw (ex-info (str "No Gemini credential. Run `gemini` to sign in (which writes "
                       "~/.gemini/oauth_creds.json), or set GEMINI_API_KEY "
                       "(GOOGLE_API_KEY also works) / the hive secret :gemini-api-key.")
                  {:error    :gemini/no-credential
                   :login    "~/.gemini/oauth_creds.json"
                   :env      api-key-envs
                   :secret   :gemini-api-key
                   :fix      "sign in with the Gemini CLI, or set GEMINI_API_KEY or GOOGLE_API_KEY"})))

(defn- shim-params
  "PARAMS rewritten for the OpenAI-compatible shim: the bare model id, the
   shim provider, and the resolved key passed explicitly so `GEMINI_API_KEY`
   and `GOOGLE_API_KEY` share the one precedence order."
  [params]
  (cond-> (-> params
              (assoc :provider  :gemini-openai-shim
                     :model     (model-id (:model params))
                     :auth-mode :api-key)
              (dissoc :llm-cred))
    (api-key params) (assoc :api-key (api-key params))))

;; request   : (fn [headers body stream? opts] response) — the Code Assist transport
;; complete / stream : (fn [params] ...)                — the OpenAI-compatible shim
;; location  : (fn [] location-map)                     — auth/location
;; read-auth : (fn [file] credentials-or-nil)           — auth/read-auth
;; access    : (fn [] {:token :project-id :endpoint})   — auth/access!
;; on-401    : (fn [] ...)                              — forced credential refresh
;; :access-fn, when present, replaces `access` and pins the OAuth rail.
(defrecord GeminiProvider [request complete stream location read-auth access on-401]
  proto/ILLMProvider
  (chat-completion [this params]
    (case (credential-mode this params)
      :api-key ((port this :complete openrouter/chat-completion) (shim-params params))
      :none    (no-credential!)
      (let [[resp model] (send-with-refresh! this params false)
            body-str     (if (instance? java.io.InputStream (:body resp))
                           (slurp (:body resp))
                           (:body resp))]
        (codec/parse-response body-str model))))

  (chat-completion-stream [this params]
    (case (credential-mode this params)
      :api-key ((port this :stream openrouter/chat-completion-stream) (shim-params params))
      :none    (no-credential!)
      (let [[resp _] (send-with-refresh! this params true)
            ch       (async/chan 64)]
        (stream->channel (:body resp) ch)
        ch))))

(defn make-provider
  "The Gemini provider over the real transport, shim and credential store.
   OVERRIDES replaces any port by key (see GeminiProvider) and may carry
   :access-fn (0-arg fn -> {:token :project-id :endpoint}), which pins the
   OAuth rail. The defaults are vars, so they resolve at call time."
  ([] (make-provider {}))
  ([overrides]
   (merge (map->GeminiProvider
           {:request   #'request-fsm/do-request
            :complete  #'openrouter/chat-completion
            :stream    #'openrouter/chat-completion-stream
            :location  #'auth/location
            :read-auth #'auth/read-auth
            :access    #'auth/access!})
          (select-keys overrides [:request :complete :stream :location :read-auth
                                  :access :on-401 :access-fn]))))

