;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.bedrock
  "AWS Bedrock Runtime LLM provider.

   Implements ILLMProvider for Bedrock-hosted models. Bedrock differs from
   other providers in two important ways:

   1. Auth is AWS Signature Version 4 (SigV4), not Bearer / API-key headers.
      Every request must be signed with a per-request HMAC-SHA256 chain
      derived from the caller's secret key.

   2. There are two body shapes on Bedrock Runtime:
      - Claude-on-Bedrock uses the InvokeModel endpoint with the native
        Anthropic Messages body (reusing `hive-agent.llm.codec.anthropic-body`)
        minus the :model field, plus :anthropic_version \"bedrock-2023-05-31\".
      - Other families (Llama, Mistral, Nova, Titan, …) use the unified
        Converse API with a custom shape:
        {:messages [{:role :content [{:text}|{:toolUse}|{:toolResult}]}]
         :system [{:text}]
         :inferenceConfig {:maxTokens :temperature :topP :stopSequences}
         :toolConfig {:tools [{:toolSpec {:name :description :inputSchema {:json}}}]}}

   Streaming is NOT implemented — Bedrock uses a custom binary
   `application/vnd.amazon.eventstream` framing that is distinct from
   SSE and requires its own parser. `chat-completion-stream` throws.

   This provider is intentionally standalone: it is not registered with
   the `hive-agent.llm.router` dispatcher. Wiring is a follow-up task."
  (:require [malli.core :as m]
            [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.schema :as schema])
  (:import [java.net URLEncoder]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.time ZoneOffset ZonedDateTime]
           [java.time.format DateTimeFormatter]
           [javax.crypto Mac]
           [javax.crypto.spec SecretKeySpec]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private bedrock-service "bedrock")
(def ^:private bedrock-anthropic-version "bedrock-2023-05-31")

(def ^:private ^DateTimeFormatter amz-date-fmt
  (DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss'Z'"))

(def ^:private ^DateTimeFormatter date-stamp-fmt
  (DateTimeFormatter/ofPattern "yyyyMMdd"))

;; =============================================================================
;; Crypto primitives (SigV4 building blocks)
;; =============================================================================

(defn- bytes->hex ^String [^bytes ba]
  (let [sb (StringBuilder. (* 2 (alength ba)))]
    (doseq [b ba]
      (.append sb (format "%02x" (bit-and (long b) 0xff))))
    (str sb)))

(defn- sha256-bytes ^bytes [^String s]
  (.digest (MessageDigest/getInstance "SHA-256")
           (.getBytes s StandardCharsets/UTF_8)))

(defn- sha256-hex ^String [^String s]
  (bytes->hex (sha256-bytes s)))

(defn- hmac-sha256 ^bytes [^bytes key-bytes ^String data]
  (let [mac (Mac/getInstance "HmacSHA256")]
    (.init mac (SecretKeySpec. key-bytes "HmacSHA256"))
    (.doFinal mac (.getBytes data StandardCharsets/UTF_8))))

(defn- derive-signing-key
  "SigV4 four-step key derivation:
     kDate    = HMAC(\"AWS4\" + kSecret, Date)
     kRegion  = HMAC(kDate, Region)
     kService = HMAC(kRegion, Service)
     kSigning = HMAC(kService, \"aws4_request\")"
  ^bytes [^String secret-key ^String date-stamp ^String region ^String service]
  (-> (hmac-sha256 (.getBytes (str "AWS4" secret-key) StandardCharsets/UTF_8)
                   date-stamp)
      (hmac-sha256 region)
      (hmac-sha256 service)
      (hmac-sha256 "aws4_request")))

;; =============================================================================
;; URI / header canonicalization
;; =============================================================================

(defn- uri-encode-segment
  "URL-encode a single path segment per AWS canonical URI rules.
   Alphanumerics and -_.~ are unreserved; everything else is percent-encoded.
   Note: AWS forbids `+` for spaces and requires `~` / `*` treatment fixups."
  ^String [^String segment]
  (-> (URLEncoder/encode segment "UTF-8")
      (str/replace "+" "%20")
      (str/replace "*" "%2A")
      (str/replace "%7E" "~")))

(defn- uri-encode-path
  "Encode a full path, preserving `/` separators. Bedrock model IDs contain
   colons (e.g. `anthropic.claude-3-5-sonnet-20240620-v1:0`) which MUST be
   encoded in the canonical URI — otherwise the signature will not match."
  ^String [^String path]
  (->> (str/split path #"/" -1)
       (map uri-encode-segment)
       (str/join "/")))

(defn- canonical-headers
  "Return {:canonical <joined-string> :signed <semi-joined-lower-names>}.
   Headers are lowercased, trimmed, and sorted alphabetically by name."
  [headers]
  (let [lower (into (sorted-map)
                    (map (fn [[k v]] [(str/lower-case (name k)) (str/trim (str v))]))
                    headers)]
    {:canonical (apply str (map (fn [[k v]] (str k ":" v "\n")) lower))
     :signed    (str/join ";" (keys lower))}))

(defn- canonical-request
  "Build the SigV4 canonical request string. Returns [canonical signed-headers].
   Query string is always empty for Bedrock POST bodies."
  [^String method ^String canonical-uri headers ^String payload-hash]
  (let [{:keys [canonical signed]} (canonical-headers headers)
        canon (str method "\n"
                   canonical-uri "\n"
                   "" "\n"            ; empty canonical query string
                   canonical "\n"
                   signed "\n"
                   payload-hash)]
    [canon signed]))

;; =============================================================================
;; Request signing
;; =============================================================================

(defn- sign-request
  "Sign a Bedrock Runtime request and return the headers map including
   Authorization + X-Amz-Date (+ X-Amz-Security-Token when using STS creds).

   Pure — accepts an explicit `now` (ZonedDateTime at UTC) for test fixtures;
   defaults to `ZonedDateTime/now` when absent."
  [{:keys [region access-key secret-key session-token
           method canonical-uri payload host now]}]
  (let [now          (or now (ZonedDateTime/now ZoneOffset/UTC))
        amz-date     (.format now amz-date-fmt)
        date-stamp   (.format now date-stamp-fmt)
        payload-hash (sha256-hex (or payload ""))
        base-headers (cond-> {"host"         host
                              "x-amz-date"   amz-date
                              "content-type" "application/json"}
                       session-token (assoc "x-amz-security-token" session-token))
        [canon signed-headers] (canonical-request method canonical-uri
                                                  base-headers payload-hash)
        canon-hash   (sha256-hex canon)
        scope        (str date-stamp "/" region "/" bedrock-service "/aws4_request")
        sts          (str "AWS4-HMAC-SHA256" "\n"
                          amz-date "\n"
                          scope "\n"
                          canon-hash)
        signing-key  (derive-signing-key secret-key date-stamp region bedrock-service)
        signature    (bytes->hex (hmac-sha256 signing-key sts))
        auth         (str "AWS4-HMAC-SHA256 "
                          "Credential=" access-key "/" scope ", "
                          "SignedHeaders=" signed-headers ", "
                          "Signature=" signature)]
    (assoc base-headers "authorization" auth)))

;; =============================================================================
;; Body builders
;; =============================================================================

(defn- claude-model?
  "Does this Bedrock model id refer to an Anthropic Claude model?"
  [^String model]
  (or (str/includes? model "anthropic.claude")
      (str/includes? model "claude")))

(defn- build-claude-invoke-body
  "Build body for Claude-on-Bedrock InvokeModel.
   Reuses the anthropic codec, drops :model (Bedrock puts model in URL),
   and stamps the mandatory :anthropic_version.

   Prompt caching is disabled by default because Bedrock's Anthropic
   passthrough does not always accept cache_control markers — safe default."
  [params]
  (-> (codec/build-request-body (assoc params :enable-cache false))
      (dissoc :model)
      (assoc :anthropic_version bedrock-anthropic-version)))

(defn- content->converse-blocks
  "Convert an OpenRouter content value to Bedrock Converse content blocks."
  [content]
  (cond
    (nil? content)    [{:text ""}]
    (string? content) [{:text content}]
    (sequential? content)
    (mapv (fn [b]
            (cond
              (string? b)                 {:text b}
              (= "text" (:type b))        {:text (:text b)}
              :else                       {:text (json/write-str b)}))
          content)
    :else [{:text (str content)}]))

(defn- message->converse
  "Translate one OpenRouter message to Converse shape."
  [{:keys [role content tool_call_id tool_calls]}]
  (case role
    "assistant"
    {:role "assistant"
     :content (cond-> (content->converse-blocks content)
                (seq tool_calls)
                (into (mapv (fn [tc]
                              {:toolUse {:toolUseId (:id tc)
                                         :name      (get-in tc [:function :name])
                                         :input     (try
                                                      (json/read-str
                                                       (get-in tc [:function :arguments] "{}")
                                                       :key-fn keyword)
                                                      (catch Exception _ {}))}})
                            tool_calls)))}

    "tool"
    {:role "user"
     :content [{:toolResult {:toolUseId tool_call_id
                             :content   (content->converse-blocks content)}}]}

    ;; default: user or unknown
    {:role "user"
     :content (content->converse-blocks content)}))

(defn- build-converse-body
  "Build Bedrock Converse API body for non-Claude models."
  [{:keys [messages tools max_tokens temperature top_p stop]}]
  (let [system-parts  (filter #(= "system" (msg/role %)) messages)
        non-system    (remove #(= "system" (msg/role %)) messages)
        system-blocks (when (seq system-parts)
                        (mapv (fn [m] {:text (msg/text-of (msg/content m))}) system-parts))
        conv-msgs     (mapv message->converse non-system)
        inference     (cond-> {}
                        max_tokens  (assoc :maxTokens max_tokens)
                        temperature (assoc :temperature temperature)
                        top_p       (assoc :topP top_p)
                        stop        (assoc :stopSequences
                                           (if (sequential? stop) (vec stop) [stop])))
        tool-specs    (when (seq tools)
                        (mapv (fn [{:keys [function]}]
                                {:toolSpec {:name        (:name function)
                                            :description (:description function)
                                            :inputSchema {:json (:parameters function)}}})
                              tools))]
    (cond-> {:messages conv-msgs}
      system-blocks   (assoc :system system-blocks)
      (seq inference) (assoc :inferenceConfig inference)
      tool-specs      (assoc :toolConfig {:tools tool-specs}))))

(defn- dispatch-body-builder
  "Select the right body shape for the given Bedrock model.

   Normalizes tool pairs HERE rather than in each builder, so both families
   inherit the invariant. The Claude branch normalizes again inside the shared
   anthropic codec; normalize is idempotent, so that is a no-op."
  [params]
  (let [params (update params :messages mi/normalize)]
    (if (claude-model? (:model params))
      {:endpoint "invoke"   :body (build-claude-invoke-body params)}
      {:endpoint "converse" :body (build-converse-body params)})))

;; =============================================================================
;; Response parsers
;; =============================================================================

(defn- converse-stop-reason->finish
  [reason]
  (case reason
    "end_turn"    "stop"
    "tool_use"    "tool_calls"
    "max_tokens"  "length"
    "stop_sequence" "stop"
    reason))

(defn- parse-converse-response
  "Normalize a Bedrock Converse response body to OpenRouter format."
  [body-str model]
  (let [resp       (json/read-str body-str :key-fn keyword)
        msg        (get-in resp [:output :message])
        blocks     (:content msg)
        text       (->> blocks (keep :text) (str/join ""))
        tool-calls (->> blocks
                        (keep (fn [b]
                                (when-let [tu (:toolUse b)]
                                  {:id   (:toolUseId tu)
                                   :type "function"
                                   :function {:name      (:name tu)
                                              :arguments (json/write-str
                                                          (:input tu))}})))
                        vec)
        usage      (:usage resp)]
    (cond-> {:role    "assistant"
             :content (or text "")
             :model   model}
      (seq tool-calls) (assoc :tool_calls tool-calls)
      usage            (assoc :usage
                              {:prompt_tokens     (:inputTokens usage)
                               :completion_tokens (:outputTokens usage)
                               :total_tokens      (:totalTokens usage)})
      (:stopReason resp)
      (assoc :finish_reason (converse-stop-reason->finish (:stopReason resp))))))

;; =============================================================================
;; Credentials resolution
;; =============================================================================

(defn- env [^String k] (System/getenv k))

(defn- resolve-credentials
  "Fill in missing credential fields from AWS environment variables."
  [opts]
  {:region        (or (:region opts)
                      (env "AWS_REGION")
                      (env "AWS_DEFAULT_REGION"))
   :access-key    (or (:access-key opts) (env "AWS_ACCESS_KEY_ID"))
   :secret-key    (or (:secret-key opts) (env "AWS_SECRET_ACCESS_KEY"))
   :session-token (or (:session-token opts) (env "AWS_SESSION_TOKEN"))})

(defn- ensure-creds!
  [{:keys [region access-key secret-key] :as creds}]
  (when (or (str/blank? region)
            (str/blank? access-key)
            (str/blank? secret-key))
    (throw (ex-info "Bedrock credentials incomplete"
                    {:has-region?     (boolean (seq region))
                     :has-access-key? (boolean (seq access-key))
                     :has-secret-key? (boolean (seq secret-key))})))
  creds)

;; =============================================================================
;; HTTP invocation
;; =============================================================================

(defn- do-invoke
  "Sign and POST a Bedrock Runtime request. Returns the clj-http response map."
  [creds model body-str endpoint]
  (let [host          (str "bedrock-runtime." (:region creds) ".amazonaws.com")
        raw-path      (str "/model/" model "/" endpoint)
        canonical-uri (uri-encode-path raw-path)
        url           (str "https://" host canonical-uri)
        headers       (sign-request (assoc creds
                                           :method "POST"
                                           :canonical-uri canonical-uri
                                           :payload body-str
                                           :host host))]
    (http/post url {:headers         headers
                    :body            body-str
                    :throw-exceptions false})))

;; =============================================================================
;; ILLMProvider record
;; =============================================================================

(defrecord BedrockProvider [region access-key secret-key session-token]
  proto/ILLMProvider

  (chat-completion [this params]
    (let [creds   (ensure-creds! (select-keys this [:region :access-key
                                                    :secret-key :session-token]))
          model   (:model params)
          {:keys [endpoint body]} (dispatch-body-builder params)
          body-str (json/write-str body)
          resp     (do-invoke creds model body-str endpoint)]
      (when-not (<= 200 (long (:status resp)) 299)
        (throw (ex-info "Bedrock request failed"
                        {:status (:status resp)
                         :body   (:body resp)
                         :model  model
                         :endpoint endpoint})))
      (if (= "invoke" endpoint)
        (assoc (codec/parse-response (:body resp)) :model model)
        (parse-converse-response (:body resp) model))))

  (chat-completion-stream [_ _params]
    (throw (ex-info "Bedrock streaming not yet implemented"
                    {:reason "application/vnd.amazon.eventstream parser missing"
                     :tracking "follow-up after non-streaming lands"}))))

;; =============================================================================
;; Factory
;; =============================================================================

(defn make-provider
  "Create a Bedrock LLM provider.

   `opts` keys (all optional — each falls back to an AWS env var):
     :region         (AWS_REGION / AWS_DEFAULT_REGION)
     :access-key     (AWS_ACCESS_KEY_ID)
     :secret-key     (AWS_SECRET_ACCESS_KEY)
     :session-token  (AWS_SESSION_TOKEN — STS / role assumption only)

   Credentials are captured once at construction time. A missing region
   or key will only surface on the first request (via `ensure-creds!`),
   so unit tests can build a provider in environments that lack AWS
   configuration without immediate failure."
  ([] (make-provider {}))
  ([opts]
   (map->BedrockProvider (resolve-credentials opts))))

;; =============================================================================
;; Contracts — the construction boundary
;; =============================================================================

;; Same shape as vertex: construction captures credentials and never validates
;; them, so a missing region surfaces at `ensure-creds!` on the first request.
(m/=> make-provider
      [:function
       [:=> [:cat] [:fn #(satisfies? proto/ILLMProvider %)]]
       [:=> [:cat [:maybe :map]] [:fn #(satisfies? proto/ILLMProvider %)]]])

(m/=> dispatch-body-builder
      [:=> [:cat [:and schema/BuilderParams [:map [:model :string]]]]
       [:multi {:dispatch :endpoint}
        ["invoke"   [:map [:endpoint [:= "invoke"]]   [:body schema/AnthropicPassthroughBody]]]
        ["converse" [:map [:endpoint [:= "converse"]] [:body schema/ConverseBody]]]]])
