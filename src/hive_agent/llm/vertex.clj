;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.vertex
  "Google Vertex AI provider.

   Authenticates via GCP service-account JWT exchange (RFC 7523):
   - Read SA JSON (client_email + private_key PEM)
   - Mint JWT, sign RS256, exchange at oauth2.googleapis.com/token
   - Cache the access token until a minute before expiry

   Dispatches request body shape by model family:
   - claude*  → reuse `hive-agent.llm.codec.anthropic-body` (Claude-on-Vertex)
   - gemini*  → native Gemini `{contents, tools, systemInstruction}` body
   - llama*/mistral* → OpenAI-compat shim under `/openapi/chat/completions`

   Endpoint shape:
     https://{region}-aiplatform.googleapis.com/v1/projects/{project}
       /locations/{region}/publishers/{pub}/models/{model}:generateContent

   NOT wired into LLMRouter — standalone provider. Streaming is not yet
   implemented; `chat-completion-stream` throws."
  (:require [malli.core :as m]
            [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.codec.anthropic-body :as anth-codec]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.schema :as schema])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.security KeyFactory Signature]
           [java.security.spec PKCS8EncodedKeySpec]
           [java.util Base64]))

;; =============================================================================
;; Env / Config
;; =============================================================================

(def ^:private default-scope
  "https://www.googleapis.com/auth/cloud-platform")

(def ^:private token-uri "https://oauth2.googleapis.com/token")

(defn- getenv [k] (System/getenv k))

(defn- resolve-credentials-file [opts]
  (or (:credentials-file opts)
      (getenv "GOOGLE_APPLICATION_CREDENTIALS")))

(defn- resolve-project [opts]
  (or (:project opts)
      (getenv "GOOGLE_CLOUD_PROJECT")
      (getenv "VERTEX_PROJECT_ID")))

(defn- resolve-region [opts]
  (or (:region opts)
      (getenv "GOOGLE_CLOUD_REGION")
      (getenv "VERTEX_REGION")
      "us-central1"))

;; =============================================================================
;; Base64url + JSON helpers
;; =============================================================================

(defn- b64url-encode ^String [^bytes bs]
  (.encodeToString (Base64/getUrlEncoder) bs))

(defn- b64url-no-pad ^String [^bytes bs]
  (-> (b64url-encode bs)
      (str/replace "=" "")))

(defn- utf8-bytes ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- json-b64 [m]
  (b64url-no-pad (utf8-bytes (json/write-str m))))

;; =============================================================================
;; Service Account JSON + RS256 signing
;; =============================================================================

(defn- read-sa-json [^String path]
  (when-not path
    (throw (ex-info "Vertex: no credentials file. Set :credentials-file or GOOGLE_APPLICATION_CREDENTIALS"
                    {:type :vertex/no-credentials})))
  (let [f (File. path)]
    (when-not (.exists f)
      (throw (ex-info (str "Vertex credentials file not found: " path)
                      {:type :vertex/credentials-missing :path path})))
    (json/read-str (slurp f) :key-fn keyword)))

(defn- pem->private-key
  "Parse a PEM-encoded PKCS8 RSA private key into a java.security.PrivateKey."
  [^String pem]
  (let [cleaned (-> pem
                    (str/replace "-----BEGIN PRIVATE KEY-----" "")
                    (str/replace "-----END PRIVATE KEY-----" "")
                    (str/replace #"\s+" ""))
        der     (.decode (Base64/getDecoder) cleaned)
        spec    (PKCS8EncodedKeySpec. der)
        kf      (KeyFactory/getInstance "RSA")]
    (.generatePrivate kf spec)))

(defn- rs256-sign ^bytes [private-key ^bytes payload]
  (let [sig (Signature/getInstance "SHA256withRSA")]
    (.initSign sig private-key)
    (.update sig payload)
    (.sign sig)))

(defn- build-jwt
  "Build signed JWT for SA → access-token exchange."
  [{:keys [client_email private_key token_uri]} scope]
  (let [now    (quot (System/currentTimeMillis) 1000)
        header {:alg "RS256" :typ "JWT"}
        claims {:iss client_email
                :scope scope
                :aud (or token_uri token-uri)
                :iat now
                :exp (+ now 3600)}
        signing-input (str (json-b64 header) "." (json-b64 claims))
        pk     (pem->private-key private_key)
        sig    (rs256-sign pk (utf8-bytes signing-input))]
    (str signing-input "." (b64url-no-pad sig))))

(defn- exchange-jwt-for-token
  "POST the signed JWT to Google's OAuth endpoint and return parsed JSON."
  [jwt endpoint]
  (let [resp (http/post (or endpoint token-uri)
                        {:headers {"content-type" "application/x-www-form-urlencoded"}
                         :body (str "grant_type=urn:ietf:params:oauth:grant-type:jwt-bearer"
                                    "&assertion=" jwt)
                         :throw-exceptions false})]
    (if (< (:status resp) 300)
      (json/read-str (:body resp) :key-fn keyword)
      (throw (ex-info "Vertex token exchange failed"
                      {:type :vertex/token-exchange-failed
                       :status (:status resp)
                       :body (:body resp)})))))

;; =============================================================================
;; Token Cache
;; =============================================================================

(def ^:private token-cache
  "Map of credentials-file path → {:token ... :expires-at epoch-ms}."
  (atom {}))

(defn- cached-valid? [entry]
  (and entry
       (:token entry)
       (> (:expires-at entry) (+ (System/currentTimeMillis) 60000))))

(defn- get-access-token
  "Return a fresh OAuth2 access token for the SA in credentials-file.
   Caches per-file with a 1-minute safety margin before expiry."
  [credentials-file]
  (let [cached (get @token-cache credentials-file)]
    (if (cached-valid? cached)
      (:token cached)
      (let [sa     (read-sa-json credentials-file)
            jwt    (build-jwt sa default-scope)
            result (exchange-jwt-for-token jwt (:token_uri sa))
            token  (:access_token result)
            expin  (or (:expires_in result) 3600)
            entry  {:token token
                    :expires-at (+ (System/currentTimeMillis) (* 1000 expin))}]
        (swap! token-cache assoc credentials-file entry)
        token))))

;; =============================================================================
;; Model Family Dispatch
;; =============================================================================

(defn- model-family [^String model]
  (let [m (str/lower-case (or model ""))]
    (cond
      (str/starts-with? m "claude")  :claude
      (str/starts-with? m "gemini")  :gemini
      (str/starts-with? m "llama")   :openai-shim
      (str/starts-with? m "mistral") :openai-shim
      :else                          :gemini)))

(defn- publisher-for-family [family]
  (case family
    :claude       "anthropic"
    :gemini       "google"
    :openai-shim  "meta"))

;; =============================================================================
;; Gemini body builder (OpenRouter messages → Gemini shape)
;; =============================================================================

(defn- msg->gemini-content
  "Translate one OpenRouter message to a Gemini `content` entry."
  [{:keys [role content]}]
  (let [g-role (case role
                 "assistant" "model"
                 "tool"      "user"
                 "user")]
    {:role g-role
     :parts [{:text (if (string? content)
                      content
                      (json/write-str content))}]}))

(defn- openrouter-tools->gemini
  "Translate OpenRouter tool defs to Gemini functionDeclarations."
  [tools]
  (when (seq tools)
    [{:functionDeclarations
      (mapv (fn [{:keys [function]}]
              {:name (:name function)
               :description (:description function)
               :parameters (:parameters function)})
            tools)}]))

(defn- build-gemini-body
  "Build Gemini `generateContent` request body from OpenRouter params."
  [{:keys [messages tools temperature top_p max_tokens stop]}]
  (let [system-msgs (filter #(= "system" (msg/role %)) messages)
        other-msgs  (remove #(= "system" (msg/role %)) messages)
        gen-config  (cond-> {}
                      temperature (assoc :temperature temperature)
                      top_p       (assoc :topP top_p)
                      max_tokens  (assoc :maxOutputTokens max_tokens)
                      stop        (assoc :stopSequences
                                         (if (sequential? stop) (vec stop) [stop])))]
    (cond-> {:contents (mapv msg->gemini-content other-msgs)}
      (seq system-msgs) (assoc :systemInstruction
                               {:parts [{:text (str/join "\n\n" (map #(msg/text-of (msg/content %))
                                                                     system-msgs))}]})
      (seq tools)       (assoc :tools (openrouter-tools->gemini tools))
      (seq gen-config)  (assoc :generationConfig gen-config))))

;; =============================================================================
;; Claude-on-Vertex body builder (reuse anthropic codec)
;; =============================================================================

(def ^:private vertex-anthropic-version "vertex-2023-10-16")

(defn- build-anthropic-on-vertex-body
  "Reuse the Anthropic body codec, then strip :model (URL carries it on Vertex)
   and inject the Vertex-specific anthropic_version."
  [params]
  (-> (anth-codec/build-request-body params)
      (dissoc :model)
      (assoc :anthropic_version vertex-anthropic-version)))

;; =============================================================================
;; OpenAI-shim body (Llama/Mistral on Vertex)
;; =============================================================================

(defn- build-openai-shim-body
  "Vertex OpenAI shim accepts standard OpenAI ChatCompletion bodies."
  [{:keys [messages model tools temperature top_p max_tokens stop]}]
  (cond-> {:model model :messages messages}
    (seq tools)  (assoc :tools tools)
    temperature  (assoc :temperature temperature)
    top_p        (assoc :top_p top_p)
    max_tokens   (assoc :max_tokens max_tokens)
    stop         (assoc :stop stop)))

(defn- dispatch-body-builder
  "Return the request body for the model's family.

   Normalizes tool pairs HERE rather than in each builder, so all three
   families inherit the invariant. The :claude branch normalizes again inside
   the shared anthropic codec; normalize is idempotent, so that is a no-op."
  [family params]
  (let [params (update params :messages mi/normalize)]
    (case family
      :claude      (build-anthropic-on-vertex-body params)
      :gemini      (build-gemini-body params)
      :openai-shim (build-openai-shim-body params))))

;; =============================================================================
;; URL resolution
;; =============================================================================

(defn- native-url
  "Native Vertex endpoint for a given publisher + model."
  [region project publisher model action]
  (format "https://%s-aiplatform.googleapis.com/v1/projects/%s/locations/%s/publishers/%s/models/%s:%s"
          region project region publisher model action))

(defn- openai-shim-url
  "Vertex OpenAI-compat shim endpoint."
  [region project]
  (format "https://%s-aiplatform.googleapis.com/v1/projects/%s/locations/%s/endpoints/openapi/chat/completions"
          region project region))

(defn- resolve-url
  [{:keys [region project]} {:keys [model endpoint-mode]} family stream?]
  (let [action (if stream? "streamGenerateContent" "generateContent")]
    (cond
      (= :openai-shim endpoint-mode) (openai-shim-url region project)
      (= family :openai-shim)        (openai-shim-url region project)
      :else (native-url region project (publisher-for-family family) model action))))

;; =============================================================================
;; Response parsing (minimal — non-streaming only)
;; =============================================================================

(defn- gemini-response->openrouter
  "Translate a Gemini `generateContent` response to OpenRouter-canonical shape."
  [resp]
  (let [candidate (first (:candidates resp))
        parts     (get-in candidate [:content :parts])
        text      (str/join "" (keep :text parts))
        fn-parts  (keep :functionCall parts)
        tool-calls (when (seq fn-parts)
                     (mapv (fn [fc]
                             {:id (str "call_" (hash fc))
                              :type "function"
                              :function {:name (:name fc)
                                         :arguments (json/write-str (:args fc))}})
                           fn-parts))
        usage     (:usageMetadata resp)]
    (cond-> {:role "assistant" :content text}
      tool-calls (assoc :tool_calls tool-calls)
      usage      (assoc :usage {:prompt_tokens     (:promptTokenCount usage)
                                :completion_tokens (:candidatesTokenCount usage)
                                :total_tokens      (:totalTokenCount usage)}))))

(defn- parse-response
  [family body-str]
  (case family
    :claude      (anth-codec/parse-response body-str)
    :gemini      (gemini-response->openrouter (json/read-str body-str :key-fn keyword))
    :openai-shim (json/read-str body-str :key-fn keyword)))

;; =============================================================================
;; HTTP
;; =============================================================================

(defn- do-request
  [url token body]
  (let [resp (http/post url
                        {:headers {"authorization" (str "Bearer " token)
                                   "content-type"  "application/json"}
                         :body (json/write-str body)
                         :throw-exceptions false})]
    (if (< (:status resp) 300)
      resp
      (throw (ex-info "Vertex request failed"
                      {:type :vertex/request-failed
                       :status (:status resp)
                       :body (:body resp)
                       :url url})))))

;; =============================================================================
;; ILLMProvider Implementation
;; =============================================================================

(defrecord VertexProvider [region project credentials-file]
  proto/ILLMProvider

  (chat-completion [this params]
    (let [family (model-family (:model params))
          url    (resolve-url this params family false)
          token  (get-access-token credentials-file)
          body   (dispatch-body-builder family params)
          resp   (do-request url token body)]
      (parse-response family (:body resp))))

  (chat-completion-stream [_ _params]
    (throw (ex-info "Vertex streaming not yet implemented"
                    {:type :vertex/streaming-unsupported}))))

;; =============================================================================
;; Factory
;; =============================================================================

(defn make-provider
  "Create a Vertex AI provider instance.

   Opts (all optional — fall back to env):
     :region            — GCP region (env: GOOGLE_CLOUD_REGION)
     :project           — GCP project id (env: GOOGLE_CLOUD_PROJECT)
     :credentials-file  — path to SA JSON (env: GOOGLE_APPLICATION_CREDENTIALS)"
  ([] (make-provider {}))
  ([opts]
   (->VertexProvider (resolve-region opts)
                     (resolve-project opts)
                     (resolve-credentials-file opts))))

;; =============================================================================
;; Contracts — the construction boundary
;; =============================================================================

;; Construction is total by design: credentials are captured, never validated,
;; so a provider can be built in an environment that has none and the failure
;; surfaces at the first request instead of at require time. The contract says
;; exactly that — opts are permissive, the product satisfies the port.
(m/=> make-provider
      [:function
       [:=> [:cat] [:fn #(satisfies? proto/ILLMProvider %)]]
       [:=> [:cat [:maybe :map]] [:fn #(satisfies? proto/ILLMProvider %)]]])

(m/=> dispatch-body-builder
      [:=> [:cat [:enum :claude :gemini :openai-shim] schema/BuilderParams]
       [:or schema/AnthropicPassthroughBody schema/GeminiBody schema/OpenAIBody]])
