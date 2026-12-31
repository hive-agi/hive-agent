;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.token-exchanger
  "Token-exchange wire layer: Layer 2 of the OAuth stack.

   ISP-narrow protocol: two operations, `exchange-code!` and `refresh!`.
   The grant bodies and the response parsing are hive-providers'
   (hive-providers.oauth.token, RFC 6749); this namespace keeps the
   transport (clj-http.lite) and maps the canonical token onto the shape
   persisted under :claudeAiOauth in credentials.json.

   All wire calls return hive-dsl.result so the FSM can short-circuit on
   err. No exceptions cross this boundary."
  (:require [clj-http.lite.client :as http]
            [hive-dsl.result :as r]
            [hive-providers.oauth.token :as token]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]
            [hive-agent.auth.profile-fetch :as profile]))

;; =============================================================================
;; Wire helpers — pure
;; =============================================================================

;; =============================================================================
;; Response parsing — pure
;; =============================================================================

(def ^:private default-expires-in-ms
  "Expiry assumed when the server names none (legacy behaviour)."
  (* 3600 1000))

(defn token->credentials
  "The :claudeAiOauth credential map for a canonical hive-providers TOKEN
   obtained at NOW-MILLIS."
  [tok now-millis]
  (let [account (get-in tok [:extra :account :uuid])]
    (cond-> {:accessToken      (:access-token tok)
             :refreshToken     (:refresh-token tok)
             :expiresAt        (or (:expires-at-ms tok) (+ now-millis default-expires-in-ms))
             :scopes           (:scopes tok)
             :subscriptionType (get-in tok [:extra :subscription_type])
             :rateLimitTier    (get-in tok [:extra :rate_limit_tier])}
      (string? account) (assoc :accountUuid account))))

(def CanonicalToken
  "The hive-providers.oauth.token value token->credentials reads."
  [:map
   [:access-token :string]
   [:refresh-token {:optional true} [:maybe :string]]
   [:expires-at-ms {:optional true} [:maybe :int]]
   [:scopes {:optional true} [:maybe [:sequential :string]]]
   [:extra {:optional true} [:maybe [:map-of :keyword :any]]]])

(def TokenCredentials
  "The :claudeAiOauth map built from a token response. The two vendor
   extras are copied verbatim from the response JSON, so their type is
   whatever the server sent."
  [:map
   [:accessToken :string]
   [:refreshToken [:maybe :string]]
   [:expiresAt :int]
   [:scopes [:maybe [:sequential :string]]]
   [:subscriptionType :any]
   [:rateLimitTier :any]])

(m/=> token->credentials [:=> [:cat CanonicalToken :int] TokenCredentials])

(defn parse-token-response
  "Parse a token endpoint response body string into the credential shape
   persisted under :claudeAiOauth in credentials.json. Used for both grants
   (RFC 6749 §5.1). PRIOR-REFRESH is kept when the server does not rotate;
   NOW-MILLIS is a cofx so the FSM stays deterministic.

   Returns hive-dsl.result; err :token/parse-failed on malformed JSON, an
   OAuth error body, or a missing access_token."
  [^String body-str prior-refresh ^long now-millis]
  (let [res (token/parse-body body-str now-millis {:refresh-token prior-refresh})]
    (if (r/ok? res)
      (r/ok (token->credentials (:ok res) now-millis))
      (r/err :token/parse-failed {:cause (:error res) :message (:message res)}))))

(m/=> parse-token-response
  [:=> [:cat :string [:maybe :string] :int]
   [:or [:map [:ok TokenCredentials]]
    [:map [:error [:= :token/parse-failed]] [:cause :keyword]]]])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol ITokenExchanger
  (exchange-code! [this params]
    "Exchange an authorization_code for tokens.

     params keys (all required unless noted):
       :code         — auth code from the OAuth callback
       :verifier     — PKCE verifier matching the challenge sent earlier
       :client-id    — OAuth client id
       :redirect-uri — must equal the one used in the authorize URL
       :now-millis   — current epoch millis (cofx)

     Returns hive-dsl.result wrapping the credentials map.")
  (refresh! [this params]
    "Exchange a refresh_token for a new access_token.

     params keys:
       :refresh-token — existing refresh token
       :client-id     — OAuth client id
       :now-millis    — current epoch millis (cofx)

     Returns hive-dsl.result wrapping the new credentials map.
     Preserves the existing refresh-token if the server does not
     rotate it."))

;; =============================================================================
;; ClaudeAiTokenExchanger — production HTTP client
;; =============================================================================

(defn ^:private post-token-request
  "POST the grant REQUEST (an hive-providers request map) with clj-http.lite.
   Returns hive-dsl.result wrapping the response body string on 2xx, err
   :token/http-failed otherwise. No exceptions leak."
  [{:keys [url headers body]}]
  (r/try-effect*
   :token/http-failed
   (let [{:keys [status] :as resp}
         (http/post url {:headers          headers
                         :body             body
                         :throw-exceptions false})]
     (if (<= 200 status 299)
       (:body resp)
       (throw (ex-info "non-2xx from token endpoint"
                       {:status status :body (:body resp)}))))))

(m/=> post-token-request
  [:=> [:cat [:map [:url :string] [:headers {:optional true} [:maybe :map]] [:body {:optional true} :any]]]
   [:or [:map [:ok [:maybe :string]]] [:map [:error [:= :token/http-failed]]]]])

(defrecord ClaudeAiTokenExchanger [^String token-url]
  ITokenExchanger

  (exchange-code! [_ {:keys [code verifier client-id redirect-uri now-millis]}]
    (let [req (token/authorization-code-grant {:token-url token-url :client-id client-id}
                                              {:code code :verifier verifier
                                               :redirect-uri redirect-uri})]
      (r/let-ok [body-text (post-token-request req)
                 creds     (parse-token-response body-text nil now-millis)]
        (r/ok (if (and (not (:accountUuid creds))
                       (some #{"user:profile"} (:scopes creds)))
                ;; Tie metadata to the newly issued token before publishing
                ;; the login. If unavailable, do not assume a new account.
                (merge creds (:ok (profile/fetch! (:accessToken creds))))
                creds)))))

  (refresh! [_ {:keys [refresh-token client-id now-millis]}]
    (let [req (token/refresh-grant {:token-url token-url :client-id client-id} refresh-token)]
      (r/let-ok [body-text (post-token-request req)
                 creds     (parse-token-response body-text refresh-token now-millis)]
        (r/ok creds)))))

;; =============================================================================
;; StubTokenExchanger — test seam
;; =============================================================================

(defrecord StubTokenExchanger [exchange-result-atom refresh-result-atom seen-atom]
  ITokenExchanger
  (exchange-code! [_ params]
    (swap! seen-atom assoc :exchange params)
    @exchange-result-atom)
  (refresh! [_ params]
    (swap! seen-atom assoc :refresh params)
    @refresh-result-atom))

;; =============================================================================
;; Constructors
;; =============================================================================

(defn default-exchanger
  "Production token exchanger pointing at Anthropic's token URL."
  ([] (default-exchanger "https://platform.claude.com/v1/oauth/token"))
  ([token-url] (->ClaudeAiTokenExchanger token-url)))

(defn stub-exchanger
  "Test-only exchanger. Both result atoms hold a hive-dsl.result that
   the corresponding op will return; `seen-atom` captures the params
   each call received for assertions.

   Usage:
     (let [s (stub-exchanger {:exchange (r/ok {:accessToken \"a\"})
                              :refresh  (r/ok {:accessToken \"b\"})})]
       (exchange-code! s {...})
       (-> s :seen-atom deref :exchange))"
  [{:keys [exchange refresh]}]
  (->StubTokenExchanger (atom (or exchange (r/ok {})))
                        (atom (or refresh (r/ok {})))
                        (atom {})))

(def Exchanger
  "An ITokenExchanger implementation."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (stub-exchanger {}))}
   #(satisfies? ITokenExchanger %)])

(m/=> default-exchanger
  [:function
   [:=> [:cat] Exchanger]
   [:=> [:cat :string] Exchanger]])

(m/=> stub-exchanger
  [:=> [:cat [:map
              [:exchange {:optional true} [:maybe as/AnyResult]]
              [:refresh {:optional true} [:maybe as/AnyResult]]]]
   Exchanger])
