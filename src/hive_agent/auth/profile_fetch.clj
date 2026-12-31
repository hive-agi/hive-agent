;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.profile-fetch
  "Fetch rich account info from Anthropic's `/api/oauth/profile`
   endpoint. Surfaces subscription type, rate-limit tier, and the
   `hasExtraUsageEnabled` flag — the latter is the difference
   between a rate-limit being a hard wall vs an extra-usage overflow
   gate (claude-code-haha pattern: `/rate-limit-options` UX).

   Endpoint discovered from:
     - claude-code-haha/src/services/oauth/getOauthProfile.ts
     - claude-code-haha/src/constants/oauth.ts BASE_API_URL

   This ns is purposely separate from `hive-agent.auth.oauth` to keep
   the OAuth flow decoupled from this optional enrichment — callers
   that just want a token never pay the extra HTTP round-trip."
  (:require [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ^:private profile-endpoint
  "Anthropic OAuth profile endpoint. Production constant — staging
   override would need a flow-config plumb if ever required."
  "https://api.anthropic.com/api/oauth/profile")

(def ^:private oauth-beta-header
  "anthropic-beta value for OAuth-Bearer requests, including profile."
  "oauth-2025-04-20")

(defn ^:private parse-response
  "Convert the wire JSON response into the keyword-keyed shape
   we persist into credentials.json. Returns nil on parse failure
   so the caller can decide whether to surface or swallow."
  [body]
  (when (string? body)
    (try
      (let [m  (json/read-str body :key-fn keyword)
            o  (:organization m)
            a  (:account m)
            sub (case (some-> o :organization_type)
                  "claude_max"        "max"
                  "claude_pro"        "pro"
                  "claude_team"       "team"
                  "claude_enterprise" "enterprise"
                  nil)]
        (cond-> {}
          sub                                  (assoc :subscriptionType sub)
          (some? (:has_extra_usage_enabled o)) (assoc :hasExtraUsageEnabled
                                                      (boolean (:has_extra_usage_enabled o)))
          (:rate_limit_tier o)                 (assoc :rateLimitTier (:rate_limit_tier o))
          (:uuid o)                            (assoc :organizationUuid (:uuid o))
          (:uuid a)                            (assoc :accountUuid (:uuid a))
          (:email a)                           (assoc :emailAddress (:email a))))
      (catch Throwable _ nil))))

(def ProfileFields
  "The credential fields parse-response lifts out of a profile response.
   Every key is present only when the response carried it; the ids, tier
   and email are copied verbatim from the JSON."
  [:map
   [:subscriptionType {:optional true} [:enum "max" "pro" "team" "enterprise"]]
   [:hasExtraUsageEnabled {:optional true} :boolean]
   [:rateLimitTier {:optional true} :any]
   [:organizationUuid {:optional true} :any]
   [:accountUuid {:optional true} :any]
   [:emailAddress {:optional true} :any]])

(m/=> parse-response [:=> [:cat :any] [:maybe ProfileFields]])

(defn fetch!
  "GET /api/oauth/profile using `access-token`. Returns hive-dsl.result:
     Ok  — keyword-keyed map of fields to merge into credentials.json
     Err — :profile-fetch/{http-error,parse-error,network-error}.

   Network failures collapse to Err, never throw. Callers that fetch
   opportunistically (e.g. post-refresh enrichment) can ignore Err
   without losing the underlying access token."
  [^String access-token]
  (try
    (let [resp (http/get profile-endpoint
                         {:headers {"Authorization"   (str "Bearer " access-token)
                                    "Content-Type"    "application/json"
                                    "anthropic-beta"  oauth-beta-header}
                          :conn-timeout 3000
                          :socket-timeout 3000
                          :throw-exceptions false})
          status (:status resp)
          body   (:body resp)]
      (cond
        (not (<= 200 status 299))
        (r/err :profile-fetch/http-error
               {:status status
                :body   (when (string? body) (subs body 0 (min 400 (count body))))})

        :else
        (if-let [parsed (parse-response body)]
          (r/ok parsed)
          (r/err :profile-fetch/parse-error {:hint "Response body did not parse"}))))
    (catch Throwable t
      (r/err :profile-fetch/network-error
             {:message (ex-message t)
              :class   (-> t class .getName)}))))

(m/=> fetch!
  [:=> [:cat [:maybe :string]]
   [:or [:map [:ok ProfileFields]]
    [:map [:error [:enum :profile-fetch/http-error :profile-fetch/parse-error
                   :profile-fetch/network-error]]]]])

(defn needs-enrichment?
  "True if `creds` is missing the enriched fields we'd populate from
   `/api/oauth/profile`. Eca + claude-code-haha both short-circuit
   subsequent fetches when these fields are already cached."
  [creds]
  (or (nil? (:hasExtraUsageEnabled creds))
      (nil? (:rateLimitTier creds))
      (nil? (:organizationUuid creds))))

(m/=> needs-enrichment? [:=> [:cat [:maybe :map]] :boolean])
