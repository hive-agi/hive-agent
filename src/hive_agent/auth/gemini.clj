;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.gemini
  "Gemini CLI / Code Assist OAuth credential adapter.

   Reads the login the Gemini CLI keeps in `$GEMINI_CLI_HOME/.gemini/oauth_creds.json`
   (default `~/.gemini/oauth_creds.json`), refreshes the access token via
   `oauth2.googleapis.com/token` when it is within `refresh-margin-ms` of
   expiry, and writes the rotated tokens back atomically (0600) under an OS
   file lock, preserving every other key.

   Pure: `expires-at-ms`, `needs-refresh?`, `refresh-request`, `merge-refreshed`,
   `oauth-creds->token`, `token->oauth-creds`.
   Boundary: `location`, `read-auth`, `refresh!`, `access!`."
  (:require [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.auth.schema :as as]
            [hive-providers.oauth.jwt :as jwt]
            [malli.core :as m])
  (:import [java.nio.channels FileChannel]
           [java.nio.file Files OpenOption StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute PosixFilePermissions]))

(def token-url "https://oauth2.googleapis.com/token")
(def authorize-url "https://accounts.google.com/o/oauth2/v2/auth")
(def default-endpoint "https://cloudcode-pa.googleapis.com/v1internal")
(def refresh-margin-ms 60000)

;; =============================================================================
;; Pure
;; =============================================================================

(defn expires-at-ms
  "Expiry of a Gemini `oauth_creds.json` map in epoch ms, or nil when absent.
   Checks `:expiry_date` (ms, Google Node OAuth format), `:expires_at` (seconds
   when < 1e12, else ms), then the `exp` claim of `:id_token` / `:access_token`."
  [creds]
  (let [ed (:expiry_date creds)
        ea (:expires_at creds)]
    (cond
      (number? ed) (long ed)
      (number? ea) (if (< ea 1000000000000) (long (* 1000 ea)) (long ea))
      :else (or (some-> (jwt/exp-ms (:id_token creds)) long)
                (some-> (jwt/exp-ms (:access_token creds)) long)))))

(def Credentials
  "Gemini CLI's oauth_creds.json as read: open map, every key optional."
  [:map
   [:access_token {:optional true} [:maybe :string]]
   [:refresh_token {:optional true} [:maybe :string]]
   [:expiry_date {:optional true} [:maybe number?]]
   [:expires_at {:optional true} [:maybe number?]]
   [:token_type {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:id_token {:optional true} [:maybe :string]]])

(m/=> expires-at-ms [:=> [:cat [:maybe Credentials]] [:maybe :int]])

(defn needs-refresh?
  "True when CREDS holds no access token, no readable expiry, or expires within
   `refresh-margin-ms` as of NOW-MS."
  [creds now-ms]
  (let [exp (expires-at-ms creds)]
    (or (str/blank? (:access_token creds))
        (nil? exp)
        (<= exp (+ now-ms refresh-margin-ms)))))

(m/=> needs-refresh? [:=> [:cat [:maybe Credentials] :int] :boolean])

(defn refresh-request
  "The OAuth2 refresh-grant form parameters for REFRESH-TOKEN and CLIENT
   ({:client-id :client-secret}). Pure."
  [refresh-token {:keys [client-id client-secret]}]
  (cond-> {:grant_type    "refresh_token"
           :refresh_token refresh-token
           :client_id     client-id}
    (not (str/blank? client-secret)) (assoc :client_secret client-secret)))

(def ClientConfig
  [:map
   [:client-id :string]
   [:client-secret {:optional true} [:maybe :string]]])

(m/=> refresh-request
  [:=> [:cat :any ClientConfig]
   [:map
    [:grant_type [:= "refresh_token"]]
    [:refresh_token :any]
    [:client_id :string]
    [:client_secret {:optional true} :string]]])

(defn merge-refreshed
  "CREDS with the Google token-endpoint RESPONSE applied as of NOW-MS.
   Google refresh responses normally omit `refresh_token`, so any omitted token
   keeps its prior value; unknown stored keys survive. Throws :gemini/invalid-refresh
   when RESPONSE lacks a non-blank `:access_token` or a positive `:expires_in`."
  [creds response now-ms]
  (when-not (and (not (str/blank? (:access_token response)))
                 (number? (:expires_in response))
                 (pos? (:expires_in response)))
    (throw (ex-info "Invalid Gemini OAuth refresh response."
                    {:error :gemini/invalid-refresh})))
  (let [expiry-ms (long (+ now-ms (* 1000 (:expires_in response))))]
    (-> (merge (or creds {}) response)
        (dissoc :expires_in)
        (assoc :access_token (:access_token response)
               :refresh_token (or (:refresh_token response) (:refresh_token creds))
               :expiry_date expiry-ms))))

(def RefreshResponse
  [:map
   [:access_token [:string {:min 1}]]
   [:expires_in [:and number? [:> 0]]]
   [:refresh_token {:optional true} [:maybe :string]]
   [:token_type {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:id_token {:optional true} [:maybe :string]]])

(m/=> merge-refreshed
  [:=> [:cat [:maybe Credentials] [:maybe :map] :int]
   [:map
    [:access_token :string]
    [:refresh_token {:optional true} [:maybe :string]]
    [:expiry_date :int]]])

(defn oauth-creds->token
  "Canonical token map for a Gemini `oauth_creds.json` map, or nil when absent."
  [creds]
  (when-let [t (:access_token creds)]
    (when-not (str/blank? t)
      {:access-token  t
       :refresh-token (:refresh_token creds)
       :expires-at-ms (expires-at-ms creds)
       :token-type    (or (:token_type creds) "Bearer")
       :scopes        (when (string? (:scope creds))
                        (vec (remove str/blank? (str/split (:scope creds) #"\s+"))))
       :id-token      (:id_token creds)})))

(defn token->oauth-creds
  "Gemini `oauth_creds.json` map for canonical TOKEN merged over PRIOR."
  ([token] (token->oauth-creds token nil))
  ([token prior]
   (cond-> (merge (or prior {})
                  {:access_token  (:access-token token)
                   :refresh_token (or (:refresh-token token) (:refresh_token prior))
                   :expiry_date   (:expires-at-ms token)
                   :token_type    (or (:token-type token) (:token_type prior) "Bearer")})
     (seq (:scopes token)) (assoc :scope (str/join " " (:scopes token)))
     (:id-token token)     (assoc :id_token (:id-token token)))))

(m/=> oauth-creds->token [:=> [:cat [:maybe Credentials]] [:maybe :map]])
(m/=> token->oauth-creds [:function
                          [:=> [:cat :map] :map]
                          [:=> [:cat :map [:maybe :map]] :map]])

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- subscription []
  (let [f (io/file (or (System/getenv "HIVE_AGENT_SUBSCRIPTIONS")
                       (str (System/getProperty "user.home") "/.config/hive-agent/subscriptions.edn")))]
    (when (.isFile f)
      (let [settings (edn/read-string (slurp f))]
        (or (:gemini settings) (get-in settings [:providers :gemini]))))))

(defn- env-non-blank [k]
  (let [v (System/getenv k)]
    (when-not (str/blank? v) v)))

(defn creds-file
  "Path of Gemini CLI's `oauth_creds.json`."
  ([] (creds-file (subscription)))
  ([sub]
   (if-let [p (or (:credentials-file sub) (:oauth-creds sub))]
     (io/file p)
     (let [home (or (env-non-blank "GEMINI_CLI_HOME")
                    (System/getProperty "user.home"))]
       (io/file home ".gemini" "oauth_creds.json")))))

(defn ^:dynamic location
  "Resolved Gemini OAuth credential file, client config, project id, and endpoint.
   Dynamic, so a test can pin the credential file under `binding`."
  []
  (let [sub (subscription)]
    {:file          (creds-file sub)
     :client-id     (or (:client-id sub) (env-non-blank "GEMINI_OAUTH_CLIENT_ID"))
     :client-secret (or (:client-secret sub) (env-non-blank "GEMINI_OAUTH_CLIENT_SECRET"))
     :project-id    (or (:project-id sub)
                        (env-non-blank "GOOGLE_CLOUD_PROJECT")
                        (env-non-blank "GOOGLE_CLOUD_PROJECT_ID"))
     :endpoint      (or (:endpoint sub)
                        (:base-url sub)
                        (env-non-blank "GEMINI_CODE_ASSIST_ENDPOINT")
                        default-endpoint)}))

(defn ^:dynamic read-auth
  "Read `oauth_creds.json`, or nil when absent or carrying neither token.
   Dynamic, so a test can answer it without a file."
  ([] (read-auth (creds-file)))
  ([file]
   (let [f (io/file file)]
     (when (.isFile f)
       (let [auth (json/read-str (slurp f) :key-fn keyword)]
         (when (or (not (str/blank? (:access_token auth)))
                   (not (str/blank? (:refresh_token auth))))
           auth))))))

(m/=> read-auth
  [:function
   [:=> [:cat] [:maybe Credentials]]
   [:=> [:cat as/FileLike] [:maybe Credentials]]])

(defn- write-auth!
  "Replace FILE atomically with AUTH, owner-only (0600)."
  [file auth]
  (let [target (.toPath (io/file file))
        parent (.getParent target)
        _      (when parent (Files/createDirectories parent (make-array java.nio.file.attribute.FileAttribute 0)))
        tmp    (.resolveSibling target (str ".oauth_creds.json." (System/nanoTime) ".tmp"))]
    (try
      (spit (.toFile tmp) (json/write-str auth))
      (Files/setPosixFilePermissions tmp (PosixFilePermissions/fromString "rw-------"))
      (with-open [ch (FileChannel/open tmp (into-array OpenOption [StandardOpenOption/WRITE]))]
        (.force ch true))
      (Files/move tmp target (into-array StandardCopyOption
                                          [StandardCopyOption/ATOMIC_MOVE
                                           StandardCopyOption/REPLACE_EXISTING]))
      (finally (Files/deleteIfExists tmp)))))

(defn- with-file-lock
  "Run F holding an exclusive OS lock beside FILE."
  [file f]
  (let [lock-file (io/file (str file ".lock"))
        parent    (.getParentFile lock-file)]
    (when parent (.mkdirs parent))
    (with-open [ch (FileChannel/open (.toPath lock-file)
                                     (into-array OpenOption [StandardOpenOption/CREATE
                                                             StandardOpenOption/WRITE]))]
      (with-open [_ (.lock ch)]
        (f)))))

(defn- form-encode [m]
  (str/join "&"
            (map (fn [[k v]]
                   (str (java.net.URLEncoder/encode (name k) "UTF-8")
                        "="
                        (java.net.URLEncoder/encode (str v) "UTF-8")))
                 m)))

(defn- post-refresh [refresh-token client]
  (let [resp (http/post token-url
                        {:headers          {"content-type" "application/x-www-form-urlencoded"
                                            "accept"       "application/json"}
                         :body             (form-encode (refresh-request refresh-token client))
                         :throw-exceptions false})]
    (if (<= 200 (:status resp) 299)
      (json/read-str (:body resp) :key-fn keyword)
      (throw (ex-info "Gemini OAuth token refresh failed."
                      {:error :gemini/refresh-failed :status (:status resp)})))))

(def ^:private gate (Object.))

(def no-login-message
  "The one message a missing Gemini login answers with. It names BOTH ways to
   supply a credential, because a reader who hits this has neither."
  (str "No Gemini credential. Run `gemini` to sign in (it writes "
       "~/.gemini/oauth_creds.json), or set GEMINI_API_KEY "
       "(GOOGLE_API_KEY also works) / the hive secret :gemini-api-key."))

(defn- no-login!
  []
  (throw (ex-info no-login-message
                  {:error  :gemini/not-logged-in
                   :login  "~/.gemini/oauth_creds.json"
                   :env    ["GEMINI_API_KEY" "GOOGLE_API_KEY"]
                   :secret :gemini-api-key
                   :fix    (str "sign in with the Gemini CLI, or set GEMINI_API_KEY"
                                " or GOOGLE_API_KEY")})))

(defn- resolve-client [loc auth]
  (let [cid (or (:client-id loc) (:client_id auth))
        cs  (or (:client-secret loc) (:client_secret auth))]
    (when (str/blank? cid)
      (throw (ex-info "Gemini OAuth client-id not configured. Set GEMINI_OAUTH_CLIENT_ID or :gemini :client-id in subscriptions.edn."
                      {:error :gemini/missing-oauth-client})))
    {:client-id cid :client-secret cs}))

;; -----------------------------------------------------------------------------
;; Code Assist project discovery (`loadCodeAssist`)
;; -----------------------------------------------------------------------------

(def load-code-assist-path "loadCodeAssist")

(defn load-code-assist-url
  "The `loadCodeAssist` URL for BASE-ENDPOINT."
  [base-endpoint]
  (str (str/replace (or base-endpoint default-endpoint) #"/+$" "")
       "/" load-code-assist-path))

(defn load-code-assist-body
  "The Code Assist `loadCodeAssist` request body. Pure."
  []
  {:metadata {:pluginType "GEMINI_CLI"}})

(defn project-id-of
  "The project id a parsed `loadCodeAssist` reply names:
   `:cloudaicompanionProject` as a string or as `{:id ...}`, else the project
   of the first non-default `:allowedTiers` entry. nil when it names none."
  [reply]
  (or (let [p (:cloudaicompanionProject reply)]
        (cond (string? p)            p
              (and (map? p) (:id p)) (:id p)))
      (some (fn [tier] (when-not (:isDefault tier) (:project tier)))
            (:allowedTiers reply))))

(defn- post-load-code-assist
  "POST `loadCodeAssist` with TOKEN; the parsed reply, or nil on a non-2xx."
  [token endpoint]
  (let [resp (http/post (load-code-assist-url endpoint)
                        {:headers          {"Authorization" (str "Bearer " token)
                                            "content-type"  "application/json"
                                            "accept"        "application/json"}
                         :body             (json/write-str (load-code-assist-body))
                         :throw-exceptions false})]
    (when (<= 200 (:status resp) 299)
      (try (json/read-str (:body resp) :key-fn keyword) (catch Exception _ nil)))))

(defn discover-project-id
  "Ask Code Assist which project TOKEN may bill, for a login that carries no
   project id of its own. Best-effort: nil on any failure, so the caller keeps
   the answer it already had. ENDPOINT defaults to `default-endpoint`."
  ([token] (discover-project-id token nil))
  ([token endpoint]
   (when-not (str/blank? token)
     (try (some-> (post-load-code-assist token endpoint) project-id-of)
          (catch Exception _ nil)))))

(defn refresh!
  "Refresh the login in FILE and return the updated credentials map. Under the
   lock the file is re-read, so a refresh another process already made is reused."
  ([] (refresh! (location) false))
  ([loc-or-file force?]
   (let [loc  (if (map? loc-or-file) loc-or-file (assoc (location) :file loc-or-file))
         file (:file loc)]
     (locking gate
       (with-file-lock file
         (fn []
           (let [auth (or (read-auth file) (no-login!))
                 now  (System/currentTimeMillis)]
             (if (and (not force?) (not (needs-refresh? auth now)))
               auth
               (do
                 (when (str/blank? (:refresh_token auth))
                   (throw (ex-info "Gemini OAuth token expired and has no refresh_token."
                                   {:error :gemini/not-logged-in})))
                 (let [client  (resolve-client loc auth)
                       updated (merge-refreshed auth
                                                (post-refresh (:refresh_token auth) client)
                                                now)]
                   (write-auth! file updated)
                   updated))))))))))

(defn access!
  "A usable {:token :project-id :endpoint} for the Gemini Code Assist backend,
   refreshing first when the stored token is near expiry. FORCE? refreshes regardless.

   `:project-id` comes from the location or the stored credentials; when both
   are absent it is discovered with `loadCodeAssist` (`discover-project-id`),
   which is what the Gemini CLI does on first use. Callers that must stay
   offline pass `:project-discovery?` `false`."
  ([] (access! (location) false))
  ([force?] (access! (location) force?))
  ([loc-or-file force?]
   (let [loc  (if (map? loc-or-file) loc-or-file (assoc (location) :file loc-or-file))
         file (:file loc)
         auth (or (read-auth file) (no-login!))
         auth (if (or force? (needs-refresh? auth (System/currentTimeMillis)))
                (refresh! loc force?)
                auth)
         token (:access_token auth)
         project-id (or (:project-id loc)
                        (:project_id auth))]
     {:token      token
      :project-id (if (and (str/blank? project-id)
                           (not (false? (:project-discovery? loc))))
                    (discover-project-id token (:endpoint loc))
                    project-id)
      :endpoint   (or (:endpoint loc) default-endpoint)})))
