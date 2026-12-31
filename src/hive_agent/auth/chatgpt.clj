;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.chatgpt
  "ChatGPT-subscription OAuth for the Codex backend.

   Reads the login the codex CLI keeps in `$CODEX_HOME/auth.json` (default
   `~/.codex/auth.json`), refreshes the access token when it is within
   `refresh-margin-ms` of expiry, and writes the rotated tokens back into the
   same file, preserving every other key.

   Pure: `jwt-claims`, `account-id`, `expires-at-ms`, `needs-refresh?`,
   `refresh-request`, `merge-refreshed`. Boundary: `read-auth`, `refresh!`,
   `access!`."
  (:require [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-providers.oauth.jwt :as jwt]
            [hive-providers.oauth.vendor :as vendor]
            [malli.core :as m]
            [hive-agent.auth.schema :as as])
  (:import [java.nio.channels FileChannel]
           [java.nio.file Files OpenOption StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute PosixFilePermissions]
           [java.time Instant]
           [java.util Base64]))

(def client-id "OAuth client of the codex CLI." "app_EMoamEEZ73f0CkXaXp7hrann")
(def token-url "https://auth.openai.com/oauth/token")
(def refresh-margin-ms 60000)

;; =============================================================================
;; Pure
;; =============================================================================

(defn jwt-claims
  "Decoded payload of a JWT, or nil when TOKEN is not one."
  [token]
  (jwt/claims token))

(m/=> jwt-claims [:=> [:cat :any] [:maybe :map]])

(defn account-id
  "ChatGPT account id carried by a token's claims, first match of the three
   places OpenAI puts it."
  [token]
  (vendor/chatgpt-account-id token))

;; The id is copied verbatim from the claim, so it is whatever JSON value the
;; token carries there (a string from OpenAI; nil when absent).
(m/=> account-id [:=> [:cat :any] :any])

(defn expires-at-ms
  "Expiry of an access token in epoch ms, from its `exp` claim."
  [token]
  (some-> (jwt/exp-ms token) long))

(m/=> expires-at-ms [:=> [:cat :any] [:maybe :int]])

(defn needs-refresh?
  "True when TOKEN has no readable expiry or expires within the margin."
  [token now-ms]
  (let [exp (expires-at-ms token)]
    (or (nil? exp) (<= exp (+ now-ms refresh-margin-ms)))))

(m/=> needs-refresh? [:=> [:cat :any :int] :boolean])

(defn refresh-request
  "The refresh-grant body for REFRESH-TOKEN."
  [refresh-token]
  {:grant_type "refresh_token" :refresh_token refresh-token :client_id client-id})

(m/=> refresh-request
  [:=> [:cat :any]
   [:map [:grant_type [:= "refresh_token"]] [:refresh_token :any] [:client_id :string]]])

(defn merge-refreshed
  "AUTH (the auth.json map) with the token-endpoint RESPONSE applied. A
   response that omits a token keeps the prior one."
  [auth response now]
  (let [tokens (:tokens auth)
        access (or (:access_token response) (:access_token tokens))
        id-tok (or (:id_token response) (:id_token tokens))]
    (-> auth
        (assoc :tokens (assoc tokens
                              :access_token access
                              :id_token id-tok
                              :refresh_token (or (:refresh_token response) (:refresh_token tokens))
                              :account_id (or (account-id id-tok) (account-id access)
                                              (:account_id tokens))))
        (assoc :last_refresh (str now)))))

(def Tokens
  "The :tokens section of the codex CLI's auth.json. :account_id is
   whatever the token's claim carried (see account-id)."
  [:map
   [:access_token {:optional true} [:maybe :string]]
   [:id_token {:optional true} [:maybe :string]]
   [:refresh_token {:optional true} [:maybe :string]]
   [:account_id {:optional true} :any]])

(def Auth
  "The codex CLI's auth.json as read: maps are open, other keys survive."
  [:map [:tokens {:optional true} [:maybe Tokens]]])

(def RefreshResponse
  "A token-endpoint refresh response: any token it omits keeps the prior one."
  [:map
   [:access_token {:optional true} [:maybe :string]]
   [:id_token {:optional true} [:maybe :string]]
   [:refresh_token {:optional true} [:maybe :string]]])

(m/=> merge-refreshed
  [:=> [:cat [:maybe Auth] [:maybe RefreshResponse] :any]
   [:map [:tokens Tokens] [:last_refresh :string]]])

;; =============================================================================
;; Boundary
;; =============================================================================

(defn auth-file
  "Path of the codex CLI's auth file."
  []
  (io/file (or (System/getenv "CODEX_HOME")
               (str (System/getProperty "user.home") "/.codex"))
           "auth.json"))

(m/=> auth-file [:=> [:cat] as/File])

(defn read-auth
  "The auth.json map, or nil when there is no ChatGPT login."
  ([] (read-auth (auth-file)))
  ([file]
   (let [f (io/file file)]
     (when (.isFile f)
       (let [auth (json/read-str (slurp f) :key-fn keyword)]
         (when (get-in auth [:tokens :refresh_token]) auth))))))

(m/=> read-auth
  [:function
   [:=> [:cat] [:maybe Auth]]
   [:=> [:cat as/FileLike] [:maybe Auth]]])

(defn- write-auth!
  "Replace FILE atomically with AUTH, owner-only."
  [file auth]
  (let [target (.toPath (io/file file))
        tmp    (.resolveSibling target (str ".auth.json." (System/nanoTime) ".tmp"))]
    (spit (.toFile tmp) (json/write-str auth))
    (Files/setPosixFilePermissions tmp (PosixFilePermissions/fromString "rw-------"))
    (Files/move tmp target (into-array [StandardCopyOption/ATOMIC_MOVE
                                        StandardCopyOption/REPLACE_EXISTING]))))

(m/=> write-auth! [:=> [:cat as/FileLike Auth] :any])

(defn- with-file-lock
  "Run F holding an exclusive OS lock beside FILE."
  [file f]
  (let [lock-path (.toPath (io/file (str file ".lock")))]
    (with-open [ch (FileChannel/open lock-path
                                     (into-array OpenOption [StandardOpenOption/CREATE
                                                             StandardOpenOption/WRITE]))]
      (with-open [_ (.lock ch)]
        (f)))))

(m/=> with-file-lock [:=> [:cat as/FileLike as/Fn] :any])

(defn- post-refresh [refresh-token]
  (let [resp (http/post token-url {:headers {"content-type" "application/json"}
                                   :body (json/write-str (refresh-request refresh-token))
                                   :throw-exceptions false})]
    (if (<= 200 (:status resp) 299)
      (json/read-str (:body resp) :key-fn keyword)
      (throw (ex-info "ChatGPT token refresh failed."
                      {:error :chatgpt/refresh-failed :status (:status resp)})))))

(m/=> post-refresh [:=> [:cat :string] RefreshResponse])

(def ^:private gate (Object.))

(defn refresh!
  "Refresh the login in FILE and return the updated auth map. Under the lock
   the file is re-read, so a refresh another process already made is reused."
  ([] (refresh! (auth-file) false))
  ([file force?]
   (locking gate
     (with-file-lock file
       (fn []
         (let [auth (or (read-auth file)
                        (throw (ex-info "No ChatGPT login. Run `codex login`."
                                        {:error :chatgpt/not-logged-in})))
               now (System/currentTimeMillis)]
           (if (and (not force?)
                    (not (needs-refresh? (get-in auth [:tokens :access_token]) now)))
             auth
             (let [updated (merge-refreshed auth
                                            (post-refresh (get-in auth [:tokens :refresh_token]))
                                            (Instant/ofEpochMilli now))]
               (write-auth! file updated)
               updated))))))))

(m/=> refresh!
  [:function
   [:=> [:cat] Auth]
   [:=> [:cat as/FileLike :any] Auth]])

(defn access!
  "A usable {:token :account-id} for the ChatGPT backend, refreshing first
   when the stored token is near expiry. FORCE? refreshes regardless."
  ([] (access! (auth-file) false))
  ([file force?]
   (let [auth (or (read-auth file)
                  (throw (ex-info "No ChatGPT login. Run `codex login`."
                                  {:error :chatgpt/not-logged-in})))
         auth (if (or force? (needs-refresh? (get-in auth [:tokens :access_token])
                                             (System/currentTimeMillis)))
                (refresh! file force?)
                auth)
         token (get-in auth [:tokens :access_token])]
     {:token token
      :account-id (or (get-in auth [:tokens :account_id]) (account-id token))})))

(def Access
  "What access! answers: the access token and the account id the token
   or the file names (see account-id for the id's type)."
  [:map [:token [:maybe :string]] [:account-id :any]])

(m/=> access!
  [:function
   [:=> [:cat] Access]
   [:=> [:cat as/FileLike :any] Access]])
