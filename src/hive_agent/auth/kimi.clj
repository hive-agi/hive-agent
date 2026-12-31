;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.auth.kimi
  "Kimi Code CLI OAuth credential adapter. Pure expiry/refresh policy and a
   locked file/HTTP boundary; the native CLI owns the login."
  (:require [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.runtime.kimi :as kimi]
            [hive-providers.oauth.token :as token]
            [hive-providers.oauth.vendor :as vendor]
            [hive-providers.result :as r]
            [malli.core :as m]
            [hive-agent.auth.schema :as as])
  (:import [java.nio.channels FileChannel]
           [java.nio.file Files StandardCopyOption FileAlreadyExistsException StandardOpenOption OpenOption]
           [java.nio.file.attribute PosixFilePermissions]))

(def client-id "17e5f671-d194-4dfb-9706-5516cb48c098")
(def refresh-margin-seconds 60)

(defn needs-refresh? [credentials now-seconds]
  (or (not (seq (:access_token credentials)))
      (not (number? (:expires_at credentials)))
      (token/expired? {:access-token  (:access_token credentials)
                       :expires-at-ms (* 1000 (:expires_at credentials))}
                      (* 1000 now-seconds)
                      (* 1000 refresh-margin-seconds))))

(def Credentials
  "The Kimi Code CLI's credentials map as read: open, every key optional."
  [:map
   [:access_token {:optional true} [:maybe :string]]
   [:refresh_token {:optional true} [:maybe :string]]
   [:expires_at {:optional true} [:maybe number?]]])

(m/=> needs-refresh? [:=> [:cat [:maybe Credentials] :int] :boolean])

(defn refresh-request [refresh-token]
  {:client_id client-id :grant_type "refresh_token" :refresh_token refresh-token})

(m/=> refresh-request
  [:=> [:cat :any]
   [:map [:client_id :string] [:grant_type [:= "refresh_token"]] [:refresh_token :any]]])

(defn merge-refreshed [credentials response now-seconds]
  (when-not (and (seq (:access_token response)) (seq (:refresh_token response))
                 (number? (:expires_in response)) (pos? (:expires_in response)))
    (throw (ex-info "Invalid Kimi refresh response." {:error :kimi/invalid-refresh})))
  ;; The canonical token is parsed from the response, then written back in the
  ;; CLI's shape over the stored credentials plus the response's own fields.
  (let [now-ms (* 1000 now-seconds)
        parsed (token/body->token response now-ms (vendor/kimi->token credentials))]
    (if (r/ok? parsed)
      (vendor/token->kimi (:ok parsed) (merge credentials response))
      (throw (ex-info "Invalid Kimi refresh response." {:error :kimi/invalid-refresh})))))

(def RefreshResponse
  "A refresh response merge-refreshed can apply. It is checked by the body,
   not by the contract: any other map throws :kimi/invalid-refresh."
  [:map
   [:access_token [:string {:min 1}]]
   [:refresh_token [:string {:min 1}]]
   [:expires_in [:and number? [:> 0]]]])

(m/=> merge-refreshed
  [:=> [:cat Credentials [:maybe :map] :int]
   ;; throws :kimi/invalid-refresh unless the response is a RefreshResponse;
   ;; expires_at is a double when the server sends a fractional expires_in
   [:map [:access_token :string] [:refresh_token :string] [:expires_at number?]]])

(defn- subscription []
  (let [f (io/file (or (System/getenv "HIVE_AGENT_SUBSCRIPTIONS")
                       (str (System/getProperty "user.home") "/.config/hive-agent/subscriptions.edn")))]
    (when (.isFile f)
      (let [settings (edn/read-string (slurp f))]
        (or (:kimi settings) (get-in settings [:providers :kimi]))))))

(m/=> subscription [:=> [:cat] [:maybe :map]])

(defn location
  "The CLI's credential file and OAuth host, from operator region and paths.
   A stale relocated credentials path falls back to the current user's CLI home.
   :home is the CLI home holding that credentials dir (its device_id lives
   there); :client-version is the operator's :client-version, nil when unset."
  []
  (let [paths (subscription)
        region (kimi/region paths)
        home (System/getProperty "user.home")
        configured (:credentials paths)
        credentials (if (and configured (.isDirectory (io/file configured)))
                      configured (str home "/.kimi-code/credentials"))
        oauth (if (= credentials configured)
                (or (:oauth paths) (str home "/.kimi-code/oauth"))
                (str home "/.kimi-code/oauth"))]
    {:file (io/file credentials (str (last (str/split (kimi/oauth-key region) #"/")) ".json"))
     :home (.getParent (io/file credentials))
     :client-version (:client-version paths)
     :oauth-dir oauth
     :region region
     :oauth-host (get-in kimi/regions [region :oauth-host])
     :base-url (get-in kimi/regions [region :base-url])}))

(def Location
  "Where the CLI keeps its login, and the endpoints of its region."
  [:map
   [:file as/File]
   [:home [:maybe :string]]
   [:client-version :any]
   [:oauth-dir :string]
   [:region :keyword]
   [:oauth-host :string]
   [:base-url :string]])

(m/=> location [:=> [:cat] Location])

(defn read-auth [file]
  (let [f (io/file file)]
    (when (.isFile f)
      (let [auth (json/read-str (slurp f) :key-fn keyword)]
        (when (seq (:refresh_token auth)) auth)))))

(m/=> read-auth [:=> [:cat as/FileLike] [:maybe Credentials]])

(defn- write-auth! [file auth]
  (let [target (.toPath (io/file file))
        tmp (.resolveSibling target (str ".kimi-oauth-" (System/nanoTime) ".tmp"))]
    (try
      (spit (.toFile tmp) (json/write-str auth))
      (Files/setPosixFilePermissions tmp (PosixFilePermissions/fromString "rw-------"))
      (with-open [channel (FileChannel/open tmp
                            (into-array OpenOption [StandardOpenOption/WRITE]))]
        (.force channel true))
      (Files/move tmp target (into-array StandardCopyOption
                                          [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
      (finally (Files/deleteIfExists tmp)))))

(m/=> write-auth! [:=> [:cat as/FileLike Credentials] :boolean])

(defn- post-refresh [host refresh-token]
  (let [request (token/refresh-grant {:token-url (str host "/api/oauth/token")
                                      :client-id client-id}
                                     refresh-token)
        resp (http/post (:url request)
                        {:headers (:headers request)
                         :body (:body request) :throw-exceptions false})]
    (if (= 200 (:status resp))
      (json/read-str (:body resp) :key-fn keyword)
      (throw (ex-info "Kimi token refresh failed." {:error :kimi/refresh-failed
                                                     :status (:status resp)})))))

(m/=> post-refresh [:=> [:cat :string :string] :map])

(def ^:private gate (Object.))

(defn- with-cli-lock [region oauth-dir f]
  ;; proper-lockfile (the CLI) locks ~/.kimi-code/oauth/<slot>.lock as a
  ;; directory. A Java FileChannel lock would NOT coordinate with that CLI.
  ;; The CLI's 5s stale policy requires our heartbeat; do not silently steal
  ;; a lock held by a live CLI.
  (let [root (io/file (or oauth-dir (str (System/getProperty "user.home") "/.kimi-code/oauth")))
        slot (last (str/split (kimi/oauth-key region) #"/"))
        target (.toPath (io/file root (str slot ".lock")))]
    (.mkdirs root)
    (loop [attempt 0]
      (if (try (Files/createDirectory target (make-array java.nio.file.attribute.FileAttribute 0))
               true
               (catch FileAlreadyExistsException _ false))
        (let [alive (atom true)
              heartbeat (future
                          (while @alive
                            (try (Thread/sleep 1000)
                                 (when @alive
                                   (Files/setLastModifiedTime target
                                     (java.nio.file.attribute.FileTime/fromMillis (System/currentTimeMillis))))
                                 (catch Exception _ (reset! alive false)))))]
          (try (f)
               (finally (reset! alive false)
                        (future-cancel heartbeat)
                        (Files/deleteIfExists target))))
        (if (< attempt 120)
          (do (Thread/sleep 500) (recur (inc attempt)))
          (throw (ex-info "Kimi CLI OAuth lock busy." {:error :kimi/lock-busy})))))))

(m/=> with-cli-lock [:=> [:cat :keyword [:maybe :string] as/Fn] :any])

(defn refresh!
  "Re-read under the lock. A concurrent CLI rotation is reused when it has
   changed the refresh token, even when the caller requested a forced refresh."
  ([force?] (refresh! (location) force?))
  ([location force?]
   (refresh! location force? nil))
  ([{:keys [file oauth-host region oauth-dir]} force? previous]
   (locking gate
     (with-cli-lock region oauth-dir
       (fn []
         (let [auth (or (read-auth file)
                        (throw (ex-info "No Kimi Code login. Run `kimi login`."
                                        {:error :kimi/not-logged-in})))
               now (quot (System/currentTimeMillis) 1000)]
           (if (or (and previous (not= (:refresh_token previous) (:refresh_token auth)))
                   (and (not force?) (not (needs-refresh? auth now))))
             auth
             (let [updated (merge-refreshed auth (post-refresh oauth-host (:refresh_token auth)) now)]
               (write-auth! file updated)
               updated))))))))

(def LocationIn
  "The location keys refresh! reads."
  [:map [:file as/FileLike] [:oauth-host :string] [:region :keyword]
   [:oauth-dir {:optional true} [:maybe :string]]])

(m/=> refresh!
  [:function
   [:=> [:cat :any] Credentials]
   [:=> [:cat LocationIn :any] Credentials]
   [:=> [:cat LocationIn :any [:maybe Credentials]] Credentials]])

(defn access!
  ([] (access! (location) false))
  ([location force?]
   (let [auth (or (read-auth (:file location))
                  (throw (ex-info "No Kimi Code login. Run `kimi login`."
                                  {:error :kimi/not-logged-in})))
         fresh (if (or force? (needs-refresh? auth (quot (System/currentTimeMillis) 1000)))
                 (refresh! location force? auth) auth)]
     {:token (:access_token fresh) :base-url (:base-url location)})))

(m/=> access!
  [:function
   [:=> [:cat] [:map [:token [:maybe :string]] [:base-url [:maybe :string]]]]
   [:=> [:cat [:and LocationIn [:map [:base-url {:optional true} [:maybe :string]]]] :any]
    [:map [:token [:maybe :string]] [:base-url [:maybe :string]]]]])
