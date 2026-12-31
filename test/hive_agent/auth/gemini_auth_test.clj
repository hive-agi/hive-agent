;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.auth.gemini-auth-test
  "Facets for the pure half of hive-agent.auth.gemini and hermetic locked
   refresh over a temp file. No real ~/.gemini/oauth_creds.json or endpoint
   is ever touched."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.gemini :as gm]
            [hive-schemas.test :refer [deftrifecta-from-schema]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute PosixFilePermission]
           [java.util Base64]))

(defn- fake-jwt [claims]
  (let [enc #(.encodeToString (.withoutPadding (Base64/getUrlEncoder)) (.getBytes ^String % "UTF-8"))]
    (str (enc "{\"alg\":\"none\"}") "." (enc (json/write-str claims)) ".sig")))

(def ^:private Creds
  [:map
   [:access_token [:or [:enum "access-fixture"] [:enum ""]]]
   [:refresh_token {:optional true} [:enum "refresh-fixture"]]
   [:expiry_date {:optional true} [:or [:int {:min 0 :max 2000000}] :nil]]
   [:expires_at {:optional true} [:or [:int {:min 0 :max 2000}] :nil]]
   [:scope {:optional true} [:enum "openid email"]]])

(deftrifecta-from-schema expires-at-ms
  hive-agent.auth.gemini/expires-at-ms
  {:in        [:cat [:maybe Creds]]
   :out       [:maybe :int]
   :rel       (fn [[c] out]
                (cond
                  (nil? c) (nil? out)
                  (number? (:expiry_date c)) (= out (long (:expiry_date c)))
                  (number? (:expires_at c))
                  (= out (long (if (< (:expires_at c) 1000000000000)
                                 (* 1000 (:expires_at c))
                                 (:expires_at c))))
                  :else (nil? out)))
   :num-tests 200})

(deftrifecta-from-schema needs-refresh?
  hive-agent.auth.gemini/needs-refresh?
  {:in              [:cat Creds [:int {:min 0 :max 2000000}]]
   :out             :boolean
   :rel             (fn [[c now] out]
                      (let [exp (gm/expires-at-ms c)]
                        (= out (or (empty? (:access_token c))
                                   (nil? exp)
                                   (<= exp (+ now gm/refresh-margin-ms))))))
   :classify        (fn [_ out] out)
   :classify-domain #{true false}
   :classify-floor  10
   :num-tests       300})

(def ^:private Client
  [:map
   [:client-id [:enum "client-fixture"]]
   [:client-secret {:optional true} [:or [:enum "secret-fixture"] [:enum ""] :nil]]])

(deftrifecta-from-schema refresh-request
  hive-agent.auth.gemini/refresh-request
  {:in  [:cat :string Client]
   :out [:map
         [:grant_type [:= "refresh_token"]]
         [:refresh_token :string]
         [:client_id :string]
         [:client_secret {:optional true} :string]]
   :rel (fn [[rt {:keys [client-id client-secret]}] out]
          (let [expected (cond-> {:grant_type "refresh_token"
                                  :refresh_token rt
                                  :client_id client-id}
                           (seq client-secret) (assoc :client_secret client-secret))]
            (= out expected)))})

(def ^:private Response
  [:map
   [:access_token [:enum "access-new"]]
   [:expires_in [:int {:min 1 :max 100000}]]
   [:refresh_token {:optional true} [:or [:enum "refresh-new"] :nil]]])

(deftrifecta-from-schema merge-refreshed
  hive-agent.auth.gemini/merge-refreshed
  {:in        [:cat Creds Response [:int {:min 0 :max 2000000000}]]
   :out       [:map
               [:access_token :string]
               [:refresh_token {:optional true} [:maybe :string]]
               [:expiry_date :int]]
   :rel       (fn [[c resp now] out]
                (and (= "access-new" (:access_token out))
                     (= (or (:refresh_token resp) (:refresh_token c)) (:refresh_token out))
                     (= (+ now (* 1000 (:expires_in resp))) (:expiry_date out))
                     (every? (fn [[k v]] (= v (get out k)))
                             (dissoc c :access_token :refresh_token :expiry_date))))
   :num-tests 200})

(deftest jwt-expiry-fallback-works
  (let [tok (fake-jwt {:exp 1700000})]
    (is (= 1700000000 (gm/expires-at-ms {:access_token "a" :id_token tok})))))

(deftest unusable-refresh-response-throws-invalid-refresh
  (doseq [resp [{} {:access_token "a"} {:access_token "" :expires_in 10} {:access_token "a" :expires_in 0}]]
    (is (= :gemini/invalid-refresh
           (:error (ex-data (try (gm/merge-refreshed {} resp 0) (catch Exception e e))))))))

(deftest canonical-token-roundtrip
  (let [creds {:access_token "a" :refresh_token "r" :expiry_date 123000 :scope "openid email" :email "u@x"}
        tok   (gm/oauth-creds->token creds)
        back  (gm/token->oauth-creds tok {:custom "keep"})]
    (is (= "a" (:access-token tok)))
    (is (= ["openid" "email"] (:scopes tok)))
    (is (= "keep" (:custom back)))
    (is (= 123000 (:expiry_date back)))))

(deftest locked-refresh-rotates-file-and-enforces-0600
  (let [dir  (.toFile (Files/createTempDirectory "gemini-auth-test" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file dir "oauth_creds.json")]
    (try
      (spit file (json/write-str {:access_token "old" :refresh_token "r1" :expiry_date 1000 :keep "yes"}))
      (with-redefs [clj-http.lite.client/post
                    (fn [url opts]
                      (is (= gm/token-url url))
                      (is (clojure.string/includes? (:body opts) "client_id=cid-1"))
                      {:status 200
                       :body   (json/write-str {:access_token "fresh" :expires_in 3600})})]
        (let [res (gm/access! {:file file :client-id "cid-1" :project-id "proj-1"} false)
              on-disk (gm/read-auth file)
              perms   (Files/getPosixFilePermissions (.toPath file) (make-array java.nio.file.LinkOption 0))]
          (is (= {:token "fresh" :project-id "proj-1" :endpoint gm/default-endpoint} res))
          (is (= "r1" (:refresh_token on-disk)))
          (is (= "yes" (:keep on-disk)))
          (is (= #{PosixFilePermission/OWNER_READ PosixFilePermission/OWNER_WRITE} perms))))
      (testing "a key-less login wants no project id: discovery is opt-in per call"
        (spit file (json/write-str {:access_token "old" :refresh_token "r1"
                                    :expiry_date (+ (System/currentTimeMillis) 3600000)}))
        (let [calls (atom 0)
              url   (atom nil)]
          (with-redefs [clj-http.lite.client/post
                        (fn [u opts]
                          (reset! url u)
                          (swap! calls inc)
                          (is (= "Bearer old" (get-in opts [:headers "Authorization"])))
                          (is (= {:metadata {:pluginType "GEMINI_CLI"}} (json/read-str (:body opts) :key-fn keyword)))
                          {:status 200 :body (json/write-str {:cloudaicompanionProject "discovered-1"})})]
            (let [res (gm/access! {:file file :endpoint gm/default-endpoint} false)]
              (is (= "discovered-1" (:project-id res)))
              (is (= gm/default-endpoint (:endpoint res)))
              (is (= 1 @calls))
              (is (= (str gm/default-endpoint "/loadCodeAssist") @url)))
            (testing "and it can be turned off"
              (reset! calls 0)
              (is (nil? (:project-id (gm/access! {:file file :project-discovery? false} false))))
              (is (zero? @calls))))))
      (testing "a project id already on the location is not discovered over"
        (let [calls (atom 0)]
          (with-redefs [clj-http.lite.client/post
                        (fn [_ _] (swap! calls inc) {:status 200 :body "{}"})]
            (is (= "proj-given" (:project-id (gm/access! {:file file :project-id "proj-given"} false))))
            (is (zero? @calls)))))
      (testing "missing client-id fails loudly on refresh"
        (spit file (json/write-str {:access_token "old" :refresh_token "r1" :expiry_date 1000}))
        (let [err (try (gm/refresh! {:file file} true) nil (catch clojure.lang.ExceptionInfo e e))]
          (is (= :gemini/missing-oauth-client (:error (ex-data err))))))
      (finally
        (doseq [f (.listFiles dir)] (.delete f))

;; =============================================================================
;; Code Assist project discovery (`loadCodeAssist`)
;; =============================================================================

(deftest load-code-assist-url-is-built-off-the-endpoint
  (is (= "https://x.test/v1internal/loadCodeAssist"
         (gm/load-code-assist-url "https://x.test/v1internal/")))
  (is (= (str gm/default-endpoint "/loadCodeAssist")
         (gm/load-code-assist-url nil))))

(deftest project-id-of-reads-both-shapes-and-falls-back-to-a-tier
  (is (= "p-str" (gm/project-id-of {:cloudaicompanionProject "p-str"})))
  (is (= "p-map" (gm/project-id-of {:cloudaicompanionProject {:id "p-map"}})))
  (is (= "p-tier" (gm/project-id-of {:allowedTiers [{:isDefault true :project "p-def"}
                                                     {:project "p-tier"}]})))
  (is (nil? (gm/project-id-of {})))
  (is (nil? (gm/project-id-of {:allowedTiers [{:isDefault true :project "p-def"}]}))))

(deftest discovery-is-best-effort
  (testing "a non-2xx answers nil rather than throwing"
    (with-redefs [clj-http.lite.client/post (fn [_ _] {:status 500 :body "boom"})]
      (is (nil? (gm/discover-project-id "tok" gm/default-endpoint)))))
  (testing "a transport failure answers nil too"
    (with-redefs [clj-http.lite.client/post (fn [_ _] (throw (java.io.IOException. "down")))]
      (is (nil? (gm/discover-project-id "tok" gm/default-endpoint)))))
  (testing "a blank token sends nothing"
    (let [calls (atom 0)]
      (with-redefs [clj-http.lite.client/post (fn [_ _] (swap! calls inc) {})]
        (is (nil? (gm/discover-project-id " " gm/default-endpoint)))
        (is (zero? @calls))))))

;; =============================================================================
;; The no-credential message names both ways to supply one
;; =============================================================================

(deftest a-missing-login-names-the-file-and-both-key-variables
  (let [dir  (.toFile (Files/createTempDirectory "gemini-no-login" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file dir "oauth_creds.json")]
    (try
      (let [err (try (gm/access! {:file file} false) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some? err))
        (is (= :gemini/not-logged-in (:error (ex-data err))))
        (is (re-find #"oauth_creds\.json" (ex-message err)))
        (is (re-find #"GEMINI_API_KEY" (ex-message err)))
        (is (re-find #"GOOGLE_API_KEY" (ex-message err)))
        (is (= ["GEMINI_API_KEY" "GOOGLE_API_KEY"] (:env (ex-data err)))))
      (finally
        (doseq [f (.listFiles dir)] (.delete f))
        (.delete dir)))))
        (.delete dir)))))
