(ns hive-agent.auth.login-e2e-test
  "End-to-end integration test for hive-agent OAuth.

   Drives a *real* JdkHttpServerListener and a *real*
   ClaudeAiTokenExchanger against an in-process stub token server.
   No mocks below the protocol seams. Single JVM, no network egress,
   ephemeral ports.

   Stratified per CPPB and
   Stratified Design. Sections below mark the
   layer for each block:

     Collect    — free-port allocation, stub-server lifecycle, tmpfile
     Promote    — fixed code + expected token-payload + flow shape
     Pipeline   — synthetic browser drives loopback callback, login! runs
     Boundary   — outcome assertion + side-effect contract (file + events)

   Why this exists: login_test stubs every protocol; pkce_test only
   covers Layer 1 (pure); auth_code_listener_test covers only Layer 3.
   This test verifies the full stack actually composes — the contract
   between layers cannot drift in production without breaking here."
  (:require [clj-http.lite.client :as http]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.auth.auth-code-listener :as acl]
            [hive-agent.auth.browser :as br]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.events :as fx]
            [hive-agent.auth.login :as login]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-dsl.result :as r])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress URLDecoder URLEncoder]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent Executors]))

;; =============================================================================
;; Observer fixture — capture state-entered events for assertions.
;; Lives at the Boundary stratum: it observes effects without performing them.
;; =============================================================================

(def ^:private captured-events (atom []))

(use-fixtures :each
  (fn [f]
    (reset! captured-events [])
    (let [prev (fx/set-observer!
                (fn [evt] (swap! captured-events conj evt)))]
      (try (f) (finally (fx/set-observer! prev))))))

;; =============================================================================
;; Collect — raw test inputs (effectful leaves at the test edge)
;; =============================================================================

(defn ^:private free-port
  "Bind an ephemeral port, close, return the number. Stub servers below
   pass 0 to the JDK and let the OS pick — we use this only for callers
   that need to know the port up front."
  []
  (with-open [s (java.net.ServerSocket. 0)]
    (.getLocalPort s)))

(defn ^:private parse-query-params
  "Decode a query string into {string string}."
  [^String q]
  (if (or (nil? q) (str/blank? q))
    {}
    (into {} (for [pair (str/split q #"&") :when (seq pair)
                   :let [[k v] (str/split pair #"=" 2)]]
               [(URLDecoder/decode k "UTF-8")
                (URLDecoder/decode (or v "") "UTF-8")]))))

(defn ^:private read-request-body ^String [^HttpExchange ex]
  (slurp (.getRequestBody ex)))

(defn ^:private send-response! [^HttpExchange ex ^long status ^String body]
  (let [bs (.getBytes body "UTF-8")]
    (.add (.getResponseHeaders ex) "Content-Type" "application/json")
    (.sendResponseHeaders ex status (alength bs))
    (with-open [os (.getResponseBody ex)]
      (.write os bs))))

(defn ^:private start-stub-token-server!
  "Bind a JdkHttpServer that handles POST `path` with a configurable
   JSON response. Records each request's form-encoded body in `:hits`.
   Returns {:port :url :hits :stop!}."
  [{:keys [path response-payload]
    :or {path "/oauth/token"}}]
  (let [server   (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        executor (Executors/newSingleThreadExecutor)
        hits     (atom [])]
    (.createContext server path
                    (reify HttpHandler
                      (handle [_ ex]
                        (let [^HttpExchange ex ex
                              body (read-request-body ex)]
                          (swap! hits conj (parse-query-params body))
                          (send-response! ex 200 (json/write-str response-payload))))))
    (.setExecutor server executor)
    (.start server)
    (let [port (.getPort (.getAddress server))]
      {:port  port
       :url   (str "http://127.0.0.1:" port path)
       :hits  hits
       :stop! (fn []
                (try (.stop server 0) (catch Exception _))
                (try (.shutdownNow executor) (catch Exception _)))})))

(defn ^:private tmpfile-credential-path []
  (let [tmp (Files/createTempFile "hive-agent-e2e-creds" ".json"
                                  (make-array FileAttribute 0))]
    (.toString tmp)))

;; =============================================================================
;; Promote — shape resources + expectations
;; =============================================================================

(def ^:private fixed-code "fixed-auth-code-for-e2e")

(def ^:private fake-token-payload
  {:access_token       "AT-stub"
   :refresh_token      "RT-stub"
   :expires_in         3600
   :scope              "user:profile user:inference"
   :subscription_type  "max"
   :rate_limit_tier    "tier1"})

(def ^:private expected-fsm-state-sequence
  "States emitted via :auth.flow/state-entered for the happy path.
   The :hive-agent.auth.fsm/* keywords match the with-trace wrapper's
   `state-id` argument inside fsm.clj."
  [:hive-agent.auth.fsm/start
   :hive-agent.auth.fsm/listening
   :hive-agent.auth.fsm/launching
   :hive-agent.auth.fsm/awaiting-callback
   :hive-agent.auth.fsm/exchanging
   :hive-agent.auth.fsm/persisting
   :hive-agent.auth.fsm/cleanup])

;; =============================================================================
;; Pipeline — synthetic browser orchestrates the loopback round-trip
;; =============================================================================

(defn ^:private http-get!
  "Fire a GET via clj-http.lite. Errors are swallowed — the listener
   may have already kicked the connection (HttpServer.stop(0) does not
   wait for in-flight exchanges) by the time the body finishes reading.
   What we care about is that `deliver` happened on the listener side;
   the FSM proves that by returning :login/ok."
  [^String url]
  (try
    (http/get url {:throw-exceptions false})
    (catch Exception e
      {:exception (.getMessage e)})))

(defrecord SyntheticBrowserOpener [code redirect-fired]
  br/IBrowserOpener
  (open! [_ authorize-url]
    (future
      (try
        (let [[_ q]        (str/split authorize-url #"\?" 2)
              params       (parse-query-params q)
              redirect-uri (get params "redirect_uri")
              state        (get params "state")
              cb-url       (str redirect-uri
                                "?code="  (URLEncoder/encode code "UTF-8")
                                "&state=" (URLEncoder/encode state "UTF-8"))]
          (http-get! cb-url)
          (deliver redirect-fired {:cb-url cb-url}))
        (catch Throwable t
          (deliver redirect-fired {:error (.getMessage t)}))))
    (r/ok authorize-url)))

(defn ^:private synthetic-browser
  "Construct a browser opener that, when given an authorize URL,
   parses redirect_uri+state from the query string and asynchronously
   GETs the loopback callback with `code` + the round-tripped state."
  [code]
  (->SyntheticBrowserOpener code (promise)))

;; =============================================================================
;; Boundary — full e2e assertions
;; =============================================================================

(deftest e2e-happy-path-real-listener-real-exchanger
  (let [stub (start-stub-token-server! {:response-payload fake-token-payload})]
    (try
      (let [creds-path  (tmpfile-credential-path)
            store       (cs/file-credential-store {:path creds-path})
            browser     (synthetic-browser fixed-code)
            outcome     (login/login!
                         {:flow         :claude-ai
                          :authorize-url "http://example.invalid/oauth/authorize"
                          ;; ^ never visited — synthetic browser parses
                          ;;   the URL string instead of HTTP-GETing it
                          :listener     (acl/default-listener)
                          :browser      browser
                          :exchanger    (tx/default-exchanger (:url stub))
                          :store        store
                          :timeout-ms   10000})]
        (testing "Outcome is :login/ok with stub-token credentials"
          (is (login/ok-outcome? outcome))
          (is (= "AT-stub" (-> outcome :credentials :accessToken)))
          (is (= "RT-stub" (-> outcome :credentials :refreshToken))))

        (testing "Stub token server received an authorization_code grant
                  carrying the auth code + a PKCE verifier"
          (let [hits @(:hits stub)]
            (is (= 1 (count hits)) "exactly one token exchange")
            (is (= "authorization_code" (get (first hits) "grant_type")))
            (is (= fixed-code (get (first hits) "code")))
            (is (string? (get (first hits) "code_verifier")))
            (is (= 43 (count (get (first hits) "code_verifier")))
                "verifier round-trips at base64url(32-byte) length")))

        (testing "Synthetic browser fired the loopback GET"
          ;; Wait at most 2s for the future to deliver — in practice ~ms.
          (let [delivered (deref (:redirect-fired browser) 2000 :timeout)]
            (is (not= :timeout delivered) "browser future settled")
            (is (string? (:cb-url delivered)))
            (is (str/includes? (:cb-url delivered) "/callback?"))))

        (testing "Credentials persisted to tmpfile under :claudeAiOauth"
          (let [persisted (-> creds-path slurp (json/read-str :key-fn keyword))]
            (is (= "AT-stub" (-> persisted :claudeAiOauth :accessToken)))
            (is (= "RT-stub" (-> persisted :claudeAiOauth :refreshToken)))
            (is (some? (-> persisted :claudeAiOauth :expiresAt)))))

        (testing "Observer captured the FSM state-entered sequence in order"
          (let [states (->> @captured-events
                            (filter #(= :auth.flow/state-entered (:event %)))
                            (map (comp :state :payload)))]
            (is (= expected-fsm-state-sequence states))))

        (testing "Lifecycle events fired (scope-policy-resolved, code-received,
                  exchanged, persisted, completed)"
          (let [evt-types (set (map :event @captured-events))]
            (is (contains? evt-types :auth.flow/scope-policy-resolved))
            (is (contains? evt-types :auth.flow/code-received))
            (is (contains? evt-types :auth.flow/exchanged))
            (is (contains? evt-types :auth.flow/persisted))
            (is (contains? evt-types :auth.flow/completed))
            (is (not (contains? evt-types :auth.flow/failed)))))

        (testing "scope-policy-resolved payload reflects the resolved sugar key"
          (let [payload (->> @captured-events
                             (filter #(= :auth.flow/scope-policy-resolved (:event %)))
                             first
                             :payload)]
            (is (= :claude-ai  (:provider payload)))
            (is (= :scope/full (:policy payload)))
            (is (= 3           (count (:scopes payload))))
            (is (= :claude-ai  (:flow payload))))))
      (finally
        ((:stop! stub))))))

(deftest e2e-token-endpoint-failure-classifies-as-login-error
  (testing "Real exchanger receives a 401 from the stub token endpoint;
            outcome must be :login/error :token/http-failed,
            and :auth.flow/failed must fire."
    (let [stub-401 {:port  (free-port)
                    :url   nil
                    :hits  (atom [])
                    :stop! (constantly nil)}
          ;; Build a 401-returning stub directly — distinct from the happy path
          server   (HttpServer/create (InetSocketAddress. "127.0.0.1" (:port stub-401)) 0)
          executor (Executors/newSingleThreadExecutor)]
      (.createContext server "/oauth/token"
                      (reify HttpHandler
                        (handle [_ ex]
                          (send-response! ^HttpExchange ex 401 "{\"error\":\"unauthorized\"}"))))
      (.setExecutor server executor)
      (.start server)
      (try
        (let [token-url   (str "http://127.0.0.1:" (:port stub-401) "/oauth/token")
              creds-path  (tmpfile-credential-path)
              store       (cs/file-credential-store {:path creds-path})
              browser     (synthetic-browser "any-code")
              outcome     (login/login!
                           {:flow         :claude-ai
                            :authorize-url "http://example.invalid/oauth/authorize"
                            :listener     (acl/default-listener)
                            :browser      browser
                            :exchanger    (tx/default-exchanger token-url)
                            :store        store
                            :timeout-ms   10000})]
          (is (= :login/error (:adt/variant outcome)))
          (is (= :token/http-failed (:reason outcome)))
          (let [evt-types (set (map :event @captured-events))]
            (is (contains? evt-types :auth.flow/failed))
            (is (not (contains? evt-types :auth.flow/completed)))))
        (finally
          (.stop server 0)
          (.shutdownNow executor))))))
