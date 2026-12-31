(ns hive-agent.auth.mcp-tool-test
  "MCP tool wrapper tests — dispatcher + outcome shaping.

   Real login! is exercised end-to-end in login_test (with stubs).
   Here we verify the wire shim: command routing, error responses,
   outcome → MCP response classification."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.auth.events :as fx]
            [hive-agent.auth.login :as login]
            [hive-agent.auth.mcp-tool :as mt]
            [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :as r]
            [hive-agent.auth.profile :as profile]
            [hive-agent.auth.credential-store :as cs]))

(use-fixtures :each
  (fn [f]
    (let [prev (fx/set-observer! (fn [_] nil))]
      (try (f) (finally (fx/set-observer! prev))))))

;; =============================================================================
;; Dispatcher
;; =============================================================================

(deftest unknown-command-returns-error-response
  (let [resp (mt/handle-auth {:command "made-up"})]
    (is (true? (:isError resp)))
    (is (.contains ^String (:text resp) ":auth/unknown-command"))))

(deftest exception-in-handler-becomes-error-response
  (with-redefs [mt/handle-status (fn [_] (throw (ex-info "boom" {:foo :bar})))]
    (let [resp (mt/handle-auth {:command "status"})]
      (is (true? (:isError resp)))
      (is (.contains ^String (:text resp) ":auth/exception")))))

;; =============================================================================
;; flows command
;; =============================================================================

(deftest flows-lists-known-flows
  (let [resp (mt/handle-auth {:command "flows"})
        text (:text resp)]
    (is (.contains ^String text ":claude-ai"))
    (is (.contains ^String text ":console"))
    (is (.contains ^String text ":default"))
    (testing "Inference-only sugar keys appear after the (provider × policy) refactor"
      (is (.contains ^String text ":claude-ai-inference-only"))
      (is (.contains ^String text ":console-inference-only")))))

;; =============================================================================
;; status command — redacts token bytes
;; =============================================================================

(deftest status-redacts-access-token
  ;; variadic stubs: handle-status passes the profile arg — 0-arity redefs
  ;; threw ArityException and the tests failed on the error response
  (with-redefs [profile/read-active-profile (fn [] "default")
                hive-agent.auth.oauth/get-access-token (fn [& _] "supersecrettoken-12345")
                hive-agent.auth.oauth/read-credentials (fn [& _]
                                                         {:accessToken "supersecrettoken-12345"
                                                          :expiresAt   99999
                                                          :scopes ["a:b"]
                                                          :subscriptionType "max"})]
    (let [resp (mt/handle-auth {:command "status"})
          text (:text resp)]
      (is (.contains ^String text ":authenticated? true"))
      (is (.contains ^String text "supersec..."))
      (is (not (.contains ^String text "supersecrettoken-12345"))))))

(deftest status-when-no-token
  (with-redefs [profile/read-active-profile (fn [] "default")
                hive-agent.auth.oauth/get-access-token (fn [& _] nil)
                hive-agent.auth.oauth/read-credentials (fn [& _] nil)]
    (let [resp (mt/handle-auth {:command "status"})
          text (:text resp)]
      (is (.contains ^String text ":authenticated? false"))
      (is (.contains ^String text ":access-token-prefix nil")))))

;; =============================================================================
;; login command — stub login/login! and verify outcome → response classification
;; =============================================================================

(deftest login-ok-shape
  (with-redefs [login/login! (fn [_opts]
                               (login/login-outcome
                                :login/ok
                                {:credentials {:accessToken     "abcd1234efgh"
                                               :refreshToken    "rt"
                                               :expiresAt       111
                                               :scopes          ["a"]
                                               :subscriptionType "max"}}))]
    (let [resp (mt/handle-auth {:command "login"})
          text (:text resp)]
      (is (not (:isError resp)))
      (is (.contains ^String text ":status :ok"))
      (is (.contains ^String text "abcd1234..."))
      ;; full token never leaks
      (is (not (.contains ^String text "abcd1234efgh"))))))

(deftest login-timeout-shape
  (with-redefs [login/login! (fn [_opts]
                               (login/login-outcome
                                :login/timeout {:after-ms 250}))]
    (let [resp (mt/handle-auth {:command "login"})]
      (is (true? (:isError resp)))
      (is (.contains ^String (:text resp) ":auth/timeout"))
      (is (.contains ^String (:text resp) ":after-ms 250")))))

(deftest login-cancelled-shape
  (with-redefs [login/login! (fn [_opts]
                               (login/login-outcome
                                :login/cancelled {:reason "access_denied"}))]
    (let [resp (mt/handle-auth {:command "login"})]
      (is (true? (:isError resp)))
      (is (.contains ^String (:text resp) ":auth/cancelled")))))

(deftest login-error-shape
  (with-redefs [login/login! (fn [_opts]
                               (login/login-outcome
                                :login/error {:reason :token/http-failed
                                              :details {:status 401}}))]
    (let [resp (mt/handle-auth {:command "login"})]
      (is (true? (:isError resp)))
      (is (.contains ^String (:text resp) ":token/http-failed")))))

(deftest login-options-passed-through
  (let [seen (atom nil)]
    (with-redefs [login/login! (fn [opts]
                                 (reset! seen opts)
                                 (login/login-outcome :login/ok {:credentials {}}))]
      (mt/handle-auth {:command "login"
                       :flow "console"
                       :timeout_ms 5000})
      (is (= :console (:flow @seen)))
      (is (= 5000 (:timeout-ms @seen))))))

(deftest login-authorize-url-and-client-id-passed-through
  (let [seen (atom nil)]
    (with-redefs [login/login! (fn [opts]
                                 (reset! seen opts)
                                 (login/login-outcome :login/ok {:credentials {}}))]
      (mt/handle-auth {:command "login"
                       :authorize_url "https://x.test/oauth/authorize"
                       :client_id     "alt-client"})
      (is (= "https://x.test/oauth/authorize" (:authorize-url @seen)))
      (is (= "alt-client" (:client-id @seen))))))

(deftest login-inference-only-flow-passed-through
  (testing "MCP wire shim accepts the new :claude-ai-inference-only sugar
            key and threads it untouched into login!"
    (let [seen (atom nil)]
      (with-redefs [login/login! (fn [opts]
                                   (reset! seen opts)
                                   (login/login-outcome :login/ok {:credentials {}}))]
        (mt/handle-auth {:command "login"
                         :flow    "claude-ai-inference-only"})
        (is (= :claude-ai-inference-only (:flow @seen)))))))

;; =============================================================================
;; logout command — success + failure shaping
;; =============================================================================

(deftest logout-success-shape
  (testing "Successful wipe is reported as :status :logged-out"
    ;; stub the seam handle-logout ACTUALLY uses — a redef of login/logout!
    ;; here once let the real cs/wipe! erase ~/.claude/.credentials.json
    ;; (incident 2026-07-16: every suite run logged Claude Code out)
    (with-redefs [profile/active-store       (fn [] ::stub-store)
                  profile/read-active-profile (fn [] "default")
                  cs/wipe!                    (fn [_store] (r/ok nil))]
      (let [resp (mt/handle-auth {:command "logout"})]
        (is (not (:isError resp)))
        (is (.contains ^String (:text resp) ":status :logged-out"))))))

(deftest logout-failure-shape
  (testing "Wipe failure surfaces as :auth/logout-failed isError response"
    (with-redefs [profile/active-store (fn [] ::stub-store)
                  cs/wipe!             (fn [_store]
                                         (r/err :credential-store/wipe-failed
                                                {:path "/some/path"}))]
      (let [resp (mt/handle-auth {:command "logout"})]
        (is (true? (:isError resp)))
        (is (.contains ^String (:text resp) ":auth/logout-failed"))))))
