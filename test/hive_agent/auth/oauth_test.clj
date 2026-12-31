(ns hive-agent.auth.oauth-test
  "Tests for OAuth token management."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.auth.oauth :as oauth]))

;; Clear cache between tests
(use-fixtures :each (fn [f] (oauth/clear-cache!) (f)))

(deftest test-token-expired?
  (testing "Token with past expiresAt is expired"
    (is (true? (oauth/token-expired?
                {:expiresAt (- (System/currentTimeMillis) 1000)}))))

  (testing "Token expiring within grace period is expired"
    (is (true? (oauth/token-expired?
                {:expiresAt (+ (System/currentTimeMillis) (* 2 60 1000))}))))

  (testing "Token with future expiresAt is not expired"
    (is (false? (oauth/token-expired?
                 {:expiresAt (+ (System/currentTimeMillis) (* 60 60 1000))}))))

  (testing "Token with nil expiresAt is expired"
    (is (true? (oauth/token-expired? {:expiresAt nil}))))

  (testing "Token with no expiresAt is expired"
    (is (true? (oauth/token-expired? {})))))

(deftest test-read-credentials
  (testing "returns nil or a well-formed credential map, and never throws"
    ;; The :test alias sandboxes user.home to /tmp/hive-agent-test-home so no
    ;; test can reach the REAL ~/.claude/.credentials.json (a live refresh
    ;; ROTATES the refresh token and logs Claude Code out — incident
    ;; 2026-07-16). Under that sandbox read-credentials returns nil, so the
    ;; previous `(when creds ...)` body ran ZERO assertions and kaocha failed
    ;; it. This states the contract that holds in BOTH branches.
    (let [creds (oauth/read-credentials)]
      (is (or (nil? creds) (map? creds))
          "read-credentials must return nil or a map")
      (when creds
        (is (string? (:accessToken creds)))
        (is (number? (:expiresAt creds)))
        (is (contains? creds :subscriptionType))))))

(deftest test-auth-header
  (testing "returns nil or a bearer header, and never throws"
    ;; Same sandbox reasoning as test-read-credentials: with no credentials
    ;; reachable this returns nil, so the assertion must hold on that branch too.
    (let [header (oauth/auth-header)]
      (is (or (nil? header) (map? header))
          "auth-header must return nil or a header map")
      (when header
        (is (contains? header "Authorization"))
        (is (.startsWith ^String (get header "Authorization") "Bearer "))))))
