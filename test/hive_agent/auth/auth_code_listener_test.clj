(ns hive-agent.auth.auth-code-listener-test
  "Listener tests — pure parsing + a real loopback round-trip."
  (:require [clojure.test :refer [deftest is testing]]
            [clj-http.lite.client :as http]
            [hive-agent.auth.auth-code-listener :as acl]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Pure parsing — no I/O
;; =============================================================================

(deftest parse-query-edges
  (is (= {} (acl/parse-query-string nil)))
  (is (= {} (acl/parse-query-string "")))
  (is (= {"a" "1"} (acl/parse-query-string "a=1")))
  (is (= {"a" "1" "b" "2"} (acl/parse-query-string "a=1&b=2")))
  (is (= {"a" ""} (acl/parse-query-string "a")))
  (is (= {"a" " b"} (acl/parse-query-string "a=%20b"))))

(deftest classify-callback-paths
  (testing "Provider error wins over missing code"
    (let [r (acl/classify-callback {"error" "access_denied"
                                    "error_description" "user said no"}
                                   "the-state")]
      (is (r/err? r))
      (is (= :auth.callback/provider-error (:error r)))
      (is (= "access_denied" (:provider-error r)))))
  (testing "Missing code"
    (let [r (acl/classify-callback {"state" "the-state"} "the-state")]
      (is (r/err? r))
      (is (= :auth.callback/missing-code (:error r)))))
  (testing "State mismatch"
    (let [r (acl/classify-callback {"code" "C" "state" "wrong"} "right")]
      (is (r/err? r))
      (is (= :auth.callback/state-mismatch (:error r)))))
  (testing "Happy path"
    (let [r (acl/classify-callback {"code" "C" "state" "S"} "S")]
      (is (r/ok? r))
      (is (= {:code "C" :state "S"} (:ok r))))))

;; =============================================================================
;; Real loopback round-trip — fast, in-process
;; =============================================================================

(deftest listener-real-loopback
  (testing "Listener binds, accepts callback, returns code"
    (let [listener (acl/default-listener)
          start    (acl/start! listener {:expected-state "ABC"
                                         :timeout-ms     5000})]
      (is (r/ok? start))
      (let [{:keys [port await-fn stop-fn]} (:ok start)
            url (str "http://localhost:" port "/callback?code=the-code&state=ABC")]
        (try
          (let [resp (http/get url {:throw-exceptions false})]
            (is (= 200 (:status resp))))
          (let [delivered (await-fn)]
            (is (r/ok? delivered))
            (is (= {:code "the-code" :state "ABC"} (:ok delivered))))
          (finally
            (stop-fn)))))))

(deftest listener-state-mismatch-rejects
  (testing "Wrong state → 400 to browser AND err delivered to await-fn"
    (let [listener (acl/default-listener)
          {:keys [port await-fn stop-fn]} (:ok (acl/start! listener
                                                           {:expected-state "GOOD"
                                                            :timeout-ms     5000}))]
      (try
        (let [resp (http/get (str "http://localhost:" port
                                  "/callback?code=C&state=BAD")
                             {:throw-exceptions false})]
          (is (= 400 (:status resp))))
        (let [delivered (await-fn)]
          (is (r/err? delivered))
          (is (= :auth.callback/state-mismatch (:error delivered))))
        (finally
          (stop-fn))))))

(deftest listener-timeout
  (testing "await-fn returns timeout err when no callback arrives"
    (let [listener (acl/default-listener)
          {:keys [await-fn stop-fn]} (:ok (acl/start! listener
                                                      {:expected-state "X"
                                                       :timeout-ms     200}))]
      (try
        (let [delivered (await-fn)]
          (is (r/err? delivered))
          (is (= :auth.callback/timeout (:error delivered)))
          (is (= 200 (:after-ms delivered))))
        (finally
          (stop-fn))))))

(deftest stop-is-idempotent
  (let [listener (acl/default-listener)
        handle   (:ok (acl/start! listener {:expected-state "X" :timeout-ms 1000}))]
    (is (r/ok? (acl/stop! listener handle)))
    (is (r/ok? (acl/stop! listener handle)))))
