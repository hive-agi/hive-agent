(ns hive-agent.auth.token-exchanger-test
  "ITokenExchanger tests — parser pure tests + HTTP with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [clj-http.lite.client :as http]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Pure parsing
;; =============================================================================

(deftest parse-success
  (testing "Standard happy-path response"
    (let [body "{\"access_token\":\"a\",\"refresh_token\":\"r\",\"expires_in\":3600,\"scope\":\"u:p u:i\",\"subscription_type\":\"max\"}"
          res  (tx/parse-token-response body nil 1000)]
      (is (r/ok? res))
      (let [creds (:ok res)]
        (is (= "a" (:accessToken creds)))
        (is (= "r" (:refreshToken creds)))
        (is (= (+ 1000 (* 3600 1000)) (:expiresAt creds)))
        (is (= ["u:p" "u:i"] (:scopes creds)))
        (is (= "max" (:subscriptionType creds)))))))

(deftest parse-uses-prior-refresh-when-omitted
  (testing "Server omits refresh_token → use prior"
    (let [body "{\"access_token\":\"new\",\"expires_in\":7200}"
          res  (tx/parse-token-response body "old-refresh" 0)]
      (is (= "old-refresh" (-> res :ok :refreshToken))))))

(deftest parse-defaults-expiry-when-omitted
  (testing "expires_in absent → fallback 3600s"
    (let [body "{\"access_token\":\"a\"}"
          res  (tx/parse-token-response body nil 0)]
      (is (= (* 3600 1000) (-> res :ok :expiresAt))))))

(deftest parse-rejects-missing-access-token
  (let [res (tx/parse-token-response "{\"refresh_token\":\"r\"}" nil 0)]
    (is (r/err? res))
    (is (= :token/parse-failed (:error res)))))

(deftest parse-rejects-malformed-json
  (let [res (tx/parse-token-response "not json" nil 0)]
    (is (r/err? res))))

;; =============================================================================
;; HTTP wire — with-redefs to fake clj-http
;; =============================================================================

(defn ^:private mock-200 [body-str]
  (fn [_url _opts] {:status 200 :body body-str}))

(defn ^:private mock-status [status body-str]
  (fn [_url _opts] {:status status :body body-str}))

(deftest exchange-code!-happy
  (with-redefs [http/post (mock-200
                           "{\"access_token\":\"X\",\"refresh_token\":\"R\",\"expires_in\":600}")]
    (let [ex   (tx/default-exchanger "https://t.test/oauth/token")
          res  (tx/exchange-code! ex {:code "the-code"
                                      :verifier "V"
                                      :client-id "C"
                                      :redirect-uri "http://localhost:8/callback"
                                      :now-millis 5000})]
      (is (r/ok? res))
      (is (= "X" (-> res :ok :accessToken))))))

(deftest exchange-code!-non-2xx-is-err
  (with-redefs [http/post (mock-status 401 "Unauthorized")]
    (let [res (tx/exchange-code! (tx/default-exchanger)
                                 {:code "C" :verifier "V" :client-id "X"
                                  :redirect-uri "U" :now-millis 0})]
      (is (r/err? res))
      (is (= :token/http-failed (:error res))))))

(deftest refresh!-happy
  (with-redefs [http/post (mock-200
                           "{\"access_token\":\"NEW\",\"expires_in\":3600}")]
    (let [res (tx/refresh! (tx/default-exchanger)
                           {:refresh-token "old-r" :client-id "C" :now-millis 100})]
      (is (r/ok? res))
      (is (= "NEW" (-> res :ok :accessToken)))
      ;; Prior refresh-token preserved when server doesn't rotate
      (is (= "old-r" (-> res :ok :refreshToken))))))

(deftest stub-exchanger-records-calls
  (testing "Stub captures params + returns predetermined results"
    (let [stub (tx/stub-exchanger
                {:exchange (r/ok {:accessToken "exch-A"})
                 :refresh  (r/ok {:accessToken "ref-A"})})]
      (let [r1 (tx/exchange-code! stub {:code "C1" :verifier "V"
                                        :client-id "X" :redirect-uri "U"
                                        :now-millis 1})]
        (is (= "exch-A" (-> r1 :ok :accessToken)))
        (is (= "C1" (-> stub :seen-atom deref :exchange :code))))
      (let [r2 (tx/refresh! stub {:refresh-token "RT" :client-id "X" :now-millis 2})]
        (is (= "ref-A" (-> r2 :ok :accessToken)))
        (is (= "RT" (-> stub :seen-atom deref :refresh :refresh-token)))))))
