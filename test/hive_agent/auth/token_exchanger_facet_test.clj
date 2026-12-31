(ns hive-agent.auth.token-exchanger-facet-test
  "Facets for hive-agent.auth.token-exchanger: token->credentials from its
   contract, and a golden over parse-token-response on fixture bodies. The
   HTTP exchanger is never driven; only the stub is."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-dsl.result :as r]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(deftrifecta-from-schema token->credentials
  hive-agent.auth.token-exchanger/token->credentials
  {:in        [:cat tx/CanonicalToken [:int {:min 0 :max 2000000000000}]]
   :out       tx/TokenCredentials
   :rel       (fn [[tok now] out]
                (and (= (:access-token tok) (:accessToken out))
                     (= (:refresh-token tok) (:refreshToken out))
                     ;; the server's expiry, else one hour from NOW
                     (= (or (:expires-at-ms tok) (+ now 3600000)) (:expiresAt out))
                     (= (get-in tok [:extra :subscription_type]) (:subscriptionType out))))
   :num-tests 200})

(def ^:private bodies
  "Fixture token-endpoint bodies, one per branch of the parse."
  {:full      "{\"access_token\":\"access-fixture\",\"refresh_token\":\"refresh-fixture\",\"expires_in\":3600,\"scope\":\"user:inference user:profile\",\"subscription_type\":\"max\",\"rate_limit_tier\":\"tier-fixture\"}"
   :no-rotate "{\"access_token\":\"access-fixture\",\"expires_in\":60}"
   :no-expiry "{\"access_token\":\"access-fixture\"}"
   :oauth-err "{\"error\":\"invalid_grant\",\"error_description\":\"fixture\"}"
   :no-token  "{\"token_type\":\"Bearer\"}"
   :not-json  "<html>"})

(deftest-golden parse-token-response-over-fixture-bodies
  "test/golden/auth/parse-token-response.edn"
  (into (sorted-map)
        (for [[k body] bodies]
          [k (tx/parse-token-response body "refresh-prior" 1000)])))

(deftest the-stub-exchanger-answers-its-results-and-records-params
  (let [s (tx/stub-exchanger {:exchange (r/ok {:accessToken "access-fixture"})})]
    (is (= (r/ok {:accessToken "access-fixture"}) (tx/exchange-code! s {:code "code-fixture"})))
    (is (= (r/ok {}) (tx/refresh! s {:refresh-token "refresh-fixture"})))
    (is (= {:exchange {:code "code-fixture"} :refresh {:refresh-token "refresh-fixture"}}
           @(:seen-atom s)))))
