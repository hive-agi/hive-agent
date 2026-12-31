(ns hive-agent.llm.errors-contract-test
  "Trifectas from the registered contracts of hive-agent.llm.errors, and its
   coverage gate."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.errors :as errors]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private GenError
  "Error maps across the three tiers: status, body/message text, exception."
  [:map
   [:status {:optional true} [:maybe [:enum 200 400 401 403 413 429 500 502 503 529]]]
   [:body {:optional true} [:maybe [:enum "prompt is too long" "rate limit exceeded" "fine" ""]]]
   [:message {:optional true} [:maybe [:enum "Too many tokens" "connection refused"
                                       "throttled" "nothing to see"]]]])

(def ^:private builtin-types
  #{:context-overflow :rate-limited :overloaded :auth :unknown})

(deftrifecta-from-schema classify-error
  hive-agent.llm.errors/classify-error
  {:in          GenError
   :out         errors/Classification
   :rel         (fn [e {t :error/type}]
                  (and (contains? builtin-types t)
                       (case (:status e)
                         429 (= :rate-limited t)
                         413 (= :context-overflow t)
                         (401 403) (= :auth t)
                         true)))
   :golden-path "test/golden/llm/errors-classify-error.edn"
   :num-tests   300})

(deftrifecta-from-schema retryable
  hive-agent.llm.errors/retryable?
  {:in          GenError
   :out         :boolean
   :rel         (fn [e r] (= r (contains? #{:rate-limited :overloaded}
                                         (:error/type (errors/classify-error e)))))
   :golden-path "test/golden/llm/errors-retryable.edn"
   :num-tests   200})

(deftrifecta-from-schema rate-limit-guidance
  hive-agent.llm.errors/rate-limit-guidance
  {:in          [:cat
                 ;; mostly rate limits, so the guidance (and a dropped key) shows
                 [:or [:map [:status [:= 429]]]
                  [:map [:status [:enum 503 529]] [:body [:= "rate limit exceeded"]]]
                  [:map [:message [:= "too many requests"]]]
                  GenError]
                 [:maybe [:map [:hasExtraUsageEnabled {:optional true} [:maybe :boolean]]
                                       [:subscriptionType {:optional true} [:enum "max" "pro"]]]]]
   :out         [:maybe errors/Guidance]
   :rel         (fn [[e creds] g]
                  (if (= :rate-limited (:error/type (errors/classify-error e)))
                    (= (:state g) (case (:hasExtraUsageEnabled creds)
                                    true :extra-usage-active
                                    false :extra-usage-disabled
                                    :unknown))
                    (nil? g)))
   :golden-path "test/golden/llm/errors-rate-limit-guidance.edn"
   :num-tests   200})

(deftest predicates-and-rules
  (testing "a pre-classified type rides through; custom rules win over built-ins"
    (is (= {:error/type :premature-stop} (errors/classify-error {:error/type :premature-stop})))
    (is (true? (errors/retryable? {:error/type :premature-stop})))
    (is (= {:error/type :retryable-custom :error/label "quota"}
           (errors/classify-error {:status 400 :body "quota gone"}
                                  [{:status 400 :error-pattern "quota" :label "quota"}]))))
  (testing "an exception message is the last tier"
    (is (true? (errors/context-overflow? {:exception (ex-info "input is too long" {})}))))
  (testing "auth"
    (is (true? (errors/auth-error? {:status 401})))
    (is (false? (errors/auth-error? {:status 500})))))

(deftest-contract-coverage errors-contract-coverage
  {:paths  ["src/hive_agent/llm/errors.clj"]
   :exempt {}})
