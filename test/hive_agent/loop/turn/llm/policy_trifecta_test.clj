(ns hive-agent.loop.turn.llm.policy-trifecta-test
  "Trifecta tests for `hive-agent.loop.turn.llm.policy/decide-action`.

   Unit     — direct dispatch per error category × attempt count.
   Property — totality (every input lands in a RetryAction variant).
   Golden   — canonical decision table for the documented behavior.

   `decide-action` is pure — these tests need no mocks, no I/O, no time."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.turn.llm.policy :as policy]
            [hive-dsl.adt :as adt]))

(def fast-opts
  {:max-retries 3 :initial-delay-ms 100 :max-delay-ms 1000
   :backoff-multiplier 2.0 :jitter-factor 0.0})

(defn- ex [msg data] (ex-info msg data))

(defn- variant
  "Extract the variant tag keyword from a RetryAction value."
  [action]
  (adt/adt-case outcomes/RetryAction action
    :retry-action/retry    :retry-action/retry
    :retry-action/fallback :retry-action/fallback
    :retry-action/fail     :retry-action/fail))

;; =============================================================================
;; Unit
;; =============================================================================

(deftest transient-retries-then-fallback-test
  (testing ":transient with attempts remaining → :retry"
    (is (= :retry-action/retry
           (variant (policy/decide-action :transient 0 fast-opts (ex "rate" {:status 429}))))))
  (testing ":transient at max-retries → :fallback :transient-exhausted"
    (let [a (policy/decide-action :transient 3 fast-opts (ex "rate" {:status 429}))]
      (is (= :retry-action/fallback (variant a)))
      (is (= :transient-exhausted (:reason a))))))

(deftest model-fallback-immediate-test
  (testing ":model-fallback immediately → :fallback :model-fallback"
    (let [a (policy/decide-action :model-fallback 0 fast-opts (ex "404" {:status 404}))]
      (is (= :retry-action/fallback (variant a)))
      (is (= :model-fallback (:reason a))))))

(deftest permanent-fails-fast-test
  (testing ":permanent → :fail with error message"
    (let [a (policy/decide-action :permanent 0 fast-opts (ex "Unauthorized" {:status 401}))]
      (is (= :retry-action/fail (variant a)))
      (is (= "Unauthorized" (:error-message a))))))

(deftest unknown-cautious-retry-test
  (testing ":unknown attempt 0 → :retry"
    (is (= :retry-action/retry (variant (policy/decide-action :unknown 0 fast-opts (ex "?" {}))))))
  (testing ":unknown attempt 2 → :fallback :unknown-exhausted"
    (let [a (policy/decide-action :unknown 2 fast-opts (ex "?" {}))]
      (is (= :retry-action/fallback (variant a)))
      (is (= :unknown-exhausted (:reason a))))))

;; =============================================================================
;; Property — totality: every input lands in some variant
;; =============================================================================

(def gen-category
  (gen/elements [:transient :model-fallback :permanent :unknown]))

(def gen-attempt (gen/choose 0 10))

(def gen-opts
  (gen/let [mr  (gen/choose 0 5)
            ini (gen/choose 1 1000)
            mx  (gen/choose 1000 60000)]
    {:max-retries mr :initial-delay-ms ini :max-delay-ms mx
     :backoff-multiplier 2.0 :jitter-factor 0.0}))

(defspec totality 200
  (prop/for-all [cat gen-category
                 att gen-attempt
                 opts gen-opts]
    (let [a (policy/decide-action cat att opts (ex "x" {}))
          v (variant a)]
      (contains? #{:retry-action/retry :retry-action/fallback :retry-action/fail} v))))

(defspec retry-delay-positive 100
  (prop/for-all [att gen-attempt
                 opts gen-opts]
    (let [a (policy/decide-action :transient att opts (ex "x" {:status 429}))]
      (if (= :retry-action/retry (variant a))
        (and (pos-int? (:delay-ms a))
             (= (inc att) (:next-attempt a)))
        true))))

;; =============================================================================
;; Golden — canonical decision table
;; =============================================================================

(deftest golden-decision-table-test
  (testing "documented behavior table (see decide-action docstring)"
    (let [d (fn [cat att] (variant (policy/decide-action cat att fast-opts (ex "x" {}))))]
      (is (= :retry-action/retry    (d :transient 0)))
      (is (= :retry-action/retry    (d :transient 2)))
      (is (= :retry-action/fallback (d :transient 3)))
      (is (= :retry-action/fallback (d :model-fallback 0)))
      (is (= :retry-action/fail     (d :permanent 0)))
      (is (= :retry-action/retry    (d :unknown 0)))
      (is (= :retry-action/retry    (d :unknown 1)))
      (is (= :retry-action/fallback (d :unknown 2))))))

;; =============================================================================
;; Composition smoke — classify-and-decide threads exception → category → action
;; =============================================================================

(deftest classify-and-decide-composes-test
  (testing "classify-and-decide produces RetryAction for canonical exceptions"
    (let [opts fast-opts]
      (is (= :retry-action/retry
             (variant (policy/classify-and-decide (ex "rate" {:status 429}) 0 opts))))
      (is (= :retry-action/fallback
             (variant (policy/classify-and-decide (ex "Not Found" {:status 404}) 0 opts))))
      (is (= :retry-action/fail
             (variant (policy/classify-and-decide (ex "Unauthorized" {:status 401}) 0 opts)))))))
