(ns hive-agent.loop.retry-trifecta-test
  "Trifecta (unit + property + golden) tests for hive-agent.loop.retry.

   Unit: classify-llm-error dispatch per error category.
   Property: calculate-retry-delay bounded by max-delay-ms + non-negative.
   Golden: classification snapshot for canonical HTTP errors."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.retry :as retry]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-status
  (gen/one-of [(gen/return nil)
               (gen/elements [401 403 404 429 500 502 503 529])
               (gen/choose 200 599)]))

(def gen-attempt (gen/choose 0 10))

(def gen-retry-opts
  (gen/hash-map
   :initial-delay-ms   (gen/choose 10 2000)
   :max-delay-ms       (gen/choose 2000 60000)
   :backoff-multiplier (gen/choose 2 4)
   :jitter-factor      (gen/choose 0 1)))

;; =============================================================================
;; Unit: classify-llm-error dispatch
;; =============================================================================

(defn- ex-with
  [msg data]
  (ex-info msg data))

(deftest classify-rate-limit-test
  (testing "429 → :transient"
    (is (= :transient (retry/classify-llm-error (ex-with "Rate limit" {:status 429})))))
  (testing "529 overloaded → :transient"
    (is (= :transient (retry/classify-llm-error (ex-with "overloaded" {:status 529})))))
  (testing "'too many requests' message → :transient"
    (is (= :transient (retry/classify-llm-error (ex-with "Too Many Requests" {}))))))

(deftest classify-timeout-test
  (testing "SocketTimeoutException → :transient"
    (is (= :transient (retry/classify-llm-error (java.net.SocketTimeoutException. "read timed out")))))
  (testing "message containing 'timeout' → :transient"
    (is (= :transient (retry/classify-llm-error (ex-with "request timeout" {}))))))

(deftest classify-5xx-test
  (testing "500 Internal Server Error → :transient"
    (is (= :transient (retry/classify-llm-error (ex-with "Server error" {:status 500})))))
  (testing "503 Service Unavailable → :transient"
    (is (= :transient (retry/classify-llm-error (ex-with "Service unavailable" {:status 503}))))))

(deftest classify-model-fallback-test
  (testing "404 model not found → :model-fallback"
    (is (= :model-fallback
           (retry/classify-llm-error (ex-with "Model not found" {:status 404})))))
  (testing "'empty response' → :model-fallback"
    (is (= :model-fallback (retry/classify-llm-error (ex-with "empty response" {}))))))

(deftest classify-permanent-test
  (testing "401 → :permanent"
    (is (= :permanent (retry/classify-llm-error (ex-with "Unauthorized" {:status 401})))))
  (testing "403 → :permanent"
    (is (= :permanent (retry/classify-llm-error (ex-with "Forbidden" {:status 403})))))
  (testing "'invalid api key' message → :permanent"
    (is (= :permanent (retry/classify-llm-error (ex-with "Invalid API key" {}))))))

(deftest classify-unknown-test
  (testing "unknown error → :unknown"
    (is (= :unknown (retry/classify-llm-error (ex-with "something weird" {}))))
    (is (= :unknown (retry/classify-llm-error (ex-with "generic" {:status 200}))))))

;; =============================================================================
;; Property: classify-llm-error totality
;; =============================================================================

(defspec classify-totality 100
  (prop/for-all [status gen-status
                 msg    gen/string-alphanumeric]
    (let [category (retry/classify-llm-error (ex-with msg (when status {:status status})))]
      (contains? #{:transient :model-fallback :permanent :unknown} category))))

;; =============================================================================
;; Property: calculate-retry-delay non-negative and bounded
;; =============================================================================

(defspec calculate-retry-delay-non-negative 100
  (prop/for-all [attempt gen-attempt
                 opts    gen-retry-opts]
    (let [d (retry/calculate-retry-delay attempt opts)]
      (and (integer? d) (>= d 0)))))

(defspec calculate-retry-delay-bounded 200
  (prop/for-all [attempt gen-attempt
                 opts    gen-retry-opts]
    (let [d (retry/calculate-retry-delay attempt opts)
          ;; capped-base + max jitter = capped + jitter-factor * capped
          max-d (long (* (:max-delay-ms opts) (+ 1 (:jitter-factor opts))))]
      (<= d max-d))))

(defspec calculate-retry-delay-monotonic-up-to-cap 100
  (prop/for-all [opts gen-retry-opts]
    (let [;; With zero jitter, delay is deterministic and monotonic up to cap
          opts0 (assoc opts :jitter-factor 0)
          ds (map #(retry/calculate-retry-delay % opts0) (range 6))]
      (apply <= ds))))

;; =============================================================================
;; Unit: default-llm-retry-opts shape
;; =============================================================================

(deftest default-llm-retry-opts-shape-test
  (testing "default-llm-retry-opts carries all required keys"
    (is (every? #(contains? retry/default-llm-retry-opts %)
                [:max-retries :initial-delay-ms :max-delay-ms
                 :backoff-multiplier :jitter-factor]))
    (is (pos-int? (:max-retries retry/default-llm-retry-opts)))
    (is (pos-int? (:initial-delay-ms retry/default-llm-retry-opts)))
    (is (<= (:initial-delay-ms retry/default-llm-retry-opts)
            (:max-delay-ms retry/default-llm-retry-opts)))))

;; =============================================================================
;; Golden: classification snapshot for canonical HTTP errors
;; =============================================================================

(deftest classify-golden-test
  (testing "canonical HTTP error classification table"
    (is (= :transient      (retry/classify-llm-error (ex-with "rate limit" {:status 429}))))
    (is (= :transient      (retry/classify-llm-error (ex-with "overloaded" {:status 529}))))
    (is (= :transient      (retry/classify-llm-error (ex-with "server err" {:status 500}))))
    (is (= :transient      (retry/classify-llm-error (ex-with "gateway"    {:status 502}))))
    (is (= :transient      (retry/classify-llm-error (ex-with "timeout"    {:status 504}))))
    (is (= :model-fallback (retry/classify-llm-error (ex-with "Not Found"  {:status 404}))))
    (is (= :permanent      (retry/classify-llm-error (ex-with "Unauthorized" {:status 401}))))
    (is (= :permanent      (retry/classify-llm-error (ex-with "Forbidden"    {:status 403}))))
    (is (= :unknown        (retry/classify-llm-error (ex-with "weird"        {:status nil}))))))
