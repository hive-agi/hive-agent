(ns hive-agent.llm.resilience-railway-test
  "Characterization of the recovery railway through its existing injected ports."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.credential-source :as csrc]
            [hive-agent.llm.resilience :as resilience]
            [hive-dsl.result :as r]))

(defn- fail
  ([detail] (fail :llm/call-failed detail))
  ([error-type detail] (r/err error-type detail)))

(defn- run
  [results opts]
  (let [calls (atom 0)
        outcomes (atom (vec results))
        sleeps (atom [])
        attempt-fn (fn [_ _]
                     (swap! calls inc)
                     (let [outcome (first @outcomes)]
                       (swap! outcomes subvec 1)
                       outcome))
        result (resilience/run-railway
                :test-provider {:messages []}
                (merge {:attempt-fn attempt-fn
                        :credential-source nil
                        :sleep-fn #(swap! sleeps conj %)}
                       opts))]
    {:result result :calls @calls :sleeps @sleeps}))

(deftest successful-attempt-short-circuits
  (let [success (r/ok {:content "answer" :present-nil nil})
        {:keys [result calls sleeps]} (run [success] {})]
    (is (identical? success result))
    (is (= 1 calls))
    (is (empty? sleeps))))

(deftest malformed-attempt-is-a-diagnosed-terminal
  (let [detail {:status 400
                :recovery/class :malformed
                :error/type :invalid-request
                :evidence {:message "bad request"}}
        {:keys [result calls sleeps]} (run [(fail detail)] {})]
    (is (r/err? result))
    (is (= 1 calls))
    (is (empty? sleeps))
    (is (= :malformed (:recovery/rail result)))
    (is (= :invalid-request (:error/type result)))
    (is (= {:message "bad request"} (:evidence result)))
    (is (contains? result :recovery/tool-pair-diagnosis))
    (is (string? (:recovery/hint result)))
    (is (not (contains? result :recovery/exhausted)))))

(deftest permanent-and-unknown-terminals-keep-their-distinct-shapes
  (testing "a permanent failure retains its error type and has a present nil exhaustion key"
    (let [{:keys [result calls sleeps]}
          (run [(fail {:recovery/class :permanent
                       :error/type :model-not-found
                       :model "missing"})] {})]
      (is (= 1 calls))
      (is (empty? sleeps))
      (is (= :permanent (:recovery/rail result)))
      (is (= :model-not-found (:error/type result)))
      (is (= "missing" (:model result)))
      (is (contains? result :recovery/exhausted))
      (is (nil? (:recovery/exhausted result)))
      (is (not (contains? result :recovery/attempts)))))
  (testing "an unclassified failure retries twice, then is explicitly unknown"
    (let [{:keys [result calls sleeps]} (run (repeat 3 (fail {})) {})]
      (is (= 3 calls))
      (is (= 2 (count sleeps)))
      (is (= :unknown (:recovery/rail result)))
      (is (= :unknown (:error/type result)))
      (is (true? (:recovery/exhausted result)))
      (is (= 3 (:recovery/attempts result))))))

(deftest capped-rate-limits-do-not-sleep
  (doseq [detail [{:recovery/class :rate-limited :reset "quota-reset"}
                  {:recovery/class :rate-limited :claim :five-hour}
                  {:recovery/class :rate-limited :retry-after-ms 120001}]]
    (let [{:keys [result calls sleeps]} (run [(fail detail)] {})]
      (is (= 1 calls))
      (is (empty? sleeps))
      (is (= :rate-limited (:recovery/rail result)))
      (is (contains? result :recovery/exhausted))
      (is (nil? (:recovery/exhausted result)))
      (is (not (contains? result :recovery/attempts))))))

(deftest an-allowed-429-does-not-burn-the-rate-limited-budget
  ;; Anthropic sends unified-reset and -representative-claim on EVERY
  ;; response, an "allowed" 429 included. A terminal 429 now carries only
  ;; its Retry-After in that case (request-fsm/terminal-window), so the
  ;; railway must keep its :rate-limited budget instead of failing on
  ;; attempt 1 (review finding on PR #365, an earlier bug report).
  (let [decision @#'resilience/recovery-decision
        decide   (fn [detail]
                   (decision {:budgets {:rate-limited 5} :minimum 60000}
                             {:result detail :used {} :waited 0 :recovery nil}))]
    (testing "only a Retry-After: not capped, not terminal"
      (let [d (decide {:status 429 :recovery/class :rate-limited
                       :retry-after-ms 45000})]
        (is (not (:capped-limit? d)))
        (is (not (:terminal? d)))))
    (testing "a rejected window (reset + claim present): capped and terminal"
      (let [d (decide {:status 429 :recovery/class :rate-limited
                       :retry-after-ms 45000 :reset 1791212400 :claim "five_hour"})]
        (is (:capped-limit? d))
        (is (:terminal? d))))
    (testing "a long Retry-After alone still caps"
      (let [d (decide {:status 429 :recovery/class :rate-limited
                       :retry-after-ms 120001})]
        (is (:capped-limit? d))
        (is (:terminal? d))))))

(deftest transient-budget-and-recovery-are-preserved
  (testing "a rate-limit recovery sleeps once before the successful retry"
    (let [success (r/ok {:content "recovered"})
          {:keys [result calls sleeps]}
          (run [(fail {:recovery/class :rate-limited}) success] {})]
      (is (identical? success result))
      (is (= 2 calls))
      (is (= 1 (count sleeps)))
      (is (<= 1000 (first sleeps) 1200))))
  (testing "separate rails have separate budgets and retain the final evidence"
    (let [{:keys [result calls sleeps]}
          (run [(fail {:recovery/class :rate-limited :request 1})
                (fail {:recovery/class :overloaded :request 2})
                (fail {:recovery/class :rate-limited :request 3})]
               {:max-retries 1})]
      (is (= 3 calls))
      (is (= 2 (count sleeps)))
      (is (= :rate-limited (:recovery/rail result)))
      (is (= 3 (:request result)))
      (is (true? (:recovery/exhausted result)))
      (is (= 2 (:recovery/attempts result))))))

(deftest changed-credential-retries-before-the-usual-rail
  (let [credential (atom {:token "old" :expires-at 100 :account "account"})
        events (atom [])
        reloads (atom 0)
        src (reify csrc/ICredentialSource
              (current [_] @credential)
              (reload! [_]
                (swap! reloads inc)
                (reset! credential {:token "new" :expires-at 200 :account "account"})))
        error (fail {:status 401 :message "unauthorized"})
        {:keys [result calls sleeps]}
        (run [error error]
             {:credential-source src
              :progress-fn #(swap! events conj %)})]
    (is (= 2 calls))
    (is (= 1 @reloads))
    (is (empty? sleeps))
    (is (= [:retry] (mapv :verdict @events)))
    (is (= [401] (mapv :status @events)))
    (is (= :auth (:recovery/rail result)))
    (is (= :auth (:error/type result)))
    (is (= :auth-unrecoverable (:recovery/exhausted result)))
    (is (not (contains? result :recovery/attempts)))))

(deftest unchanged-credential-falls-through-to-the-classified-rail
  (let [credential {:token "same" :expires-at 100 :account "account"}
        events (atom [])
        reloads (atom 0)
        src (reify csrc/ICredentialSource
              (current [_] credential)
              (reload! [_] (swap! reloads inc) credential))
        {:keys [result calls sleeps]}
        (run [(fail {:status 429 :recovery/class :rate-limited})]
             {:credential-source src
              :budgets {:rate-limited 0}
              :progress-fn #(swap! events conj %)})]
    (is (= 1 calls))
    (is (= 1 @reloads))
    (is (empty? sleeps))
    (is (= [:fall-through] (mapv :verdict @events)))
    (is (= :rate-limited (:recovery/rail result)))
    (is (nil? (:recovery/exhausted result)))))

(deftest attempt-exceptions-are-not-caught-by-the-railway
  (let [failure (ex-info "attempt failed" {:kind :test})
        calls (atom 0)]
    (is (identical? failure
                    (try
                      (resilience/run-railway
                       nil {:messages []}
                       {:attempt-fn (fn [_ _] (swap! calls inc) (throw failure))
                        :credential-source nil})
                      (catch clojure.lang.ExceptionInfo e e))))
    (is (= 1 @calls))))
