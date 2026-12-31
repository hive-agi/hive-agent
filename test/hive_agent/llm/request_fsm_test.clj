(ns hive-agent.llm.request-fsm-test
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.request-fsm :as fsm]
            [clj-http.lite.client :as http]
            [hive-agent.auth.oauth :as oauth]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- mock-post
  "Create a mock http/post fn that returns responses from a sequence.
   Each call pops the next response."
  [responses]
  (let [idx (atom 0)]
    (fn [_url _opts]
      (let [i @idx
            resp (nth responses (min i (dec (count responses))))]
        (swap! idx inc)
        resp))))

(def ok-response
  {:status 200
   :headers {}
   :body "{\"content\":[{\"type\":\"text\",\"text\":\"Hello\"}],\"model\":\"claude-sonnet-4-20250514\",\"stop_reason\":\"end_turn\",\"usage\":{\"input_tokens\":10,\"output_tokens\":5}}"})

(def rate-limit-response
  {:status 429
   :headers {}
   :body "{\"error\":{\"type\":\"rate_limit_error\",\"message\":\"Rate limited\"}}"})

(def rate-limit-with-retry-after
  {:status 429
   :headers {"retry-after" "2"}
   :body "{\"error\":{\"type\":\"rate_limit_error\",\"message\":\"Rate limited\"}}"})

(def overloaded-response
  {:status 529
   :headers {}
   :body "{\"error\":{\"type\":\"overloaded_error\",\"message\":\"Overloaded\"}}"})

(def unauthorized-response
  {:status 401
   :headers {}
   :body "{\"error\":{\"type\":\"auth_error\",\"message\":\"Invalid token\"}}"})

(def server-error-response
  {:status 500
   :headers {}
   :body "{\"error\":{\"type\":\"server_error\",\"message\":\"Internal error\"}}"})

;; =============================================================================
;; Tests: Pure helpers
;; =============================================================================

(deftest test-backoff-ms
  (testing "Backoff grows exponentially"
    (let [b0 (fsm/backoff-ms 0)
          b1 (fsm/backoff-ms 1)
          b2 (fsm/backoff-ms 2)]
      ;; Backoff should roughly double each time (with jitter)
      (is (> b1 b0))
      (is (> b2 b1))
      ;; Base for attempt 0 is 1000ms, with up to 25% jitter
      (is (<= 1000 b0 1250))
      ;; Base for attempt 1 is 2000ms
      (is (<= 2000 b1 2500)))))

(deftest test-parse-retry-after
  (testing "Parses integer seconds to ms"
    (is (= 5000 (fsm/parse-retry-after {:headers {"retry-after" "5"}}))))
  (testing "Returns nil on missing header"
    (is (nil? (fsm/parse-retry-after {:headers {}}))))
  (testing "Returns nil on invalid header"
    (is (nil? (fsm/parse-retry-after {:headers {"retry-after" "not-a-number"}})))))

(deftest bounded-rate-limit-wait
  (let [sleeps (atom [])
        response (assoc rate-limit-with-retry-after :headers
                        {"retry-after" "125040"
                         "anthropic-ratelimit-unified-status" "rejected"
                         "anthropic-ratelimit-unified-7d-status" "rejected"
                         "anthropic-ratelimit-unified-reset" "1791205200"
                         "anthropic-ratelimit-unified-representative-claim" "seven_day"})]
    (binding [fsm/*http-post* (mock-post [response])]
      (with-redefs [oauth/read-credentials (constantly nil)]
        (let [error (try (fsm/do-request {} {} false {:sleep-fn #(swap! sleeps conj %)})
                         (catch clojure.lang.ExceptionInfo e e))]
          (is (= :rate-limited (:error/type (ex-data error))))
          (is (= 125040000 (:retry-after-ms (ex-data error))))
          (is (= 1791205200 (:reset (ex-data error))))
          (is (= "seven_day" (:claim (ex-data error))))
          (is (contains? (ex-data error) :guidance))
          (is (empty? @sleeps)))))
    (is (= {:fail {:error/type :rate-limited :retry-after-ms 125040000
                   :reset 1791205200 :claim "seven_day"}}
           (fsm/wait-decision response 0 {})))
    (is (= :rate-limited (get-in (fsm/wait-decision
                                  (assoc rate-limit-with-retry-after :headers {"retry-after" "121"}) 0 {})
                                [:fail :error/type])))))

(deftest longer-waits-announce-before-sleep
  (let [events (atom [])
        response (assoc rate-limit-with-retry-after :headers {"retry-after" "6"})]
    (binding [fsm/*http-post* (mock-post [response ok-response])]
      (is (= 200 (:status
                  (fsm/do-request {} {} false
                                  {:sleep-fn (fn [ms] (swap! events conj [:sleep ms]))
                                   :shout-fn (fn [payload] (swap! events conj [:shout payload]))})))))
    (is (= :shout (ffirst @events)))
    (is (= {:reason :llm/backoff :wait-ms 6000 :status 429 :attempt 0}
           (select-keys (second (first @events)) [:reason :wait-ms :status :attempt])))
    (is (= [:sleep 6000] (second @events)))))

(deftest every-rate-limit-wait-is-announced
  ;; an earlier bug report: a 429 retried with short backoffs
  ;; (1 s, 2 s, 4 s ...) announced nothing, so a throttled ling looked hung.
  (let [events (atom [])]
    (binding [fsm/*http-post* (mock-post [rate-limit-response rate-limit-response ok-response])]
      (is (= 200 (:status
                  (fsm/do-request {} {} false
                                  {:sleep-fn (fn [_ms] nil)
                                   :shout-fn (fn [payload] (swap! events conj payload))})))))
    (is (= [0 1] (mapv :attempt @events)) "one line per 429 wait")
    (is (every? :rate-limited? @events))
    (is (every? #(= 429 (:status %)) @events))
    (is (re-find #"rate-limited \(HTTP 429\): retry 1/5 in \d+ ms" (:message (first @events))))))

(deftest backoff-notice-is-pure-and-quiet-for-short-non-429-waits
  (is (nil? (fsm/backoff-notice {:wait-ms 1000 :attempt 0 :response {:status 529}})))
  (is (= "LLM backoff: 6000 ms after HTTP 529"
         (:message (fsm/backoff-notice {:wait-ms 6000 :attempt 0 :response {:status 529}}))))
  (is (true? (:rate-limited? (fsm/backoff-notice {:wait-ms 10 :attempt 2 :response {:status 429}})))))

(defn wait-decision-vector
  "Unary adapter for the trifecta's input-vector contract."
  [[response attempt config]]
  (fsm/wait-decision response attempt config))

(deftrifecta wait-decision-contract
  wait-decision-vector
  {:golden-path "test/golden/llm/wait-decision.edn"
   :cases {:rejected-7d [{:status 429 :headers {"retry-after" "125040"
                                                 "anthropic-ratelimit-unified-7d-status" "rejected"
                                                 "anthropic-ratelimit-unified-reset" "1791205200"
                                                 "anthropic-ratelimit-unified-representative-claim" "seven_day"}} 0 {}]
           :cap [{:status 429 :headers {"retry-after" "121"}} 0 {}]
           :normal [{:status 429 :headers {"retry-after" "6"}} 0 {}]}
   :gen (gen/tuple (gen/return {:status 429 :headers {"retry-after" "121"}})
                   (gen/choose 0 4) (gen/return {:max-wait-ms 120000}))
   :pred #(= :rate-limited (get-in % [:fail :error/type]))
   :num-tests 50
   :mutations [["ignores cap" (fn [_] {:wait-ms 121000})]]})

;; =============================================================================
;; Tests: FSM integration
;; =============================================================================

(deftest test-success-on-first-try
  (testing "200 response goes directly to success"
    (with-redefs [http/post (mock-post [ok-response])]
      (let [resp (fsm/do-request {} {} false)]
        (is (= 200 (:status resp)))))))

(deftest test-retry-then-success
  (testing "429 → retry → 200 succeeds"
    (binding [fsm/*http-post* (mock-post [rate-limit-response ok-response])]
      (is (= 200 (:status (fsm/do-request {} {} false {:sleep-fn (fn [_])})))))))

(deftest test-retry-with-retry-after-header
  (let [wait-durations (atom [])]
    (binding [fsm/*http-post* (mock-post [rate-limit-with-retry-after ok-response])]
      (is (= 200 (:status (fsm/do-request {} {} false
                                          {:sleep-fn #(swap! wait-durations conj %)}))))
      (is (= [2000] @wait-durations)))))

(deftest test-multiple-retries-then-success
  (binding [fsm/*http-post* (mock-post [rate-limit-response overloaded-response ok-response])]
    (is (= 200 (:status (fsm/do-request {} {} false {:sleep-fn (fn [_])}))))))

(deftest test-non-retryable-error
  (testing "500 goes directly to error"
    ;; read-credentials stub: terminal-error-handler calls it for rate-limit
    ;; guidance — unmocked it opens the developer's real credentials file
    (with-redefs [http/post (mock-post [server-error-response])
                  oauth/read-credentials (constantly nil)]
      (is (thrown-with-msg? Exception #"Anthropic API error: 500"
            (fsm/do-request {} {} false))))))

(deftest test-401-clears-oauth-cache
  (testing "401 invalidates OAuth cache before throwing"
    (let [cache-cleared? (atom false)]
      (with-redefs [http/post (mock-post [unauthorized-response])
                    oauth/clear-cache! (fn [] (reset! cache-cleared? true))
                    oauth/read-credentials (constantly nil)]
        (is (thrown? Exception (fsm/do-request {} {} false)))
        (is @cache-cleared?)))))

(deftest test-retry-exhaustion
  (binding [fsm/*http-post* (mock-post (repeat 10 rate-limit-response))]
    (is (thrown-with-msg? Exception #"Anthropic API error: 429"
          (fsm/do-request {} {} false {:sleep-fn (fn [_])})))))

;; =============================================================================
;; Retry-After survives the retry budget (429 park, an earlier bug report)
;; =============================================================================

(deftest rate-limit-window-reads-the-headers
  (is (= {:retry-after-ms 45000 :reset nil :claim nil}
         (fsm/rate-limit-window {:status 429 :headers {"retry-after" "45"}})))
  (is (= {:retry-after-ms nil :reset 1791205200 :claim "seven_day"}
         (fsm/rate-limit-window
          {:status 429 :headers {"anthropic-ratelimit-unified-reset" "1791205200"
                                 "anthropic-ratelimit-unified-representative-claim" "seven_day"}})))
  (is (= {:retry-after-ms nil :reset nil :claim nil}
         (fsm/rate-limit-window {:status 429 :headers {}}))
      "a bare 429 names no window, and reading one never throws"))

(deftest a-429-that-exhausts-the-retries-keeps-its-retry-after
  ;; Pre-fix: a short Retry-After never tripped the wait cap, so the retry
  ;; path dropped the header and the terminal error carried no
  ;; :retry-after-ms. rate-limit-park then parked on its 15 min default.
  (let [response {:status 429 :headers {"retry-after" "45"}
                  :body "{\"error\":{\"type\":\"rate_limit_error\"}}"}
        error    (binding [fsm/*http-post* (mock-post (repeat 10 response))]
                   (try (fsm/do-request {} {} false {:sleep-fn (fn [_])})
                        nil
                        (catch clojure.lang.ExceptionInfo e e)))
        data     (ex-data error)]
    (is (= 429 (:status data)))
    (is (= 45000 (:retry-after-ms data))
        "the provider's Retry-After rides on the terminal error")
    (testing "a 429 with no header carries no nil key (no shape change)"
      (let [e (binding [fsm/*http-post* (mock-post (repeat 10 rate-limit-response))]
                (try (fsm/do-request {} {} false {:sleep-fn (fn [_])})
                     (catch clojure.lang.ExceptionInfo e e)))]
        (is (not (contains? (ex-data e) :retry-after-ms)))))
    (testing "a non-429 terminal keeps its own shape, no retry-after invented"
      (let [e (binding [fsm/*http-post* (mock-post (repeat 10 server-error-response))]
                (try (fsm/do-request {} {} false {:sleep-fn (fn [_])})
                     (catch clojure.lang.ExceptionInfo e e)))]
        (is (= 500 (:status (ex-data e))))
        (is (not (contains? (ex-data e) :retry-after-ms)))))))

(deftest a-429-terminal-window-reaches-the-park-decision
  (let [response {:status 429 :headers {"retry-after" "45"}
                  :body "{\"error\":{\"type\":\"rate_limit_error\"}}"}
        error    (binding [fsm/*http-post* (mock-post (repeat 10 response))]
                   (try (fsm/do-request {} {} false {:sleep-fn (fn [_])})
                        nil
                        (catch clojure.lang.ExceptionInfo e e)))
        detail @(resolve 'hive-agent.loop.bb-provider/ex->error-detail)
        now    1800000000000
        d       ((resolve 'hive-agent.loop.rate-limit-park/decide)
                 (detail error) {:exhausted? true} now)]
    (is (= 45000 (:retry-after-ms (detail error)))
        "the detail the park sees names the provider's wait")
    (is (= :park (:decision d)))
    (is (= :quota-signal (:why d))
        "a 429 naming a wait is a window, not a spent budget")
    (is (= (+ now 60000) (:until d))
        "clamped up to the min park (1 min), NOT the 15 min default")))

(deftest an-allowed-429-parks-on-its-retry-after-not-the-unified-reset
  ;; Review finding on PR #365: Anthropic sends unified-reset and
  ;; -representative-claim on EVERY response, an "allowed" 429 included.
  ;; Carried onto the terminal detail they parked the run until the reset
  ;; (3 h, :quota-signal) instead of the 45 s Retry-After, and flipped
  ;; resilience's :capped-limit? to :terminal? on the first failure.
  (let [now-s    1791201600
        reset-s  (+ now-s (* 3 60 60))
        response {:status 429
                  :headers {"retry-after" "45"
                            "anthropic-ratelimit-unified-status" "allowed"
                            "anthropic-ratelimit-unified-reset" (str reset-s)
                            "anthropic-ratelimit-unified-representative-claim" "five_hour"}
                  :body "{\"error\":{\"type\":\"rate_limit_error\"}}"}
        error    (binding [fsm/*http-post* (mock-post (repeat 10 response))]
                   (try (fsm/do-request {} {} false {:sleep-fn (fn [_])})
                        nil
                        (catch clojure.lang.ExceptionInfo e e)))
        detail   (@(resolve 'hive-agent.loop.bb-provider/ex->error-detail) error)
        now-ms   (* 1000 now-s)
        d        (@(resolve 'hive-agent.loop.rate-limit-park/decide)
                  detail {:exhausted? true} now-ms)]
    (is (= 45000 (:retry-after-ms detail))
        "the Retry-After still rides on the terminal error")
    (is (not (contains? detail :reset))
        "an allowed window names no reset on the terminal detail")
    (is (not (contains? detail :claim))
        "nor a claim: the quota is not spent")
    (is (= :park (:decision d)))
    (is (= (+ now-ms 60000) (:until d))
        "parks on the Retry-After (clamped to the 1 min minimum), NOT the reset")
    (is (< (:wait-ms d) (* 4 60 1000))
        "under the 3 h the reset would have parked the ling for")))

(deftest a-rejected-unified-window-still-parks-until-the-reset
  (let [now-s    1791201600
        reset-s  (+ now-s (* 3 60 60))
        response {:status 429
                  :headers {"retry-after" "45"
                            "anthropic-ratelimit-unified-status" "rejected"
                            "anthropic-ratelimit-unified-5h-status" "rejected"
                            "anthropic-ratelimit-unified-reset" (str reset-s)
                            "anthropic-ratelimit-unified-representative-claim" "five_hour"}
                  :body "{\"error\":{\"type\":\"rate_limit_error\"}}"}
        error    (binding [fsm/*http-post* (mock-post (repeat 10 response))]
                   (try (fsm/do-request {} {} false {:sleep-fn (fn [_])})
                        nil
                        (catch clojure.lang.ExceptionInfo e e)))
        detail   (@(resolve 'hive-agent.loop.bb-provider/ex->error-detail) error)
        now-ms   (* 1000 now-s)
        d        (@(resolve 'hive-agent.loop.rate-limit-park/decide)
                  detail {:exhausted? true} now-ms)]
    (is (= reset-s (:reset detail)))
    (is (= "five_hour" (:claim detail)))
    (is (= (* 1000 reset-s) (:until d))
        "a rejected window still parks until its reset")))

(defn- closing-body
  "A stream body that records its own close in CLOSED under ID."
  [closed id]
  (proxy [java.io.ByteArrayInputStream] [(byte-array 0)]
    (close [] (swap! closed conj id))))

(deftest a-stream-body-nobody-reads-is-closed
  (testing "the abandoned 429 body and the terminal 401 body are both closed"
    (let [closed (atom [])
          script (atom [{:status 429 :headers {"retry-after" "0"} :body (closing-body closed :429)}
                        {:status 401 :headers {} :body (closing-body closed :401)}])]
      (binding [fsm/*http-post* (fn [_ _] (let [r (first @script)] (swap! script rest) r))]
        (is (thrown? clojure.lang.ExceptionInfo
                     (fsm/do-request {} {} true {:url "https://example.invalid"
                                                  :sleep-fn (fn [_]) :on-401 (fn [])}))))
      (is (= [:429 :401] @closed)))))

