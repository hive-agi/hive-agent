(ns hive-agent.loop.rate-limit-park-test
  "A 429 that outlasts the retry budget, or names a quota window, parks the
   ling (resumable, timer wake at the reset) instead of failing it; a
   non-429 failure still fails; one rate-limited sense per outage.
   an earlier bug report."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.rate-limit-park :as rl]))

(def now 1800000000000)

(def bounds rl/default-opts)

;; =============================================================================
;; decide: pure
;; =============================================================================

(deftest a-429-with-retry-after-parks-until-then
  (let [err {:status 429 :recovery/rail :rate-limited :retry-after-ms (* 30 60 1000)}
        d   (rl/decide err {:attempt 0 :max-retries 5} now)]
    (is (= :park (:decision d)) "a Retry-After is a window, not a blip: park at once")
    (is (= :quota-signal (:why d)))
    (is (= (+ now (* 30 60 1000)) (:until d)))
    (is (= (* 30 60 1000) (:wait-ms d)))))

(deftest a-429-with-a-reset-parks-until-the-reset
  (let [reset-s (quot (+ now (* 2 60 60 1000)) 1000)
        d       (rl/decide {:status 429 :reset reset-s :claim "five_hour"}
                           {:exhausted? true} now)]
    (is (= :park (:decision d)))
    (is (= (* 1000 reset-s) (:until d)))))

(deftest a-bare-429-continues-inside-the-budget-and-parks-past-it
  (let [err {:status 429 :error/type :rate-limited}]
    (testing "inside the retry budget: keep retrying"
      (is (= {:decision :continue} (rl/decide err {:attempt 2 :max-retries 5} now))))
    (testing "the budget is spent: park on the bounded default"
      (let [d (rl/decide err {:exhausted? true} now)]
        (is (= :park (:decision d)))
        (is (= :exhausted (:why d)))
        (is (= (+ now (:default-park-ms bounds)) (:until d)))))
    (testing "attempt reaching max-retries counts as spent"
      (is (= :park (:decision (rl/decide err {:attempt 5 :max-retries 5} now)))))))

(deftest a-non-429-failure-still-fails
  (doseq [err [{:status 500 :recovery/rail :overloaded}
               {:status 401 :recovery/rail :auth :error/type :auth}
               {:status 400 :recovery/rail :malformed}
               {:message "boom"}
               nil]]
    (is (= {:decision :fail} (rl/decide err {:exhausted? true} now)) (pr-str err))))

(deftest the-park-is-bounded
  (testing "a reset far in the future is clamped to the max"
    (let [d (rl/decide {:status 429 :reset (quot (+ now (* 30 24 3600000)) 1000)} {} now)]
      (is (= (+ now (:max-park-ms bounds)) (:until d)))))
  (testing "a reset already passed waits at least the min"
    (let [d (rl/decide {:status 429 :retry-after-ms 1} {} now)]
      (is (= (+ now (:min-park-ms bounds)) (:until d))))))

;; =============================================================================
;; park-request: pure
;; =============================================================================

(deftest the-park-becomes-a-timer-awaiter-for-this-ling
  (let [d   (rl/decide {:status 429 :retry-after-ms 600000} {} now)
        req (rl/park-request d {:provider :chatgpt :retry-after-ms 600000}
                             {:agent-id "ling-a" :cwd "/w" :model "gpt-x" :project-id "p"
                              :parent-id "coord-1"})]
    (is (= {:kind :hive-agent-run :ling-id "ling-a" :cwd "/w" :model "gpt-x"
            :project-id "p" :parent "coord-1"
            :retry-after-ms 600000 :park-until-ms (:until d) :park-why "quota-signal"}
           (:owner req))
        "the provider's retry-after and the wake time ride on the owner")
    (is (= {:type :manual :filter {:to "ling-a"}} (:subscription req)))
    (is (<= (:until d) (:deadline req) (+ (:until d) (:stagger-window-ms bounds)))
        "the deadline is the decision's, plus this ling's stagger")
    (is (re-find #"RATE_LIMIT_RESUMED" (:prompt req))))
  (testing "no ling id or cwd: nothing could resume it, no request"
    (let [d (rl/decide {:status 429 :retry-after-ms 600000} {} now)]
      (is (nil? (rl/park-request d {} {:agent-id "a"})))
      (is (nil? (rl/park-request {:decision :fail} {} {:agent-id "a" :cwd "/w"}))))))

;; =============================================================================
;; sense-step: one sense per outage
;; =============================================================================

(deftest one-rate-limited-sense-per-outage
  (let [n429  (fn [a] {:reason :llm/backoff :status 429 :rate-limited? true :attempt a})
        fold  (fn [ep notices]
                (reduce (fn [[ep out] n]
                          (let [{:keys [emit? episode]} (rl/sense-step ep n)]
                            [episode (cond-> out emit? (conj n))]))
                        [ep []] notices))
        [ep emitted] (fold nil (map n429 (range 5)))]
    (is (= 1 (count emitted)) "five retries of one outage: one sense")
    (is (= 4 (:suppressed ep)))
    (testing "a non-rate-limit notice still passes"
      (is (:emit? (rl/sense-step ep {:reason :llm/backoff :status 503 :wait-ms 9000}))))
    (testing "an answered call closes the outage; the next one is heard again"
      (let [[_ emitted2] (fold (rl/end-episode ep) (map n429 (range 3)))]
        (is (= 1 (count emitted2)))))))

;; =============================================================================
;; The boundary: failed-call-exit
;; =============================================================================

(def ^:private plan {:store ::none :run-id "run-1"})

(deftest a-rate-limited-run-parks-on-the-created-awaiter
  (let [created (atom nil)
        cfg     {:agent-id "ling-a" :cwd "/w" :chat-point plan :clock (constantly now)
                 :rate-limit-awaiter-create (fn [req] (reset! created req) {:id "aw-1"})}
        res     (with-redefs [bba/chat-point-summary (fn [_ v] {:run-id "run-1" :resumable? true :v v})]
                  (bba/failed-call-exit cfg {:status 429 :recovery/rail :rate-limited
                                             :recovery/exhausted true}
                                        {:turns 7 :tool-calls 3}))]
    (is (= :outcome/parked (:outcome-variant res)))
    (is (true? (:parked? res)))
    (is (= "aw-1" (:awaiter-id res)))
    (is (= 7 (:turns res)))
    (let [base (+ now (:default-park-ms bounds))]
      (is (<= base (:deadline @created) (+ base (:stagger-window-ms bounds)))))
    (is (nil? (:error res)))))

(deftest a-burst-wakes-staggered-not-together
  (let [d    (rl/decide {:status 429 :retry-after-ms 600000} {} now)
        req  (fn [id] (rl/park-request d {} {:agent-id id :cwd "/w"}))
        dls  (map (comp :deadline req) (map #(str "ling-" %) (range 20)))]
    (testing "the same ling always gets the same offset"
      (is (= (:deadline (req "ling-3")) (:deadline (req "ling-3")))))
    (testing "twenty lings of one burst do not share one wake instant"
      (is (> (count (set dls)) 10)))
    (testing "every wake stays inside [until, until + window]"
      (is (every? #(<= (:until d) % (+ (:until d) (:stagger-window-ms bounds))) dls)))
    (testing "a zero window turns the stagger off"
      (is (= (:until d)
             (:deadline (rl/park-request d {} {:agent-id "ling-3" :cwd "/w"}
                                         {:stagger-window-ms 0})))))))

(deftest the-stagger-never-multiplies-the-wait-the-provider-named
  ;; The jitter spreads a burst; it must not stretch a short Retry-After.
  ;; Pre-fix a 45 s Retry-After (clamped to the 1 min park) got up to the
  ;; full 10 min window added: ling-a woke 580 s late, near the 15 min
  ;; default the park exists to avoid.
  (let [d    (rl/decide {:status 429 :retry-after-ms 45000} {} now)
        req  (fn [id] (rl/park-request d {:retry-after-ms 45000}
                                      {:agent-id id :cwd "/w"}))
        dls  (map (comp :deadline req) (map #(str "ling-" %) (range 20)))
        half (quot (:wait-ms d) 2)]
    (testing "the window is capped to half the wait"
      (is (= half (rl/stagger-window d (:stagger-window-ms bounds))))
      (is (= half (rl/stagger-window d 600000)) "a bigger config window is still capped")
      (is (= 0 (rl/stagger-window d 0)) "zero stays zero")
      (is (= 1000 (rl/stagger-window d 1000)) "a smaller window is kept as given"))
    (testing "a short park wakes inside [until, until + wait/2]"
      (is (every? #(<= (:until d) % (+ (:until d) half)) dls))
      (is (every? #(< (- % (:until d)) 90000) dls))
      (is (> (count (set dls)) 5) "still spread, not all at one instant"))
    (testing "a long park keeps the window, at most half its wait"
      (let [d2 (rl/decide {:status 429 :retry-after-ms 600000} {} now)]
        (is (= 300000 (rl/stagger-window d2 (:stagger-window-ms bounds)))
            "a 10 min wait with the default 10 min window: capped to half (5 min)")
        (is (= 300000 (rl/stagger-window d2 600000))
            "a bigger configured window is still capped to half the wait")
        (let [d3 (rl/decide {:status 429 :retry-after-ms 3600000} {} now)]
          (is (= (:stagger-window-ms bounds)
                 (rl/stagger-window d3 (:stagger-window-ms bounds)))
              "an hour-long park: the full default window"))))))

(deftest the-stagger-window-comes-from-the-run-config
  (let [created (atom nil)
        run     (fn [park-cfg]
                  (reset! created nil)
                  (with-redefs [bba/chat-point-summary (fn [_ v] {:run-id "run-1" :v v})]
                    (bba/failed-call-exit
                     (cond-> {:agent-id "ling-a" :cwd "/w" :chat-point plan :clock (constantly now)
                              :rate-limit-awaiter-create (fn [req] (reset! created req) {:id "aw-1"})}
                       park-cfg (assoc :rate-limit-park park-cfg))
                     {:status 429 :retry-after-ms 600000} {}))
                  (:deadline @created))
        until   (+ now 600000)]
    (is (= until (run {:stagger-window-ms 0})) "a zero window: no stagger")
    (is (<= until (run {:stagger-window-ms 1000}) (+ until 1000)) "a one second window")
    (is (<= until (run nil) (+ until (:stagger-window-ms bounds))) "no knob: the default window")))

(deftest a-non-429-or-unresumable-run-still-errors
  (let [create (fn [_] {:id "aw-1"})]
    (testing "a 500 errors as before"
      (let [res (bba/failed-call-exit {:agent-id "a" :cwd "/w" :chat-point plan
                                       :rate-limit-awaiter-create create}
                                      {:status 500 :recovery/rail :overloaded
                                       :recovery/exhausted true :message "down"}
                                      {})]
        (is (= :outcome/error (:outcome-variant res)))))
    (testing "a 429 with no chat point cannot be resumed: error"
      (let [res (bba/failed-call-exit {:agent-id "a" :cwd "/w"
                                       :rate-limit-awaiter-create create}
                                      {:status 429 :recovery/rail :rate-limited} {})]
        (is (= :outcome/error (:outcome-variant res)))))
    (testing "a 429 off-host (no await registry): error"
      (let [res (bba/failed-call-exit {:agent-id "a" :cwd "/w" :chat-point plan
                                       :rate-limit-awaiter-create nil}
                                      {:status 429 :recovery/rail :rate-limited} {})]
        (is (= :outcome/error (:outcome-variant res)))))
    (testing "an awaiter create that throws: error, never a crash"
      (let [res (bba/failed-call-exit {:agent-id "a" :cwd "/w" :chat-point plan
                                       :rate-limit-awaiter-create (fn [_] (throw (ex-info "x" {})))}
                                      {:status 429 :recovery/rail :rate-limited} {})]
        (is (= :outcome/error (:outcome-variant res)))))))
