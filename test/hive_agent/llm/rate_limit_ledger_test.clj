(ns hive-agent.llm.rate-limit-ledger-test
  "The 429 ledger is pure over an explicit clock: what a spawn on a vendor
   should do at an instant."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.llm.rate-limit-ledger :as ledger]))

(def ^:private t0 1800000000000)

(deftest a-429-holds-the-vendor-for-the-cooldown-or-the-longer-wait
  (is (= {:openai {:at t0 :until (+ t0 30000) :count 1}}
         (ledger/record {} :openai t0 500)))
  (is (= (+ t0 90000) (get-in (ledger/record {} :openai t0 90000) [:openai :until])))
  (is (= (+ t0 30000) (get-in (ledger/record {} :openai t0 nil) [:openai :until]))))

(deftest a-later-shorter-429-never-shortens-a-longer-throttle
  (let [l (-> {} (ledger/record :anthropic t0 120000) (ledger/record :anthropic (+ t0 1000) 10))]
    (is (= (+ t0 120000) (get-in l [:anthropic :until])))
    (is (= 2 (get-in l [:anthropic :count])))
    (is (= (+ t0 1000) (get-in l [:anthropic :at])))))

(deftest verdict-is-refuse-then-delay-then-nothing
  (let [l (ledger/record {} :openai t0 0)]
    (is (= {:vendor :openai :count 1 :last-429-ms-ago 0 :retry-after-s 30}
           (select-keys (ledger/verdict l :openai t0) [:vendor :count :last-429-ms-ago :retry-after-s])))
    (is (= 10000 (:delay-ms (ledger/verdict l :openai (+ t0 20000)))))
    (is (= 21 (:retry-after-s (ledger/verdict l :openai (+ t0 9500)))) "rounded up")
    (is (nil? (ledger/verdict l :openai (+ t0 30000))))
    (is (nil? (ledger/verdict l :anthropic t0)))
    (is (nil? (ledger/verdict l nil t0)))
    (testing "the max delay is a parameter"
      (is (= 30000 (:delay-ms (ledger/verdict l :openai t0 30000)))))))

(deftest worst-prefers-a-refusal-and-the-longest-wait
  (is (nil? (ledger/worst [nil nil])))
  (is (= {:retry-after-s 9} (ledger/worst [{:delay-ms 9000} {:retry-after-s 3} {:retry-after-s 9}])))
  (is (= {:delay-ms 9000} (ledger/worst [{:delay-ms 2} nil {:delay-ms 9000}]))))

(deftest the-live-ledger-reads-the-clock-port
  (ledger/clear!)
  (try
    (binding [ledger/*now* (constantly t0)]
      (ledger/record-429! :openai 1000)
      (ledger/record-429! nil 1000)
      (is (= #{:openai} (set (keys (ledger/snapshot)))))
      (is (= 30 (:retry-after-s (ledger/current-verdict :openai)))))
    (finally (ledger/clear!))))

(def ^:private six-days (* 6 24 3600 1000))

(deftest a-verdict-names-the-claim-model-and-reset-of-the-429
  (let [ev {:claim "seven_day" :model "claude-opus-5-5" :reset-ms (+ t0 six-days)
            :extra-usage :disabled}
        v  (ledger/verdict (ledger/record {} :anthropic t0 six-days 30000 ev) :anthropic (+ t0 1000))]
    (is (= {:vendor :anthropic :claim "seven_day" :model "claude-opus-5-5"
            :recorded-at-ms t0 :opens-at-ms (+ t0 six-days) :opens-by :provider-reset
            :reset-ms (+ t0 six-days) :extra-usage :disabled :count 1}
           (dissoc v :retry-after-s :last-429-ms-ago)))
    (is (= (quot (- six-days 1000) 1000) (:retry-after-s v)))))

(deftest a-429-that-did-not-say-is-unknown-not-nil
  (let [v (ledger/verdict (ledger/record {} :openai t0 nil) :openai t0)]
    (is (= ["unknown" "unknown" :unknown :cooldown]
           ((juxt :claim :model :extra-usage :opens-by) v)))))

(deftest a-shorter-later-429-keeps-the-evidence-of-the-binding-one
  (let [l (-> {} (ledger/record :anthropic t0 six-days 30000 {:claim "seven_day" :model "opus"})
              (ledger/record :anthropic (+ t0 5) 0 30000 {:claim "five_hour" :model "sonnet"}))]
    (is (= ["seven_day" "opus" (+ t0 six-days)] ((juxt :claim :model :until) (:anthropic l))))))

(deftest without-removes-one-vendor-and-leaves-another
  (let [l (-> {} (ledger/record :anthropic t0 0 30000 {:claim "seven_day"}) (ledger/record :openai t0 0))]
    (is (= {:ledger {:openai (:openai l)} :removed (:anthropic l)} (ledger/without l :anthropic)))
    (testing "a claim that does not match removes nothing"
      (is (= {:ledger l :removed nil} (ledger/without l :anthropic "five_hour"))))
    (is (= (:openai l) (:removed (ledger/without l :openai "unknown"))) "no claim is the claim unknown")
    (is (= {:ledger l :removed nil} (ledger/without l :moonshot)))))

(deftest the-gate-opens-by-itself-after-the-reset
  (let [l (ledger/record {} :anthropic t0 six-days 30000 {:claim "seven_day"})]
    (is (:retry-after-s (ledger/verdict l :anthropic (+ t0 six-days -20000))))
    (is (nil? (ledger/verdict l :anthropic (+ t0 six-days))))))

(deftest the-gate-timing-equals-staging-b433d35
  ;; Expected values written by hand from staging b433d35's record/verdict:
  ;; until = max(at + max(30000, wait), prior until); remaining = until - now;
  ;; nil when remaining <= 0, {:delay-ms remaining} when <= 10000, else
  ;; {:retry-after-s (ceil remaining/1000)}. Evidence must not move it.
  (let [ev   {:claim "seven_day" :model "opus" :reset-ms (+ t0 5) :extra-usage :disabled}
        long (-> {} (ledger/record :anthropic t0 six-days 30000 ev)
                 (ledger/record :anthropic (+ t0 1000) 10 30000 {:claim "five_hour"}))
        rows [[{} :anthropic t0 nil]
              [(ledger/record {} :openai t0 nil 30000 ev) :openai t0 {:retry-after-s 30}]
              [(ledger/record {} :openai t0 1000 30000 ev) :openai (+ t0 19999) {:retry-after-s 11}]
              [(ledger/record {} :openai t0 1000 30000 ev) :openai (+ t0 20000) {:delay-ms 10000}]
              [(ledger/record {} :openai t0 1000 30000 ev) :openai (+ t0 29999) {:delay-ms 1}]
              [(ledger/record {} :openai t0 1000 30000 ev) :openai (+ t0 30000) nil]
              [(ledger/record {} :openai t0 90000 30000 ev) :openai (+ t0 1000) {:retry-after-s 89}]
              [long :anthropic (+ t0 1000) {:retry-after-s (quot (- six-days 1000) 1000)}]
              [long :anthropic (+ t0 six-days -1) {:delay-ms 1}]
              [long :anthropic (+ t0 six-days) nil]
              [long :openai (+ t0 1000) nil]]]
    (doseq [[l vendor now expected] rows]
      (is (= expected (some-> (ledger/verdict l vendor now) (select-keys [:delay-ms :retry-after-s])))
          (str vendor " at +" (- now t0))))
    (is (= 2 (get-in long [:anthropic :count])))))

(deftest opens-by-names-what-really-sets-the-opening
  (let [v #(:opens-by (ledger/verdict (ledger/record {} :anthropic t0 %1 30000 {:reset-ms %2}) :anthropic t0))]
    (is (= :provider-reset (v six-days (+ t0 six-days))))
    (is (= :cooldown (v nil (- t0 1000))) "a reset already past does not set the opening")
    (is (= :provider-wait (v 90000 (- t0 1000))))))

(deftest operator-clear-removes-one-vendor-and-returns-it
  (ledger/clear!)
  (try
    (binding [ledger/*now* (constantly t0)]
      (ledger/record-429! :anthropic six-days {:claim "seven_day" :model "opus"})
      (ledger/record-429! :openai 1000)
      (is (nil? (ledger/operator-clear! :anthropic "five_hour")))
      (is (= {:at t0 :until (+ t0 six-days) :count 1 :claim "seven_day" :model "opus"}
             (ledger/operator-clear! :anthropic "seven_day")))
      (is (= #{:openai} (set (keys (ledger/snapshot)))))
      (is (nil? (ledger/operator-clear! :anthropic))))
    (finally (ledger/clear!))))
