(ns hive-agent.cost-property-test
  "Property tests for hive-agent.cost (smell #2).

   Verifies:
     - Monoid laws for Cost: assoc + identity + commutativity of sums.
     - Non-negative invariant preservation under combine.
     - OpenRouter meter parses :usage.cost authoritatively.
     - Anthropic meter computes USD = Σ (tokens × price / 1M).
     - Guarded ref enforces max-cost-usd + non-negative."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.cost :as cost]
            [hive-agent.llm.format :as fmt]))

;; ---------------------------------------------------------------------------
;; Generators
;; ---------------------------------------------------------------------------

(def gen-non-neg-double
  (gen/fmap (fn [n] (/ (double n) 100.0)) gen/nat))

(def gen-cost
  (gen/fmap
    (fn [[u pt ct cw cr]] (cost/->cost {:total-usd u
                                        :prompt-tokens pt
                                        :completion-tokens ct
                                        :cache-creation-tokens cw
                                        :cache-read-tokens cr}))
    (gen/tuple gen-non-neg-double gen/nat gen/nat gen/nat gen/nat)))

;; ---------------------------------------------------------------------------
;; Monoid laws
;; ---------------------------------------------------------------------------

(defspec combine-left-identity 100
  (prop/for-all [c gen-cost]
    (= c (cost/combine cost/zero c))))

(defspec combine-right-identity 100
  (prop/for-all [c gen-cost]
    (= c (cost/combine c cost/zero))))

(defn- cost=
  "Equality modulo IEEE-754 float rounding on :total-usd."
  [a b]
  (and (< (Math/abs (- (double (:total-usd a)) (double (:total-usd b)))) 1.0e-9)
       (= (:prompt-tokens a)         (:prompt-tokens b))
       (= (:completion-tokens a)     (:completion-tokens b))
       (= (:cache-creation-tokens a) (:cache-creation-tokens b))
       (= (:cache-read-tokens a)     (:cache-read-tokens b))))

(defspec combine-associative 100
  (prop/for-all [a gen-cost b gen-cost c gen-cost]
    (cost= (cost/combine (cost/combine a b) c)
           (cost/combine a (cost/combine b c)))))

(defspec combine-commutative 100
  (prop/for-all [a gen-cost b gen-cost]
    (cost= (cost/combine a b) (cost/combine b a))))

(defspec combine-preserves-non-negative 100
  (prop/for-all [a gen-cost b gen-cost]
    (cost/non-negative? (cost/combine a b))))

(defspec combine-total-usd-additive 100
  (prop/for-all [a gen-cost b gen-cost]
    (let [eps 1.0e-9
          expected (+ (double (:total-usd a)) (double (:total-usd b)))
          actual   (double (:total-usd (cost/combine a b)))]
      (< (Math/abs (- expected actual)) eps))))

;; ---------------------------------------------------------------------------
;; Meter contracts
;; ---------------------------------------------------------------------------

(deftest openrouter-meter-uses-native-cost
  (testing "OpenRouterMeter reads :usage.cost authoritatively (no estimate)"
    (let [m (cost/openrouter-meter)
          c (cost/meter-from-usage m {:usage {:cost 0.0425
                                              :prompt_tokens 1200
                                              :completion_tokens 300}})]
      (is (= 0.0425 (:total-usd c)))
      (is (= 1200 (:prompt-tokens c)))
      (is (= 300 (:completion-tokens c)))
      (is (cost/non-negative? c)))))

(deftest openrouter-meter-handles-missing-cost
  (let [m (cost/openrouter-meter)
        c (cost/meter-from-usage m {:usage {:prompt_tokens 10 :completion_tokens 5}})]
    (is (= 0.0 (:total-usd c)))))

(deftest anthropic-meter-cache-aware-pricing
  (testing "AnthropicMeter × sonnet pricing → Σ tokens × rate / 1M"
    (let [m (cost/anthropic-meter)
          c (cost/meter-from-usage
              m {:model "claude-sonnet-4-20250514"
                 :usage {:input_tokens  1000
                         :output_tokens 500
                         :cache_creation_input_tokens 200
                         :cache_read_input_tokens     100}})
          ;; sonnet: input 3 / output 15 / cache-write 3.75 / cache-read 0.30
          expected (+ (/ (* 1000 3.00)  1.0e6)
                      (/ (* 500  15.00) 1.0e6)
                      (/ (* 200  3.75)  1.0e6)
                      (/ (* 100  0.30)  1.0e6))]
      (is (< (Math/abs (- expected (double (:total-usd c)))) 1.0e-9))
      (is (= 500 (:completion-tokens c)))
      (is (= 200 (:cache-creation-tokens c)))
      (is (= 100 (:cache-read-tokens c))))))

(deftest anthropic-meter-opus-more-expensive-than-sonnet
  (let [m (cost/anthropic-meter)
        resp {:usage {:input_tokens 1000 :output_tokens 1000
                      :cache_creation_input_tokens 0 :cache_read_input_tokens 0}}
        opus   (cost/meter-from-usage m (assoc resp :model "claude-opus-4"))
        sonnet (cost/meter-from-usage m (assoc resp :model "claude-sonnet-4"))]
    (is (> (:total-usd opus) (:total-usd sonnet)))))

(deftest detect-meter-dispatches-by-shape
  (is (instance? hive_agent.cost.AnthropicMeter
        (cost/detect-meter {:usage {:cache_creation_input_tokens 0 :input_tokens 10 :output_tokens 5}})))
  (is (instance? hive_agent.cost.OpenRouterMeter
        (cost/detect-meter {:usage {:cost 0.01 :prompt_tokens 10 :completion_tokens 5}}))))

;; ---------------------------------------------------------------------------
;; Guarded cost ref — invariants
;; ---------------------------------------------------------------------------

(deftest guarded-ref-starts-at-zero
  (let [r (cost/make-guarded-cost-ref)]
    (is (= cost/zero (cost/cost-snapshot r)))))

(deftest guarded-ref-bump-accumulates
  (let [r (cost/make-guarded-cost-ref)]
    (cost/bump-cost! r (cost/->cost {:total-usd 0.25 :prompt-tokens 100}))
    (cost/bump-cost! r (cost/->cost {:total-usd 0.25 :completion-tokens 50}))
    (let [snap (cost/cost-snapshot r)]
      (is (< (Math/abs (- 0.50 (double (:total-usd snap)))) 1.0e-9))
      (is (= 100 (:prompt-tokens snap)))
      (is (= 50  (:completion-tokens snap))))))

(deftest guarded-ref-enforces-max-cost-usd
  (let [r (cost/make-guarded-cost-ref {:max-cost-usd 1.0})]
    (cost/bump-cost! r (cost/->cost {:total-usd 0.75}))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"max-cost-usd exceeded"
          (cost/bump-cost! r (cost/->cost {:total-usd 0.50}))))))

(deftest guarded-ref-rejects-negative-delta
  (let [r (cost/make-guarded-cost-ref)
        neg (cost/map->Cost {:total-usd -0.1 :prompt-tokens 0 :completion-tokens 0
                             :cache-creation-tokens 0 :cache-read-tokens 0})]
    (is (thrown? clojure.lang.ExceptionInfo (cost/bump-cost! r neg)))))

(defspec guarded-ref-never-goes-negative 50
  (prop/for-all [deltas (gen/vector gen-cost 0 20)]
    (let [r (cost/make-guarded-cost-ref)]
      (doseq [d deltas] (cost/bump-cost! r d))
      (cost/non-negative? (cost/cost-snapshot r)))))

;; ---------------------------------------------------------------------------
;; Comparable contract
;; ---------------------------------------------------------------------------

(defspec comparable-by-total-usd 100
  (prop/for-all [a gen-cost b gen-cost]
    (= (compare (double (:total-usd a)) (double (:total-usd b)))
       (compare a b))))

(defspec converted-anthropic-usage-meters-the-whole-prompt 100
  (prop/for-all [in  gen/nat
                 out gen/nat
                 cw  gen/nat
                 cr  gen/nat]
    (let [raw       {:input_tokens in :output_tokens out
                     :cache_creation_input_tokens cw :cache_read_input_tokens cr}
          model     "claude-sonnet-5"
          direct    (cost/meter-response {:usage raw :model model})
          converted (cost/meter-response {:usage (fmt/anthropic-usage raw) :model model})]
      (and (= (+ in cw cr) (:prompt-tokens converted))
           (= cr (:cache-read-tokens converted))
           (= (into {} direct) (into {} converted))))))

(deftest openai-shaped-usage-keeps-its-cached-share
  (let [c (cost/meter-response {:usage {:prompt_tokens 900 :completion_tokens 10
                                        :prompt_tokens_details {:cached_tokens 800}}})]
    (is (= 900 (:prompt-tokens c)))
    (is (= 800 (:cache-read-tokens c)))))

;; ---------------------------------------------------------------------------
;; Venice list prices, DeepSeek cache split, unknown model => nil
;; ---------------------------------------------------------------------------

(deftest venice-table-is-model-id-keyed
  (let [p (cost/price-for "deepseek-v4-1-flash")]
    (is (= {:input 0.3 :output 1.2 :cache-read 0.0075} p))
    (is (= p (cost/price-for "venice:deepseek-v4-1-flash")) "a venice: prefix is dropped")
    (is (= p (cost/price-for :venice "deepseek-v4-1-flash")))
    (is (nil? (cost/price-for :openrouter "deepseek-v4-1-flash"))
        "a Venice list price does not apply to another provider")
    (is (nil? (cost/price-for "no-such-model")) "unknown model has no price, not a default")
    (is (nil? (cost/price-for nil)))))

(deftest deepseek-native-cache-hit-tokens-are-the-cache-read
  (let [u {:prompt_tokens 1000 :completion_tokens 100
           :prompt_cache_hit_tokens 800 :prompt_cache_miss_tokens 200}
        c (cost/meter-response {:usage u :model "deepseek-v4-1-flash" :provider :venice})
        ;; 200 fresh x 0.30 + 800 hit x 0.0075 + 100 out x 1.20, per 1M
        expected (/ (+ (* 200 0.30) (* 800 0.0075) (* 100 1.20)) 1.0e6)]
    (is (= 800 (:cache-read-tokens c)))
    (is (= 1000 (:prompt-tokens c)))
    (is (< (Math/abs (- expected (double (cost/usd c)))) 1.0e-12))
    (is (= {:prompt-tokens 1000 :completion-tokens 100 :cache-read-tokens 800
            :cache-write-tokens 0 :fresh-input-tokens 200}
           (cost/cache-split c))))
  (testing "hit + miss stand in for an absent prompt_tokens"
    (is (= 1000 (cost/usage-prompt-tokens {:prompt_cache_hit_tokens 800
                                           :prompt_cache_miss_tokens 200})))))

(deftest unknown-model-is-unpriced-never-zero
  (let [c (cost/meter-response {:usage {:prompt_tokens 10 :completion_tokens 5}
                                :model "no-such-model"})]
    (is (= 1 (:unpriced-calls c)))
    (is (nil? (cost/usd c)))
    (testing "one unpriced call makes the run's total unknown"
      (is (nil? (cost/usd (cost/combine c (cost/->cost {:total-usd 0.5}))))))
    (testing "a call that spent no tokens is not an unpriced call"
      (is (= 0.0 (cost/usd (cost/meter-response {:usage {} :model "no-such-model"})))))))

(deftest native-cost-still-wins-over-the-table
  (let [c (cost/meter-response {:usage {:cost 0.0425 :prompt_tokens 1200 :completion_tokens 300}
                                :model "deepseek-v4-1-flash"})]
    (is (= 0.0425 (cost/usd c)))))

(deftest cost-event-payload-carries-the-cache-split
  (let [d1   (cost/meter-response {:usage {:prompt_tokens 1000 :completion_tokens 100
                                           :prompt_cache_hit_tokens 0}
                                   :model "deepseek-v4-1-flash"})
        d2   (cost/meter-response {:usage {:prompt_tokens 1200 :completion_tokens 50
                                           :prompt_cache_hit_tokens 1000}
                                   :model "deepseek-v4-1-flash"})
        t1   (cost/fold-totals nil d1 "deepseek-v4-1-flash")
        t2   (cost/fold-totals t1 d2 "deepseek-v4-1-flash")
        ev   (cost/cost-event-payload "a" 2 t1 t2)]
    (is (= 1000 (:cache-read-tokens ev)))
    (is (= 2200 (:prompt-tokens ev)))
    (is (= 1200 (:fresh-input-tokens ev)))
    (is (= {:prompt-tokens 1200 :completion-tokens 50 :cache-read-tokens 1000
            :cache-write-tokens 0 :fresh-input-tokens 200}
           (:delta-tokens ev)))
    (is (< (Math/abs (- (double (cost/usd d2)) (double (:delta-usd ev)))) 1.0e-12))
    (is (pos? (:total-usd ev)))
    (testing "an unpriced turn has nil delta and nil total"
      (let [t3 (cost/fold-totals t2 (cost/meter-response {:usage {:prompt_tokens 5}
                                                          :model "mystery"}))
            e3 (cost/cost-event-payload "a" 3 t2 t3)]
        (is (nil? (:delta-usd e3)))
        (is (nil? (:total-usd e3)))
        (is (= 1 (:unpriced-calls e3)))))))
