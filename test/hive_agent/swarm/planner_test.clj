(ns hive-agent.swarm.planner-test
  "Pure tests for the ling-wave planner: strategy expansion + the :profile guard.
   No nREPL/network/filesystem — calculations layer in isolation."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-agent.swarm.planner :as planner]))

;; =============================================================================
;; plan-ling-wave — strategy expansion
;; =============================================================================

(deftest replicate-runs-task-on-every-member
  (testing ":count expands each provider into N members, all running the task"
    (let [plan (planner/plan-ling-wave
                 {:task "T"
                  :providers [{:provider :anthropic :profile "a"}
                              {:provider :venice :model "qwen" :count 2}]
                  :strategy :wave/replicate})]
      (is (= 3 (count plan)))
      (is (every? #(= "T" (:task %)) plan))
      (is (= [:anthropic :venice :venice] (mapv :provider plan)))
      (is (not-any? :count plan) ":count is consumed, not leaked into descriptors"))))

(deftest spread-round-robins-tasks-across-members
  (testing "K tasks distributed round-robin over M members"
    (let [plan (planner/plan-ling-wave
                 {:tasks ["t1" "t2" "t3"]
                  :providers [{:provider :a} {:provider :b}]
                  :strategy :wave/spread})]
      (is (= 2 (count plan)) "one member per provider spec")
      (is (= ["t1" "t2"] (mapv :task plan)))))
  (testing "spread falls back to :task when :tasks absent"
    (let [plan (planner/plan-ling-wave
                 {:task "solo" :providers [{:provider :a} {:provider :b}]
                  :strategy :wave/spread})]
      (is (= ["solo" "solo"] (mapv :task plan))))))

(deftest zip-pairs-members-with-tasks-1-1
  (let [plan (planner/plan-ling-wave
               {:tasks ["t1" "t2" "t3"]
                :providers [{:provider :a} {:provider :b}]
                :strategy :wave/zip})]
    (is (= 2 (count plan)) "shorter of members/tasks wins")
    (is (= [{:provider :a :task "t1"} {:provider :b :task "t2"}] plan))))

(deftest strategy-defaults-to-replicate
  (let [plan (planner/plan-ling-wave {:task "T" :providers [{:provider :a}]})]
    (is (= [{:provider :a :task "T"}] plan))))

;; =============================================================================
;; validate-wave-spec — the Anthropic :profile guard
;; =============================================================================

(defn- unrouted-guard
  "The profile guard an unrouted wave applies to SPEC's planned members."
  [spec]
  (or (planner/shared-profile-refusal (planner/plan-ling-wave spec))
      (r/ok :admitted)))

(deftest guard-rejects-anthropic-without-profile
  (testing "the spec gate admits it: the rule is judged on the member's route"
    (is (r/ok? (planner/validate-wave-spec
                {:providers [{:provider :anthropic}] :strategy :wave/replicate}))))
  (let [v (unrouted-guard {:providers [{:provider :anthropic}] :strategy :wave/replicate})]
    (is (r/err? v))
    (is (= :wave/anthropic-no-profile (:error v)))
    (is (= [0] (:offenders v)) "reports the offending member index")))

(deftest guard-passes-anthropic-with-profile
  (is (r/ok? (unrouted-guard {:providers [{:provider :anthropic :profile "acctA"}]}))))

(deftest guard-exempts-openai-compat-providers
  (testing "per-request-keyed providers need no :profile"
    (is (r/ok? (unrouted-guard {:providers [{:provider :venice}]})))
    (is (r/ok? (unrouted-guard {:providers [{:provider :openrouter}
                                            {:provider :groq}]})))))

(deftest guard-allows-shared-profile-override
  (is (r/ok? (unrouted-guard
              {:providers [{:provider :anthropic}] :allow-shared-profile? true}))))

(deftest guard-rejects-empty-providers
  (is (= :wave/no-providers (:error (planner/validate-wave-spec {:providers []}))))
  (is (= :wave/no-providers (:error (planner/validate-wave-spec {})))))

;; =============================================================================
;; Properties
;; =============================================================================

(def gen-provider
  (gen/let [p       (gen/elements [:venice :openrouter :groq :together])
            n       (gen/choose 1 3)]
    {:provider p :count n}))

(defspec replicate-member-count-equals-sum-of-counts 100
  (prop/for-all [providers (gen/vector gen-provider 1 5)]
    (= (reduce + (map :count providers))
       (count (planner/plan-ling-wave
                {:task "x" :providers providers :strategy :wave/replicate})))))

(defspec compat-only-specs-always-validate 100
  (prop/for-all [providers (gen/vector gen-provider 1 5)]
    (r/ok? (planner/validate-wave-spec {:providers providers}))))

;; =============================================================================
;; validate-wave-spec — the routability guard
;; =============================================================================

(deftest guard-refuses-a-provider-the-router-cannot-route
  (testing "measured live 2026-09-07: {:provider :openai-compat} passed validation,
            two members spawned, and both died on turn 1 with `Unknown LLM
            provider`. :openai-compat is the ROUTER's key for the whole
            OpenAI-compatible family, not a provider a request may name. The
            wave must refuse it before a single member exists."
    (let [v (planner/validate-wave-spec {:providers [{:provider :openai-compat}]})]
      (is (r/err? v))
      (is (= :wave/unknown-provider (:error v)))
      (is (= [:openai-compat] (:unknown v)))
      (is (some #{:openrouter} (:available v)))
      (is (some #{:anthropic} (:available v)) "anthropic routes and must be listed"))))

(deftest the-known-provider-set-is-injectable
  (testing "the 2-arity validates against the set the caller owns"
    (is (r/ok? (planner/validate-wave-spec {:providers [{:provider :made-up}]} #{:made-up})))
    (is (= :wave/unknown-provider
           (:error (planner/validate-wave-spec {:providers [{:provider :venice}]} #{:made-up}))))))

(deftest unknown-provider-is-refused-before-the-profile-guard
  (testing "an unroutable provider is the earlier defect; report it first"
    (is (= :wave/unknown-provider
           (:error (planner/validate-wave-spec
                     {:providers [{:provider :nope} {:provider :anthropic}]}))))))
