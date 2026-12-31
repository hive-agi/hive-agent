(ns hive-agent.swarm.schema-test
  "Wave value objects, and the planner's safety guard checked exhaustively.

   The guard is the reason this namespace is worth typing. An Anthropic member
   without an explicit :profile makes OAuth resolve against a process-singleton
   credential store, so a 401 force-refresh mutates the shared default and
   disturbs every other default-profile ling in the same wave. That is a
   cross-ling failure produced by one member's config, and it is enforced in
   exactly one `cond` branch.

   These tests check the rule over every provider/profile combination rather
   than the one or two an example would pick, and pin that the schema and the
   planner agree about which members are acceptable."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.planner :as planner]
            [hive-agent.swarm.schema :as ss]
            [hive-agent.swarm.wave-spec :as ws]
            [hive-dsl.adt :as adt]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Strategy is a projection of the ADT
;; =============================================================================

(deftest strategy-enum-is-derived
  (is (= (adt/type-variants :WaveStrategy) (set (rest ss/WaveStrategy))))
  (is (= (adt/type-variants :WaveStrategy) ss/wave-strategies))
  (testing "the documented three"
    (is (= #{:wave/replicate :wave/spread :wave/zip} ss/wave-strategies))))

(deftest default-strategy-is-a-known-strategy
  (is (contains? ss/wave-strategies ss/default-strategy))
  (is (= ws/default-strategy ss/default-strategy)))

(deftest strategy-coercion-round-trips
  (doseq [s ss/wave-strategies]
    (is (= s (:adt/variant (ws/->strategy s)))))
  (testing "nil coerces to the default"
    (is (= ss/default-strategy (:adt/variant (ws/->strategy nil))))))

;; =============================================================================
;; The safety guard — every provider x profile combination
;; =============================================================================

(def ^:private providers [:anthropic :openrouter :groq :venice :openai])

(deftest anthropic-profile-guard-holds-for-every-combination
  (doseq [provider providers
          profile  [nil "work"]]
    (let [member {:provider provider :profile profile}
          spec   {:providers [member]}
          res    (or (planner/shared-profile-refusal (planner/plan-ling-wave spec))
                     (planner/validate-wave-spec spec))
          risky? (and (= :anthropic provider) (nil? profile))]

      (testing (str provider " / profile=" (pr-str profile))
        (if risky?
          (do (is (r/err? res) "an anthropic member with no profile must be refused")
              (is (= :wave/anthropic-no-profile (:error res)))
              (is (not (m/validate ss/AnthropicMemberOk member))
                  "schema and planner must agree this member is unsafe"))
          (do (is (r/ok? res) "this member is safe and should plan")
              (is (m/validate ss/AnthropicMemberOk member)
                  "schema and planner must agree this member is safe")))))))

(deftest allow-shared-profile-is-the-only-escape-hatch
  (let [spec {:providers [{:provider :anthropic}] :allow-shared-profile? true}]
    (is (r/ok? (planner/validate-wave-spec spec))
        "explicit opt-in must be honoured")))

(deftest empty-providers-is-refused-by-name
  (doseq [spec [{:providers []} {} {:providers nil}]]
    (let [res (planner/validate-wave-spec spec)]
      (is (r/err? res))
      (is (= :wave/no-providers (:error res))))))

;; =============================================================================
;; :count expansion
;; =============================================================================

(deftest count-expands-into-members-and-is-dropped
  (let [res (planner/validate-wave-spec
             {:providers [{:provider :groq :count 3}
                          {:provider :anthropic :profile "work" :count 2}]})]
    (is (r/ok? res))
    (let [members (:ok res)]
      (is (= 5 (count members)))
      (is (every? #(not (contains? % :count)) members)
          ":count is an expansion instruction, not a member field")
      (is (every? #(m/validate ss/MemberDescriptor %) members)))))

(defspec expansion-preserves-the-total-count 100
  (prop/for-all [counts (gen/vector (gen/choose 1 4) 1 4)]
    (let [providers (mapv (fn [c] {:provider :groq :count c}) counts)
          res       (planner/validate-wave-spec {:providers providers})]
      (and (r/ok? res)
           (= (reduce + counts) (count (:ok res)))))))

(defspec every-planned-member-is-a-member-descriptor 60
  (prop/for-all [n (gen/choose 1 5)]
    (let [res (planner/validate-wave-spec
               {:providers (vec (repeat n {:provider :openrouter}))})]
      (and (r/ok? res)
           (every? #(m/validate ss/MemberDescriptor %) (:ok res))))))

;; =============================================================================
;; The launched handle
;; =============================================================================

(deftest handle-size-matches-its-members
  (doseq [n [0 1 5]]
    (let [h (ws/->handle "w1" (repeat n {:ling-id "l"}))]
      (is (m/validate ss/WaveHandle h) (pr-str (m/explain ss/WaveHandle h)))
      (is (= n (:size h)))
      (is (= (count (:members h)) (:size h))
          ":size must never disagree with :members"))))

(deftest wave-spec-shape
  (is (m/validate ss/WaveSpec {:providers [{:provider :groq}]}))
  (is (m/validate ss/WaveSpec {:providers [{:provider :anthropic :profile "w"}]
                               :task "do it"
                               :strategy :wave/replicate}))
  (testing "an unknown strategy is not a WaveSpec"
    (is (not (m/validate ss/WaveSpec {:providers [{:provider :groq}]
                                      :strategy :wave/invented}))))
  (testing ":providers is required — the planner has nothing to expand without it"
    (is (not (m/validate ss/WaveSpec {:task "t"})))))

(deftest registry-resolves-swarm-schemas
  (doseq [k (keys ss/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))
