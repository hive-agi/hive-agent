(ns hive-agent.loop.schema-test
  "The loop's outer boundary: what a run is asked to do, and what the swarm
   reads back.

   The load-bearing test is discriminator-set-is-closed. `RunResult` says a
   clean completion is a result carrying NO discriminator key, so a new
   LoopOutcome variant that introduces an unrecognised discriminator would be
   read by every existing consumer as a SUCCESS. This ties the schema's
   discriminator set to what outcome->result-map actually emits, for every
   variant the ADT registers."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.schema :as lschema]
            [hive-dsl.adt :as adt]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Fixtures — one outcome per registered variant
;; =============================================================================

(def ^:private base
  {:result "done" :turns 3 :tool-calls-made 2 :kg-path "/tmp/kg"})

(defn- outcome-of
  "Build a LoopOutcome ADT value for `variant`, carrying whatever extra keys
   that variant's schema requires."
  [variant]
  (cond-> (assoc base :adt/type :LoopOutcome :adt/variant variant)
    (= :outcome/constraint-hit variant) (assoc :constraint :max-cost-usd
                                               :detail {})))

(def ^:private all-variants (adt/type-variants :LoopOutcome))

;; =============================================================================
;; The tripwire
;; =============================================================================

(deftest discriminator-set-is-closed
  (testing "every variant's result map uses only known discriminator keys"
    (doseq [v all-variants]
      (let [known #{:result :turns :tool-calls-made :kg-path :kg-stats
                    :awaiter-id} ; the parked payload: names the wait, is no discriminator
            rm    (outcomes/outcome->result-map (outcome-of v))
            extra (set/difference (set (keys rm))
                                  (into known lschema/outcome-discriminators))]
        (is (empty? extra)
            (str v " emits key(s) " extra
                 " that are neither the common quadruple nor a known "
                 "discriminator — every existing consumer would read them as "
                 "part of a clean completion")))))

  (testing "exactly the completed variant is a clean completion"
    (doseq [v all-variants]
      (let [rm (outcomes/outcome->result-map (outcome-of v))]
        (if (= :outcome/completed v)
          (is (lschema/clean-completion? rm)
              ":outcome/completed must read as a clean completion")
          (is (not (lschema/clean-completion? rm))
              (str v " must NOT read as a clean completion"))))))

  (testing "every non-completed variant carries exactly one discriminator"
    (doseq [v (disj all-variants :outcome/completed)]
      (let [rm (outcomes/outcome->result-map (outcome-of v))]
        (is (= 1 (count (set/intersection (set (keys rm))
                                          lschema/outcome-discriminators)))
            (str v " should name its ending with exactly one discriminator"))))))

(deftest every-variant-conforms-to-run-result
  (testing "outcome->result-map's output is a RunResult for every variant"
    (doseq [v all-variants]
      (let [rm (outcomes/outcome->result-map (outcome-of v))]
        (is (m/validate lschema/RunResult rm)
            (str v " -> " (pr-str (m/explain lschema/RunResult rm))))))))

;; =============================================================================
;; clean-completion? — the single reading of "did this succeed"
;; =============================================================================

(deftest clean-completion-reads-only-discriminators
  (testing "the common quadruple alone is a clean completion"
    (is (lschema/clean-completion? base)))
  (testing "any single discriminator makes it unclean"
    (doseq [d lschema/outcome-discriminators]
      (is (not (lschema/clean-completion? (assoc base d true)))
          (str d " must mark the run as not cleanly completed"))))
  (testing "a falsey discriminator still counts — presence is the signal"
    (is (not (lschema/clean-completion? (assoc base :aborted? false))))))

(defspec clean-completion-is-exactly-absence-of-discriminators 100
  (prop/for-all [ds (gen/set (gen/elements (vec lschema/outcome-discriminators)))]
    (let [rm (reduce #(assoc %1 %2 true) base ds)]
      (= (empty? ds) (lschema/clean-completion? rm)))))

;; =============================================================================
;; RunConfig
;; =============================================================================

(deftest run-config-requires-only-a-task
  (testing "the minimal config the loop accepts"
    (is (m/validate lschema/RunConfig {:task "do the thing"})))
  (testing "a config with no task is not a RunConfig"
    (is (not (m/validate lschema/RunConfig {:model "m"}))))
  (testing "open — callers carry keys the loop forwards or ignores"
    (is (m/validate lschema/RunConfig
                    {:task "t" :agent-id "a" :run-id "r" :parent "p"})))
  (testing "the documented option set validates"
    (is (m/validate lschema/RunConfig
                    {:task "t" :model "claude-opus-5" :project-id "hive"
                     :max-turns 50 :preset "default" :kg-compress? true
                     :token-budget 6000 :files ["a.clj"] :cwd "/tmp"
                     :strategy :default}))))

(deftest registry-resolves-loop-schemas
  (doseq [k (keys lschema/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))

;; =============================================================================
;; Synthesized coverage
;; =============================================================================

(def ^:private GenerableOutcome
  [:map {:closed false}
   [:adt/type [:= :LoopOutcome]]
   [:adt/variant (into [:enum] (sort all-variants))]
   [:result [:string {:min 1 :gen/elements ["done" "partial"]}]]
   [:turns [:int {:min 0 :max 500}]]
   [:tool-calls-made [:int {:min 0 :max 500}]]
   [:kg-path [:string {:min 1 :gen/elements ["/tmp/kg"]}]]
   [:constraint [:= :max-cost-usd]]
   ;; NOTE [:= {}] would read the {} as malli PROPERTIES, leaving := childless.
   [:detail [:map {:closed true}]]])

(defn- counters-survive
  "The projection must not invent or lose the counters the swarm bills on."
  [in out]
  (and (= (:turns in) (:turns out))
       (= (:tool-calls-made in) (:tool-calls-made out))))

(deftrifecta-from-schema result-map
  hive-agent.loop.outcomes/outcome->result-map
  {:in        [:cat GenerableOutcome]
   :out       lschema/RunResult
   :rel       (fn [[o] rm] (counters-survive o rm))
   :mutation  true
   :num-tests 120})
