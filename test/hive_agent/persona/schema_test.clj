(ns hive-agent.persona.schema-test
  "Variant coverage for the persona aggregate.

   The ADTs already carry per-variant field predicates and the ops are already
   pure and Result-returning, so there is nothing to repair here. What the
   schemas add is the variant sets as DERIVED enums — and what these tests add
   is a failure when a variant is introduced without the schema learning it.

   The last test is the interesting one: it pins the design rule the ns
   docstring states in prose — spawn REFUSES a parent in a terminal AgentState —
   across every terminal variant the state machine declares, rather than the one
   or two an example test would have picked."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.persona :as persona]
            [hive-agent.persona.schema :as ps]
            [hive-agent.state :as state]
            [hive-dsl.adt :as adt]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; The enums are projections of the ADT registry
;; =============================================================================

(deftest variant-enums-are-derived
  (is (= (adt/type-variants :Persona) (set (rest ps/PersonaVariant))))
  (is (= (adt/type-variants :PersonaConfig) (set (rest ps/PersonaConfigVariant))))
  (is (= (adt/type-variants :MergeResult) (set (rest ps/MergeResultVariant)))))

(deftest persona-variant-set-is-the-documented-one
  (testing "root and child, nothing else"
    (is (= #{:persona/root :persona/child} (adt/type-variants :Persona))))
  (testing "merge results are ok or err"
    (is (= #{:merge/ok :merge/err} (adt/type-variants :MergeResult)))))

;; =============================================================================
;; Constructed values conform
;; =============================================================================

(deftest root-persona-conforms
  (let [p (persona/root "p1" {:some :state})]
    (is (m/validate ps/Persona p) (pr-str (m/explain ps/Persona p)))
    (is (persona/root? p))
    (is (not (persona/child? p)))))

(deftest spawned-child-conforms
  (let [parent (persona/root "p1" {:some :state})
        cfg    (persona/persona-config :config/default
                                       {:budget {:tokens 100} :strategy :default})
        res    (persona/spawn parent cfg "c1")]
    (is (r/ok? res) (pr-str res))
    (let [child (:ok res)]
      (is (m/validate ps/Persona child) (pr-str (m/explain ps/Persona child)))
      (is (persona/child? child))
      (testing "the child points at its parent and clones the budget"
        (is (= "p1" (:parent child)))
        (is (= {:tokens 100} (:budget child)))))))

;; =============================================================================
;; The documented design rule, over EVERY terminal state
;; =============================================================================

(deftest spawn-refuses-a-terminal-parent-in-every-terminal-state
  (testing "the rule holds for each terminal AgentState the machine declares"
    (let [cfg (persona/persona-config :config/default
                                      {:budget {} :strategy :default})]
      (is (seq state/terminal-states) "no terminal states found — rule is vacuous")
      (doseq [t state/terminal-states]
        (let [parent (persona/root "p1" (adt/make-variant :AgentState t {}))
              res    (persona/spawn parent cfg "c1")]
          (is (r/err? res)
              (str "spawn should refuse a parent in " t)))))))

(deftest spawn-allows-a-non-terminal-parent
  (let [cfg      (persona/persona-config :config/default
                                         {:budget {} :strategy :default})
        non-term (remove state/terminal-states state/all-states)]
    (is (seq non-term))
    (doseq [s non-term]
      (let [parent (persona/root "p1" (adt/make-variant :AgentState s {}))]
        (is (r/ok? (persona/spawn parent cfg "c1"))
            (str "spawn should allow a parent in " s))))))

;; =============================================================================
;; merge-back
;; =============================================================================

(deftest merge-back-branches-on-the-result-variant
  (let [parent (persona/root "p1" {:a 1})
        cfg    (persona/persona-config :config/default
                                       {:budget {} :strategy :default})
        child  (:ok (persona/spawn parent cfg "c1"))]

    (testing ":merge/ok folds the payload into the parent state"
      (let [res (persona/merge-back parent child
                                    (persona/merge-result :merge/ok {:payload {:b 2}}))]
        (is (r/ok? res))
        (is (m/validate ps/Persona (:ok res)))))

    (testing ":merge/err surfaces as an err Result, never a throw"
      (let [res (persona/merge-back parent child
                                    (persona/merge-result
                                     :merge/err {:reason :boom :detail {}}))]
        (is (r/err? res))))))

(defspec merge-back-never-throws 60
  (prop/for-all [ok?     gen/boolean
                 payload (gen/map gen/keyword gen/small-integer)]
    (let [parent (persona/root "p1" {:a 1})
          cfg    (persona/persona-config :config/default
                                         {:budget {} :strategy :default})
          child  (:ok (persona/spawn parent cfg "c1"))
          mr     (if ok?
                   (persona/merge-result :merge/ok {:payload payload})
                   (persona/merge-result :merge/err {:reason :x :detail payload}))
          res    (persona/merge-back parent child mr)]
      (or (r/ok? res) (r/err? res)))))

(deftest registry-resolves-persona-schemas
  (doseq [k (keys ps/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))
