(ns hive-agent.loop.transcript.migrate.plan-trifecta-test
  "Trifecta for the pure migration decision layer.

   Unit:     the four decidable verdicts, settle, tally
   Property: schema-generated censuses against independent invariants
   Mutation: schema-derived mutants of the outcome ADT must be caught"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-schemas.test :refer [deftrifecta-from-schema deftrifecta-predicate]]
            [hive-agent.loop.transcript.migrate.plan :as plan]))

;; =============================================================================
;; Oracle for `decide` — independent invariants, NOT a re-implementation
;; =============================================================================

(defn decide-rel
  "Six claims that together pin `decide` without mirroring its cond:

   1. the agent-id survives
   2. the verdict is decidable — a pure verdict may never claim a boundary state
   3. copy-required implies writes are genuinely owed
   4. a dry run never yields copy-required          <- the dry-run safety property
   5. empty implies an empty legacy store
   6. dry-run implies the caller asked for one"
  [{:keys [agent-id legacy-count target-count dry-run?]} outcome]
  (let [v (:adt/variant outcome)]
    (and (= agent-id (:agent-id outcome))
         (contains? plan/decidable-variants v)
         (if (= v :outcome/copy-required)
           (and (pos? legacy-count) (< target-count legacy-count) (not dry-run?))
           true)
         (if dry-run? (not= v :outcome/copy-required) true)
         (if (= v :outcome/empty) (zero? legacy-count) true)
         (if (= v :outcome/dry-run) (boolean dry-run?) true))))

(deftrifecta-from-schema decide plan/decide
  {:in        plan/AgentCensus
   :out       plan/MigrationOutcomeMalli
   :rel       decide-rel
   :num-tests 300})

(deftrifecta-predicate outcome-pred plan/outcome?
  {:schema plan/MigrationOutcomeMalli})

;; =============================================================================
;; entry->tx
;; =============================================================================

(def RawEntry
  "A pulled legacy entry: carries entity-local keys the target must not see."
  [:map {:closed false}
   [:db/id {:optional true} [:maybe [:int {:min 1 :max 9999}]]]
   [:transcript/agent-id [:string {:min 1}]]
   [:transcript/turn [:int {:min 0 :max 100}]]
   [:transcript/role [:enum :user :assistant :tool :system]]
   [:transcript/content {:optional true} [:maybe :string]]
   [:transcript/cost-usd {:optional true} [:maybe :double]]
   [:transcript/parent-msg {:optional true} [:maybe [:int {:min 1 :max 9999}]]]
   [:transcript/tool-calls {:optional true}
    [:vector {:max 3}
     [:map {:closed false}
      [:db/id {:optional true} [:int {:min 1 :max 9999}]]
      [:tool-call/name [:string {:min 1}]]]]]])

(def TxEntry
  "What may cross into a different database."
  [:map {:closed false}
   [:transcript/agent-id :string]
   [:transcript/turn :int]
   [:transcript/role [:enum :user :assistant :tool :system]]])

(defn tx-rel
  "No entity-local key, no nil value, no :db/id inside a tool-call, and every
   surviving key kept its value."
  [entry tx]
  (and (not (contains? tx :db/id))
       (not (contains? tx :transcript/parent-msg))
       (not-any? nil? (vals tx))
       (every? #(not (contains? % :db/id)) (:transcript/tool-calls tx))
       (every? (fn [[k v]] (= v (get entry k))) (dissoc tx :transcript/tool-calls))))

(deftrifecta-from-schema entry->tx plan/entry->tx
  {:in          RawEntry
   :out         TxEntry
   :rel         tx-rel
   :idempotent? true
   :num-tests   300})

;; =============================================================================
;; Unit: the decision table, explicitly
;; =============================================================================

(defn- census [legacy target dry?]
  {:agent-id "a1" :legacy-count legacy :target-count target :dry-run? dry?})

(deftest decide-table-test
  (testing "empty legacy wins over every other consideration"
    (is (= :outcome/empty (:adt/variant (plan/decide (census 0 0 false)))))
    (is (= :outcome/empty (:adt/variant (plan/decide (census 0 7 true))))))
  (testing "a dry run reports and never asks for a copy"
    (is (= :outcome/dry-run (:adt/variant (plan/decide (census 5 0 true)))))
    (is (= :outcome/dry-run (:adt/variant (plan/decide (census 5 9 true))))))
  (testing "a target at or past the legacy count is already done"
    (is (= :outcome/skipped (:adt/variant (plan/decide (census 5 5 false)))))
    (is (= :outcome/skipped (:adt/variant (plan/decide (census 5 6 false))))))
  (testing "a short target owes writes"
    (is (= :outcome/copy-required (:adt/variant (plan/decide (census 5 4 false)))))))

(deftest settle-test
  (testing "settle promotes copy-required to migrated and records the count"
    (let [v (plan/decide (census 5 1 false))
          s (plan/settle v 4)]
      (is (= :outcome/migrated (:adt/variant s)))
      (is (= 4 (:migrated s)))
      (is (= 5 (:legacy-count s)))
      (is (= "a1" (:agent-id s)))))
  (testing "settle is a no-op on every other variant"
    (doseq [v [(plan/decide (census 0 0 false))
               (plan/decide (census 5 0 true))
               (plan/decide (census 5 5 false))]]
      (is (= v (plan/settle v 99))))))

(tc/defspec settle-never-invents-a-variant 200
  (prop/for-all [legacy (gen/choose 1 20)
                 target (gen/choose 0 20)
                 n      (gen/choose 0 20)]
    (let [v (plan/decide (census legacy target false))
          s (plan/settle v n)]
      (and (contains? (:variants plan/MigrationOutcome) (:adt/variant s))
           (if (= :outcome/copy-required (:adt/variant v))
             (= :outcome/migrated (:adt/variant s))
             (= v s))))))

;; =============================================================================
;; tally
;; =============================================================================

(deftest tally-test
  (testing "counts agents, sums migrated entries, groups by variant"
    (let [outcomes [(plan/settle (plan/decide (census 5 0 false)) 5)
                    (plan/decide (census 0 0 false))
                    (plan/decide (census 3 3 false))
                    (plan/failed "a4" :migrate/legacy-open-failed)]
          t (plan/tally outcomes)]
      (is (= 4 (:agents t)))
      (is (= 5 (:migrated-entries t)))
      (is (= {:outcome/migrated 1 :outcome/empty 1 :outcome/skipped 1 :outcome/failed 1}
             (:by-status t)))))
  (testing "empty input is a valid report, not a crash"
    (is (= {:agents 0 :migrated-entries 0 :by-status {} :results []}
           (plan/tally [])))))

(tc/defspec tally-conserves-agents 200
  (prop/for-all [ns- (gen/vector (gen/choose 0 10) 0 20)]
    (let [outcomes (map-indexed (fn [i n] (plan/decide (census n 0 false))) ns-)
          t        (plan/tally outcomes)]
      (and (= (count ns-) (:agents t))
           (= (count ns-) (reduce + 0 (vals (:by-status t))))))))
