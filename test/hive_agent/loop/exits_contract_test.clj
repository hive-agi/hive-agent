(ns hive-agent.loop.exits-contract-test
  "Trifectas from the registered contracts of hive-agent.loop.exits.builders
   (and its facade hive-agent.loop.exits), and their coverage gate."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.loop.exits :as exits]
            [hive-agent.loop.exits.builders :as b]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [malli.core :as m]))

(def ^:private Agent [:string {:min 1 :max 6}])
(def ^:private N [:int {:min 0 :max 50}])
(def ^:private Turn [:int {:min 1 :max 50}])
(def ^:private Kg [:maybe [:enum "/tmp/kg" "/tmp/k2"]])
(def ^:private Text [:maybe [:string {:max 12}]])

(defn- out-of [sym] (last (get b/contracts sym)))

(deftrifecta-from-schema completed
  hive-agent.loop.exits.builders/completed
  {:in          [:cat Agent Turn N Kg Text]
   :out         (out-of 'completed)
   :rel         (fn [[agent turn calls kg content] [o log]]
                  (and (= (or content "") (:result o)) (= turn (:turns o))
                       (= calls (:tool-calls-made o)) (= kg (:kg-path o))
                       (= log (format "[loop] Agent %s completed in %d turns, %d tool calls" agent turn calls))))
   :golden-path "test/golden/loop/exits-completed.edn"
   :num-tests   100})

(deftrifecta-from-schema aborted
  hive-agent.loop.exits.builders/aborted
  {:in          [:cat Agent Turn N Kg]
   :out         (out-of 'aborted)
   :rel         (fn [[_ turn calls _] [o _]]
                  (and (= (dec turn) (:turns o)) (= calls (:tool-calls-made o))))
   :golden-path "test/golden/loop/exits-aborted.edn"
   :num-tests   100})

(deftrifecta-from-schema max-turns-exceeded
  hive-agent.loop.exits.builders/max-turns-exceeded
  {:in          [:cat Agent Turn N Kg N Text]
   :out         (out-of 'max-turns-exceeded)
   :rel         (fn [[_ turn _ _ max-turns content] [o _]]
                  (and (= (dec turn) (:turns o))
                       (= (str (or content "") "\n\n[WARNING: Max turns (" max-turns ") exceeded]")
                          (:result o))))
   :golden-path "test/golden/loop/exits-max-turns-exceeded.edn"
   :num-tests   100})

(deftrifecta-from-schema repeat-break
  hive-agent.loop.exits.builders/repeat-break
  {:in          [:cat Agent Turn N [:vector {:max 3} [:map [:id :string]]] Kg
                 [:vector {:max 3} [:map [:content {:optional true} Text]]]]
   :out         (out-of 'repeat-break)
   :rel         (fn [[_ turn calls tool-calls _ results] [o _]]
                  (and (= turn (:turns o))
                       (= (+ calls (count tool-calls)) (:tool-calls-made o))
                       (= (or (:content (last results)) "Task completed.") (:result o))))
   :golden-path "test/golden/loop/exits-repeat-break.edn"
   :num-tests   100})

(deftrifecta-from-schema constraint-hit-via-strategy
  hive-agent.loop.exits.builders/constraint-hit-via-strategy
  {:in          [:cat Agent Turn N Kg
                 [:map [:result {:optional true} [:map [:constraint {:optional true}
                                                        [:enum :max-turns :budget-exceeded]]]]]]
   :out         (out-of 'constraint-hit-via-strategy)
   :rel         (fn [[_ _ _ _ next-state] [o _]]
                  (= (or (get-in next-state [:result :constraint]) :unknown) (:constraint o)))
   :golden-path "test/golden/loop/exits-constraint-hit-via-strategy.edn"
   :num-tests   100})

(deftrifecta-from-schema constraint-budget
  hive-agent.loop.exits.builders/constraint-budget
  {:in          [:cat Agent Turn N Kg [:map [:limit [:double {:min 0 :max 9}]] [:cost-usd [:double {:min 0 :max 9}]]]]
   :out         (out-of 'constraint-budget)
   :rel         (fn [[_ turn _ _ c] [o _]]
                  (and (= (dec turn) (:turns o))
                       (= {:cost-at-hit (:cost-usd c) :budget-limit (:limit c)} (:detail o))))
   :golden-path "test/golden/loop/exits-constraint-budget.edn"
   :num-tests   100})

(deftest the-facade-forwards-each-builder-verbatim
  (let [args {'unsupported-state ["a" 3 2 "/tmp/kg"] 'aborted [3 2 "/tmp/kg"]
              'constraint-max-turns [3 2 "/tmp/kg" {:limit 3 :turn 3}]
              'constraint-budget [3 2 "/tmp/kg" {:limit 1.0 :cost-usd 1.5}]
              'max-turns-exceeded [3 2 "/tmp/kg" 2 "t"]
              'time-budget [3 2 {:kg-path "/tmp/kg" :content "t" :ms 500}] 'illegal-transition [3 2 "/tmp/kg" :e]
              'completed [3 2 "/tmp/kg" "t"] 'aborted-via-strategy [3 2 "/tmp/kg"]
              'max-turns-via-strategy [3 2 "/tmp/kg" 2 "t"]
              'constraint-hit-via-strategy [3 2 "/tmp/kg" {}]
              'repeat-break [3 2 [{:id "x"}] "/tmp/kg" [{:content "r"}]]
              'executing-fallthrough [3 2 "/tmp/kg" "t"] 'error [3 2 "/tmp/kg" "boom"]}]
    (is (= (set (keys b/contracts)) (set (keys args))) "every builder is exercised")
    (doseq [[sym xs] args
            :let [xs  (if (= 'unsupported-state sym) (into [:idle] xs) (into ["a1"] xs))
                  via (apply @(ns-resolve 'hive-agent.loop.exits sym) xs)]]
      (is (= (apply @(ns-resolve 'hive-agent.loop.exits.builders sym) xs) via) (str sym))
      (is (m/validate (last (get b/contracts sym)) via) (str sym " satisfies its contract"))
      (is (str/starts-with? (second via) "[loop] ")))))

(deftest-contract-coverage exits-contract-coverage
  {:paths  ["src/hive_agent/loop/exits.clj" "src/hive_agent/loop/exits/builders.clj"]
   :exempt {}})
