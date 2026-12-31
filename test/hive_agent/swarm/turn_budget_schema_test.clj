(ns hive-agent.swarm.turn-budget-schema-test
  "The ling-wave `turn_budget` schema advertises exactly the lease the kernel
   reads: every judge it lists is a registered `budget/adjudicate` method, and
   the vitals keys (ceiling, judge_to) are on the surface."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.hivemind-judge]
            [hive-agent.swarm.mcp-tool :as mcp-tool]
            [hive-agent.swarm.wave-params :as wp]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- turn-budget-props []
  (get-in mcp-tool/tool-def [:inputSchema :properties "turn_budget" :properties]))

(deftest every-advertised-judge-is-a-registered-method
  (let [judges (get-in (turn-budget-props) ["judge" :enum])]
    (is (= #{"vitals" "policy" "llm" "hivemind"} (set judges)))
    (doseq [j judges]
      (is (contains? (methods budget/adjudicate) (keyword j))
          (str j " is advertised but no adjudicate method handles it")))))

(deftest the-vitals-lease-keys-are-on-the-surface
  (testing "advertised"
    (is (contains? (turn-budget-props) "ceiling"))
    (is (contains? (turn-budget-props) "judge_to")))
  (testing "and the normalizer keeps them"
    (is (= {:judge :vitals :ceiling 400 :judge-to ["coordinator:a" "coordinator:b"]}
           (wp/normalize-turn-budget {"judge" "vitals" "ceiling" 400
                                      "judge_to" ["coordinator:a" "coordinator:b"]})))))

(deftest the-surface-states-the-lease-a-spawn-really-gets
  (let [text (fn [k] (get-in (turn-budget-props) [k :description]))
        b    (budget/initial {})]
    (is (= "First grant of turns (default 80)." (text "initial")))
    (is (= 80 (:granted b)))
    (is (re-find #"default 4x initial" (text "hard_cap")))
    (is (= 320 (:hard-cap b)))
    (is (re-find #"default 20x initial, 1000 when initial is not given" (text "ceiling")))
    (is (= 1000 (:ceiling b)))))
