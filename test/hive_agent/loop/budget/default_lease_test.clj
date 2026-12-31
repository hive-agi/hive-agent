;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.budget.default-lease-test
  "The lease of a run whose spawn names no size: 80 turns, chosen from the
   recorded runs (LEASE-DEFAULTS), and the bounds that go with it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.budget :as budget]))

(defn- bounds [lease]
  (select-keys lease [:granted :hard-cap :ceiling :max-extensions]))

(def ^:private default-bounds
  {:granted 80 :hard-cap 320 :ceiling 1000 :max-extensions 3})

(deftest a-lease-without-a-size
  (is (= default-bounds (bounds (budget/initial {})))
      "the hard cap is the first grant and its three extensions; past 1000
       turns the answer is another strategy, not more turns")
  (testing "every way to start a run without naming a size gives it"
    (is (= default-bounds (bounds (budget/initial {:max-turns nil}))))
    (is (= default-bounds (bounds (bba/budget-from-config {}))))
    (is (= default-bounds (bounds (bba/budget-from-config {:turn-budget {:judge :policy}})))))
  (testing "a continued run gets it past the turns already spent"
    (is (= {:granted 110 :hard-cap 350 :ceiling 1030 :max-extensions 3}
           (bounds (bba/budget-from-config {:start-turn 30}))))))

(deftest a-size-or-a-bound-the-caller-names-wins
  (is (= {:granted 120 :hard-cap 480 :ceiling 2400 :max-extensions 3}
         (bounds (bba/budget-from-config {:turn-budget {:initial 120}})))
      "a named size keeps its own multiples")
  (is (= 400 (:ceiling (budget/initial {:ceiling 400}))))
  (is (nil? (:ceiling (budget/initial {:ceiling nil}))) "nil is no limit"))

(deftest a-bare-kernel-run-gets-the-default-first-grant
  (let [calls (atom 0)
        tool  {:tool_calls [{:id "t" :type "function" :function {:name "look" :arguments "{}"}}]}
        out   (bb-ling/run-bb-ling {:task "t" :repeat-break 0
                                    :llm-fn (fn [_ _] (swap! calls inc) tool)})]
    (is (= :outcome/max-turns (:adt/variant out)))
    (is (= 80 @calls))))
