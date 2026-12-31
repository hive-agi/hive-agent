(ns hive-agent.loop.bb-ling-turn-test
  "EPOCH-T7 regression: the kernel must thread a monotonic :turn counter
   into the state passed to llm-fn — never a frozen turn=1."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-ling :as bb-ling]))

(defn- scripted-llm
  "llm-fn that records (:turn state) per call and emits n tool-call turns
   before a final text response."
  [seen n]
  (fn [_ctx state]
    (swap! seen conj (:turn state))
    (if (< (count @seen) (inc n))
      {:tool_calls [{:id (str "t" (count @seen))
                     :function {:name "x" :arguments "{}"}}]}
      {:content "done"})))

(deftest kernel-threads-monotonic-turn
  (let [seen (atom [])
        outcome (bb-ling/run-bb-ling {:task "t" :llm-fn (scripted-llm seen 4)})]
    (testing "state :turn advances every iteration"
      (is (= [0 1 2 3 4] @seen)))
    (testing "driver turn count matches"
      (is (= 5 (:turns outcome)))
      (is (= :outcome/completed (:adt/variant outcome))))))

(deftest max-turns-still-enforced
  (let [seen (atom [])
        outcome (bb-ling/run-bb-ling {:task "t"
                                      :max-turns 3
                                      :llm-fn (scripted-llm seen 99)})]
    (is (= :outcome/max-turns (:adt/variant outcome)))
    (is (= [0 1 2] @seen))))
