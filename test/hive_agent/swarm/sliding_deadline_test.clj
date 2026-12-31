;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.swarm.sliding-deadline-test
  "A wave collect under :deadline-policy :sliding re-arms its deadline while
   any member's turn count still advances, bounded by a wall, so a member
   granted more turns is not folded as :pending by the clock that suited its
   first grant."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.headless-adapter :as ha]
            [hive-agent.swarm.ling-wave :as lw]))

(deftest the-deadline-slides-only-on-progress-and-never-past-the-wall
  (let [p0 {:deadline 1000 :turns {}}
        p1 (lw/slide-deadline p0 {"a" 1 "b" nil} 500 1000 10000)]
    (is (= 1500 (:deadline p1)) "first observation counts as progress")
    (is (= {"a" 1 "b" nil} (:turns p1)))
    (is (= 1500 (:deadline (lw/slide-deadline p1 {"a" 1 "b" nil} 900 1000 10000)))
        "no progress, no re-arm")
    (is (= 2400 (:deadline (lw/slide-deadline p1 {"a" 2 "b" nil} 1400 1000 10000))))
    (is (= 10000 (:deadline (lw/slide-deadline p1 {"a" 5} 9800 1000 10000)))
        "never past the wall")
    (testing "a nil turn count (member not started) is not progress"
      (is (= 1500 (:deadline (lw/slide-deadline p1 {"a" 1 "b" nil} 1200 1000 10000)))))))

(defn- echo-backend [scripts]
  (ha/make-agentic-loop-backend
    (bba/make-bb-loop-factory {:provider (bbp/->echo scripts)})
    :echo-sliding-test #{:cap/multi-turn}))

(deftest a-sliding-collect-still-folds-a-finished-wave
  (let [w (lw/->ling-wave (echo-backend [{:content "r0"} {:content "r1"}]))]
    (try
      (let [h   (lw/launch! w {:task "ping" :providers [{:provider :venice} {:provider :groq}]})
            out (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000 :deadline-policy :sliding})]
        (is (= 2 (count out)))
        (is (every? #(= :completed (:status %)) out))
        (testing "the lease reaches the member's result"
          (is (every? #(map? (get-in % [:result :budget])) out))))
      (finally (lw/dispose! w)))))

(deftest a-member-turn-budget-reaches-the-spawn-and-a-truncation-reaches-the-fold
  (let [tc {:tool_calls [{:id "t" :type "function" :function {:name "nope" :arguments "{}"}}]}
        w  (lw/->ling-wave (echo-backend [tc tc {:content "ran out, here is my report"}]))]
    (try
      (let [h   (lw/launch! w {:task "ping"
                               :providers [{:provider :venice :turn-budget {:initial 2 :hard-cap 9}}]})
            out (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})
            m   (first out)]
        (testing "the member's lease is the one the spawn declared"
          (is (= 2 (get-in m [:result :budget :granted])))
          (is (= 9 (get-in m [:result :budget :hard-cap]))))
        (testing "a member that ran out is a completed member that says so"
          (is (= :completed (:status m)))
          (is (= :max-turns (:termination m)))
          (is (true? (get-in m [:result :max-turns?])))
          (is (re-find #"here is my report" (get-in m [:result :result])) "the wrap-up report travelled")))
      (finally (lw/dispose! w)))))
