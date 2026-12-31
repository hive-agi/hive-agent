(ns hive-agent.loop.exits-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.exits :as exits]
            [hive-agent.loop.outcomes :as outcomes]))

(defn- ->result [outcome]
  (outcomes/outcome->result-map outcome))

(deftest unsupported-state-builds-error-outcome-and-log
  (let [[outcome log-msg] (exits/unsupported-state :idle "a1" 3 2 "/tmp/kg")]
    (is (= {:result "Strategy stepped into :idle (unsupported in run-agent)"
            :turns 3
            :tool-calls-made 2
            :kg-path "/tmp/kg"
            :error true}
           (->result outcome)))
    (is (= "[loop] Agent a1 unsupported state :idle at turn 3" log-msg))))

(deftest aborted-uses-prior-turn-count
  (let [[outcome log-msg] (exits/aborted "a1" 5 7 "/tmp/kg")
        rm (->result outcome)]
    (is (= 4 (:turns rm)) "turn-1 because abort fires before the failing turn ran")
    (is (= 7 (:tool-calls-made rm)))
    (is (= "/tmp/kg" (:kg-path rm)))
    (is (= "[loop] Agent a1 aborted at turn 5" log-msg))))

(deftest constraint-max-turns-includes-detail
  (let [constraint {:limit 10 :turn 11}
        [outcome _] (exits/constraint-max-turns "a1" 11 4 "/tmp/kg" constraint)
        rm (->result outcome)]
    (is (= :max-turns (:constraint rm)))
    (is (= 10 (:turns rm)))
    ;; :detail lives on the ADT, not the legacy result map
    (is (= {:max-turns-limit 10 :turn-at-hit 11} (:detail outcome)))))

(deftest constraint-budget-includes-detail
  (let [constraint {:limit 1.5 :cost-usd 1.7}
        [outcome _] (exits/constraint-budget "a1" 6 2 "/tmp/kg" constraint)
        rm (->result outcome)]
    (is (= :budget-exceeded (:constraint rm)))
    (is (= {:cost-at-hit 1.7 :budget-limit 1.5} (:detail outcome)))))

(deftest max-turns-exceeded-warning-format
  (let [[outcome log-msg] (exits/max-turns-exceeded "a1" 6 3 "/tmp/kg" 5 "tail")
        rm (->result outcome)]
    (is (= "tail\n\n[WARNING: Max turns (5) exceeded]" (:result rm)))
    (is (= 5 (:turns rm)) "max-turns uses dec turn")
    (is (= "[loop] Max turns (5) exceeded for agent a1" log-msg))))

(deftest max-turns-exceeded-handles-nil-content
  (let [[outcome _] (exits/max-turns-exceeded "a1" 6 3 "/tmp/kg" 5 nil)]
    (is (= "\n\n[WARNING: Max turns (5) exceeded]"
           (:result (->result outcome))))))

(deftest illegal-transition-mentions-error
  (let [[outcome _] (exits/illegal-transition "a1" 4 1 "/tmp/kg" :bad-event)
        rm (->result outcome)]
    (is (= "Illegal strategy transition: :bad-event" (:result rm)))
    (is (true? (:error rm)))))

(deftest completed-defaults-content-to-empty
  (let [[outcome log-msg] (exits/completed "a1" 7 3 "/tmp/kg" nil)
        rm (->result outcome)]
    (is (= "" (:result rm)))
    (is (= 7 (:turns rm)))
    (is (= "[loop] Agent a1 completed in 7 turns, 3 tool calls" log-msg))))

(deftest aborted-via-strategy-uses-current-turn
  (let [[outcome log-msg] (exits/aborted-via-strategy "a1" 5 2 "/tmp/kg")]
    (is (= 5 (:turns (->result outcome))) "no dec under strategy-driven abort")
    (is (= "[loop] Agent a1 aborted via strategy at turn 5" log-msg))))

(deftest max-turns-via-strategy-warning
  (let [[outcome _] (exits/max-turns-via-strategy "a1" 6 2 "/tmp/kg" 5 "ok")]
    (is (= "ok\n\n[WARNING: Max turns (5) exceeded]"
           (:result (->result outcome))))))

(deftest constraint-hit-via-strategy-extracts-constraint-key
  (let [next-state {:result {:constraint :budget-exceeded}}
        [outcome _] (exits/constraint-hit-via-strategy "a1" 4 1 "/tmp/kg" next-state)
        rm (->result outcome)]
    (is (= :budget-exceeded (:constraint rm)))
    (is (= {} (:detail outcome))))
  (testing "missing constraint key falls back to :unknown"
    (let [[outcome _] (exits/constraint-hit-via-strategy "a1" 4 1 "/tmp/kg" {})]
      (is (= :unknown (:constraint (->result outcome)))))))

(deftest repeat-break-uses-last-tool-content-and-bumps-tool-count
  (let [tool-calls [{:id "t1"}]
        tool-results [{:role "tool" :content "Final"}]
        [outcome log-msg] (exits/repeat-break "a1" 3 4 tool-calls "/tmp/kg" tool-results)
        rm (->result outcome)]
    (is (= "Final" (:result rm)))
    (is (= 5 (:tool-calls-made rm)) "previous + tool-calls.count")
    (is (= "[loop] Agent a1 repeat-break at turn 3" log-msg)))
  (testing "missing tool content falls back to placeholder"
    (let [[outcome _] (exits/repeat-break "a1" 3 4 [{:id "t1"}] "/tmp/kg" [{}])]
      (is (= "Task completed." (:result (->result outcome)))))))

(deftest executing-fallthrough-treated-as-completed
  (let [[outcome log-msg] (exits/executing-fallthrough "a1" 9 3 "/tmp/kg" "tail")]
    (is (= "tail" (:result (->result outcome))))
    (is (= "[loop] Agent a1 completed (executing-fallthrough) in 9 turns" log-msg))))

(deftest error-stringifies-content
  (let [[outcome log-msg] (exits/error "a1" 4 2 "/tmp/kg" {:msg "boom"})
        rm (->result outcome)]
    (is (= "{:msg \"boom\"}" (:result rm)))
    (is (= "[loop] Agent a1 error at turn 4" log-msg))))
