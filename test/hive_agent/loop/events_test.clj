(ns hive-agent.loop.events-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.events :as loop-events]))

(deftest loop-event-bridge-is-quiet-without-handlers
  (testing "loop event bridge returns event vectors without requiring observers"
    (is (= :loop/turn-started
           (first (loop-events/turn-started! {:agent-id "a1"
                                              :turn 1
                                              :strategy :default}))))
    (is (= :llm/response-received
           (first (loop-events/llm-response-received! {:agent-id "a1"
                                                       :turn 1
                                                       :model "m"
                                                       :response {:content "ok"}}))))
    (is (= :tools/execution-requested
           (first (loop-events/tool-execution-requested! {:agent-id "a1"
                                                          :turn 1
                                                          :tool-calls []}))))
    (is (= :tools/execution-completed
           (first (loop-events/tool-execution-completed! {:agent-id "a1"
                                                          :turn 1
                                                          :tool-results []}))))))
