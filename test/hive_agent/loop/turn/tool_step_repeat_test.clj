(ns hive-agent.loop.turn.tool-step-repeat-test
  "The JVM tool step shares the bb identical-failure streak and configurable gate."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.turn.tool-step :as step]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.config :as config]
            [hive-agent.loop.turn.llm :as turn-llm]
            [hive-agent.loop.hooks :as hooks]))

(defn- call [name args]
  {:content "" :tool_calls [{:id (str name args) :function {:name name :arguments args}}]})

(defn- run [responses results]
  (reduce (fn [streak [response content]]
            (step/repeat-count* streak response
                                (mapv (fn [c] {:tool_call_id (:id c) :content content})
                                      (:tool_calls response))))
          rb/empty-streak (map vector responses results)))

(deftest jvm-streak-counts-only-identical-failures
  (let [c (call "bash" "{\"command\":\"ls\"}")
        other (call "bash" "{\"command\":\"pwd\"}")
        fail "Error: timed out"
        repeated (run [c c c] [fail fail fail])]
    (is (= 3 (:count repeated)))
    (is (rb/tripped? 3 repeated))
    (is (not (rb/tripped? 4 repeated)))
    (is (not (rb/tripped? 0 repeated)) "0 disables the guard")
    (testing "success resets, even when the call is identical"
      (is (= rb/empty-streak (run [c c c c] [fail fail "fine" "fine"]))))
    (testing "new arguments or error restart the streak"
      (is (= 1 (:count (run [c c other] [fail fail fail]))))
      (is (= 1 (:count (run [c c c] [fail fail "Error: denied"])))))))

(deftest process-uses-configured-threshold-and-uncompressed-results
  (let [c (call "bash" "{\"command\":\"ls\"}")
        result (atom "fine")
        threshold (atom 2)
        execute (fn [calls & _] (mapv (fn [{:keys [id]}] {:role "tool" :tool_call_id id :content @result}) calls))
        tick (fn [streak] (step/process! {:agent-id "test" :turn 1 :response c
                                          :total-tool-calls 0 :repeat-count streak
                                          :messages [] :cwd "." :compress-opts {}
                                          :transcript-log nil :sidechain nil}))]
    (with-redefs [turn-llm/execute-tools execute
                  config/resolve-repeat-break (fn [] @threshold)
                  hooks/record-transcript! (fn [& _])]
      (testing "successes never break"
        (let [a (tick rb/empty-streak)
              b (tick (:repeat-count a))
              d (tick (:repeat-count b))]
          (is (= [:recur :recur :recur] (map :type [a b d])))
          (is (= rb/empty-streak (:repeat-count d)))))
      (reset! result "Error: timed out")
      (testing "failures break at configured N"
        (let [a (tick rb/empty-streak)
              b (tick (:repeat-count a))]
          (is (= :recur (:type a)))
          (is (= 1 (:count (:repeat-count a))))
          (is (= :exit (:type b)))))
      (testing "zero disables"
        (reset! threshold 0)
        (let [states (take 5 (iterate (fn [s] (tick (:repeat-count s)))
                                      (tick rb/empty-streak)))]
          (is (every? #(= :recur (:type %)) states))
          (is (= 5 (:count (:repeat-count (last states))))))))))
