(ns hive-agent.swarm.ling-wave-timeout-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.ling-wave :as lw]))

(def normalized-timeout
  {:status :timeout :turns nil :tool-calls nil
   :result "{:timeout true}" :error? false :timeout? true})

(deftest timeout-envelope-does-not-complete-a-member
  (let [results (atom {})
        delegated (atom [])
        prior (fn [_ event] (swap! delegated conj event) {:delegate :kept})
        sink (#'lw/completion-handler results prior :completed)]
    (doseq [result [{:timeout true} normalized-timeout]]
      (let [event [:headless/dispatch-completed
                   {:agent-id "member" :task-id "task" :result result}]]
        (is (= {:delegate :kept} (sink {} event)))
        (is (empty? @results))))
    (is (= 2 (count @delegated)))
    (let [done {:agent-id "member" :task-id "task" :turns 3
                :result {:status :completed :result "finished"}}]
      (sink {} [:headless/dispatch-completed done])
      (is (= :completed (get-in @results ["member" :status])))
      (is (= (:result done) (get-in @results ["member" :result]))))))

(deftest only-explicit-transport-markers-are-timeouts
  (doseq [result [nil "{:timeout true}" {:timeout false}
                  {:result "{:timeout true}"}
                  {:status :completed :timeout? true}
                  {:status :timeout :timeout? false}
                  {:status :timeout} {:timeout? true}]]
    (is (false? (lw/collect-timeout? result)) (pr-str result))))

(defspec timeout-classification-survives-result-normalization 100
  (prop/for-all [text gen/string-alphanumeric
                 turns (gen/choose 0 1000)]
    (let [normalized (assoc normalized-timeout :result text :turns turns)]
      (and (true? (lw/collect-timeout? {:timeout true}))
           (true? (lw/collect-timeout? normalized))
           (false? (lw/collect-timeout? (assoc normalized :status :completed)))))))
