(ns hive-agent.sixth-sense.own-shout-project-test
  "A ling's own shouts against a STUB registry: a sense is never \"global\"
   for an agent the registry knows."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.state :as state]))

(defn- rig
  "A sensorium whose project resolver is the stub registry `projects`
   {agent project}; every lookup is recorded."
  [projects]
  (let [lookups (atom [])]
    {:s       (state/->sensorium {:clock      (constantly 777)
                                  :project-fn (fn [a] (swap! lookups conj a) (get projects a))})
     :lookups lookups}))

(defn- senses [s] (:senses (state/drain s nil)))

(defn- completion
  ([agent] (completion agent {}))
  ([agent extra]
   (merge {:agent-id agent :event-type :completed :shout-id (str agent "-done")
           :message "PR: https://gitea.example/pulls/9"}
          extra)))

(deftest own-shout-without-a-project-is-resolved
  (testing "stamped \"global\""
    (let [{:keys [s lookups]} (rig {"p1" "hive-agent"})]
      (state/sense! s (completion "p1" {:project-id "global"}))
      (is (= ["hive-agent"] (map :sense/project (senses s))))
      (is (= ["p1"] @lookups))))
  (testing "sent with no project at all"
    (let [{:keys [s]} (rig {"p2" "hive-agent"})]
      (state/sense! s (completion "p2"))
      (is (= ["hive-agent"] (map :sense/project (senses s))))))
  (testing "every class, not only completions"
    (let [{:keys [s]} (rig {"p3" "hive-agent"})]
      (state/sense! s {:agent-id "p3" :event-type :blocked :project-id "global"
                       :shout-id "b3" :message "need creds"})
      (is (= [[:sense/blocked "hive-agent"]]
             (map (juxt :sense/class :sense/project) (senses s)))))))

(deftest resolution-order
  (testing ":data :project-id beats the registry"
    (let [{:keys [s lookups]} (rig {"q1" "hive-mcp"})]
      (state/sense! s (completion "q1" {:project-id "global" :data {:project-id "dirge"}}))
      (is (= ["dirge"] (map :sense/project (senses s))))
      (is (= [] @lookups))))
  (testing "a real project on the shout is kept and the registry is not asked"
    (let [{:keys [s lookups]} (rig {"q2" "hive-mcp"})]
      (state/sense! s (completion "q2" {:project-id "hive-agent"}))
      (is (= ["hive-agent"] (map :sense/project (senses s))))
      (is (= [] @lookups))))
  (testing "an agent the registry does not know keeps what it said"
    (let [{:keys [s]} (rig {})]
      (state/sense! s (completion "q3" {:project-id "global"}))
      (state/sense! s (completion "q4"))
      (is (= ["global" nil] (map :sense/project (senses s))))))
  (testing "a throwing registry degrades to what the shout said"
    (let [s (state/->sensorium {:project-fn (fn [_] (throw (ex-info "down" {})))})]
      (state/sense! s (completion "q5" {:project-id "global"}))
      (is (= ["global"] (map :sense/project (senses s)))))))

(deftest registered-ling-run-is-one-sense-with-its-project
  (let [{:keys [s lookups]} (rig {"r1" "hive-agent"})]
    (state/sense! s (completion "r1" {:project-id "global"}))
    (state/sense! s {:agent-id "r1" :event-type :completed :project-id "global"
                     :message "bb-ling exit — variant=completed turns=3 tool-calls=2"})
    (state/sense! s {:agent-id "r1" :event-type :completed :project-id "global"
                     :message "Completed turns=3 tool-calls=2" :data {:turns 3 :tool-calls 2}})
    (let [[sense :as all] (senses s)]
      (is (= 1 (count all)))
      (is (= "hive-agent" (:sense/project sense)))
      (is (= #{:loop-exit :spawn-completed} (get-in sense [:sense/detail :exits]))))
    (is (= ["r1"] @lookups) "later lines reuse the first sense's project")))
