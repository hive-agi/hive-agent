(ns hive-agent.sixth-sense.progress-sense-test
  "Deliberate progress shouts are senses; per-turn telemetry is not; a
   receptor tunes the class in or out."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.state :as state]))

(defn- deliberate [agent msg]
  {:agent-id agent :event-type :progress :message msg :project-id "p"
   :deliberate? true})

(defn- telemetry [agent turn]
  {:agent-id agent :event-type :progress :project-id "p" :turn turn
   :task "t" :message (str "bb-ling turn " turn " — tool_calls=[\"bash\"]")})

(deftest one-deliberate-progress-shout-is-one-sense
  (let [s (state/->sensorium {:clock (constantly 1)})]
    (is (= :sense/progress (:sense/class (state/sense! s (deliberate "l1" "verify green")))))
    (is (= [:sense/progress] (mapv :sense/class (:senses (state/drain s nil)))))))

(deftest fifty-telemetry-rows-are-no-sense
  (let [s (state/->sensorium {:clock (constantly 1)})]
    (doseq [t (range 1 51)] (is (nil? (state/sense! s (telemetry "l1" t)))))
    (is (empty? (:senses (state/drain s nil))))))

(deftest deliberate-classification-edges
  (let [cls #(core/perceive classes/default-registry nil % 0)]
    (testing "the JSON spelling of the mark"
      (is (= :sense/progress (:sense/class (cls (assoc (deliberate "a" "m") :deliberate? "true"
                                                       :event-type "progress"))))))
    (testing "a blank deliberate message is no sense"
      (is (nil? (cls (deliberate "a" "  ")))))
    (testing "a deliberate FAILED: step is still an error"
      (is (= :sense/error (:sense/class (cls (deliberate "a" "FAILED: lint"))))))
    (testing "only :progress; a deliberate blocked stays blocked"
      (is (= :sense/blocked (:sense/class (cls (assoc (deliberate "a" "q") :event-type :blocked))))))))

(deftest receptor-tunes-progress
  (let [sense (core/perceive classes/default-registry nil (deliberate "a" "m") 0)]
    (is (core/admits? {} sense) "heard by default")
    (is (core/admits? {:receptor/classes #{:sense/progress}} sense))
    (is (not (core/admits? {:receptor/classes #{:sense/blocked :sense/completed}} sense)))))

(deftest question-shaped-progress-is-an-ask
  (let [cls #(:sense/class (core/perceive classes/default-registry nil % 0))]
    (testing "a deliberate progress message that ends in a question is an ask"
      (is (= :sense/ask (cls (deliberate "a" "Should I split this card into two?"))))
      (is (= :sense/ask (cls (deliberate "a" "merge now or wait for CI? "))))
      (is (= :sense/ask (cls (assoc (deliberate "a" "land it?") :event-type "progress"
                                    :deliberate? "true")))))
    (testing "an explicit asking prefix is an ask"
      (is (= :sense/ask (cls (deliberate "a" "QUESTION: which remote to land on"))))
      (is (= :sense/ask (cls (deliberate "a" "Decision needed - drop the legacy path")))))
    (testing "a question mark mid-message is still progress"
      (is (= :sense/progress (cls (deliberate "a" "tried the cache? no luck, switching to index")))))
    (testing "telemetry phrased as a question is no sense"
      (is (nil? (cls {:agent-id "a" :event-type :progress :message "retry?"}))))
    (testing "a FAILED: step ending in ? stays an error"
      (is (= :sense/error (cls (deliberate "a" "FAILED: lint, retry?")))))))

(deftest question-progress-is-heard-by-an-ask-receptor
  (let [s     (state/->sensorium {:clock (constantly 1)})
        port  (api/sense-port s)]
    (state/sense! s (deliberate "l1" "milestone 1"))
    (state/sense! s (deliberate "l1" "rebase onto staging or merge?"))
    (let [r      (tool/handle-ss port {:command "drain" :classes ["ask" "blocked"]
                                       :consumer "c-ask" :timeout_s 0 :from "oldest"})
          senses (get (json/read-str (:text r)) "senses")]
      (is (not (:isError r)) (:text r))
      (is (= ["ask"] (mapv #(get % "class") senses)))
      (is (= ["rebase onto staging or merge?"] (mapv #(get % "text") senses))))))

(deftest progress-sense-resolves-a-pending-blocker
  (let [s (state/->sensorium {:clock (constantly 1)})]
    (state/sense! s {:agent-id "l1" :event-type :blocked :message "stuck" :project-id "p"})
    (state/sense! s (deliberate "l1" "unstuck, continuing"))
    (is (true? (get-in (first (:senses (state/drain s nil))) [:sense/detail :answered]))
        "the ling reported progress, so its blocker is no longer pending")))

(deftest ss-drain-with-classes-progress-filters
  (let [s    (state/->sensorium {:clock (constantly 1)})
        port (api/sense-port s)]
    (state/sense! s {:agent-id "l1" :event-type :blocked :message "need a call" :project-id "p"})
    (state/sense! s (deliberate "l1" "milestone 1"))
    (doseq [t (range 1 6)] (state/sense! s (telemetry "l1" t)))
    (state/sense! s {:agent-id "l2" :event-type :completed :message "done" :project-id "p"})
    (let [r      (tool/handle-ss port {:command "drain" :classes ["progress"]
                                       :consumer "c-progress" :timeout_s 0 :from "oldest"})
          senses (get (json/read-str (:text r)) "senses")]
      (is (not (:isError r)) (:text r))
      (is (= ["progress"] (mapv #(get % "class") senses)))
      (is (= ["milestone 1"] (mapv #(get % "text") senses))))))
