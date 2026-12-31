(ns hive-agent.runtime.codex-continuation-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.rpc-driver-test :as fixture]
            [hive-agent.runtime.codex-driver :as codex]
            [hive-agent.runtime.worker :as worker]))

(deftest resume-preserves-policy-and-owned-turn-output
  (let [{:keys [factory calls closed exited]}
        (fixture/fixture
          (fn [method params callbacks]
            (if (= "thread/resume" method)
              (do ((:on-notification callbacks)
                   {:method "item/agentMessage/delta"
                    :params {:threadId "thread" :turnId "old-turn" :delta "old output"}})
                  [{:error :rpc/timeout} {:ok {:thread {:id "thread"}}}])
              (fixture/codex-script method params callbacks))))
        output (atom [])]
    (deliver exited true)
    (is (= {:state :succeeded :native-session "thread"}
           (worker/execute-session! (codex/driver factory) "run" "follow-up" "thread"
                                    #(swap! output conj %) (constantly false))))
    (is (= [{:role :assistant :content "answer"}] @output))
    (is (= 1 (count (filter #(= "thread/resume" (second %)) @calls))))
    (is (not-any? #(= "thread/start" (second %)) @calls))
    (is (= {:threadId "thread" :cwd "/tmp/hive-workspace" :modelProvider "openai"
            :approvalPolicy "never" :sandbox "read-only"}
           (nth (first (filter #(= "thread/resume" (second %)) @calls)) 2)))
    (is (true? (deref closed 1000 false)))))

(deftest wrong-or-missing-resume-never-prompts-or-starts-a-replacement
  (doseq [reply [{:ok {:thread {:id "foreign"}}} {:error :rpc/unavailable}]]
    (let [{:keys [factory calls exited]}
          (fixture/fixture
            (fn [method params callbacks]
              (if (= "thread/resume" method) [reply]
                (fixture/codex-script method params callbacks))))]
      (deliver exited true)
      (is (= :failed (:state (worker/execute-session! (codex/driver factory)
                             "run" "follow-up" "thread" identity (constantly false)))))
      (is (not-any? #(contains? #{"thread/start" "turn/start"} (second %)) @calls)))))

(deftest initial-turn-returns-native-coordinate
  (let [{:keys [factory exited]} (fixture/fixture fixture/codex-script)]
    (deliver exited true)
    (is (= {:state :succeeded :native-session "thread"}
           (worker/execute-session! (codex/driver factory) "run" "hello" nil
                                    identity (constantly false))))))
