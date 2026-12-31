(ns hive-agent.loop.resume-register-test
  "A spawn that RESUMES a chat-point run is registered with the host like a
   fresh spawn (its task is collectable, its row is a dispatch target) and its
   turn lease keeps the caller's ceiling across the resume."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-spi.addon.headless :as headless]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.loop.run-guard :as run-guard]))

(defn- stub-loop [seen cfg]
  (let [st (atom (ss/agent-session-state :session/idle))]
    (reset! seen cfg)
    (reify agentic/IAgenticLoop
      (session-state [_] @st)
      (start! [_ _] (reset! st (ss/agent-session-state :session/done)) {:session-id "s"})
      (send-message! [_ _] {:queued? false :reason :not-running})
      (collect-response! [_ _] {:result "ok"})
      (abort! [_] {:aborted? true})
      (cost [_] {:total-cost-usd 0.0 :turns 1})
      (transcript [_] []))))

(deftest continue-from-carries-the-ceiling-past-the-spent-turns
  (let [lease (budget/initial {:max-turns 50 :ceiling 150})
        b     (budget/continue-from lease 100)]
    (is (= 250 (:ceiling b)) "the ceiling is per lease, shifted with the grant")
    (is (<= (budget/limit b) (:ceiling b)) "the grant never starts past its ceiling")
    (is (= 150 (:granted b)))
    (testing "a lease with no ceiling stays unbounded"
      (is (nil? (:ceiling (budget/continue-from (budget/initial {:max-turns 5 :ceiling nil}) 12)))))))

(deftest a-resumed-spawn-keeps-its-turn-ceiling-in-the-loop-budget
  (let [cfg {:turn-budget {:initial 50 :ceiling 150} :start-turn 100}
        b   (bba/budget-from-config cfg)]
    (is (= 250 (:ceiling b)))
    (is (= 100 (:used b)))
    (is (= 50 (budget/remaining b)))))

(deftest a-resumed-spawn-is-registered-for-collect-and-dispatch
  (run-guard/reset-all!)
  (finished/reset-all!)
  (let [seen    (atom nil)
        id      "resume-register-ling"
        backend (adapter/make-agentic-loop-backend
                 (fn [_ cfg] (stub-loop seen cfg)) :test #{})
        ctx     {:id id :cwd "/tmp"
                 :resume {:run-id "parent-run"}
                 :turn-budget {:initial 50 :ceiling 150}}
        record! (requiring-resolve 'hive-mcp.tools.swarm.channel/dispatched-task?)
        tasks   (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-all-tasks)]
    (try
      (headless/headless-spawn! backend ctx {:task "Continue the resumed run" :first-turn-grace-ms 0})
      (let [config @seen
            task-id (:task-id config)]
        (is (= {:run-id "parent-run"} (:resume config)) "the resume reaches the loop config")
        (is (= {:initial 50 :ceiling 150} (:turn-budget config)) "and so does the lease spec")
        (is (some? task-id) "a resumed spawn with a task mints a task id")
        (when record!
          (is (record! task-id) "collect by task_id waits on it instead of answering unknown id"))
        (when tasks
          (is (some #(= (str task-id) (str (:task/id %))) (tasks))
              "collect by agent_id finds the task row")))
      (finally
        (run-guard/reset-all!)
        (finished/reset-all!)))))
