(ns hive-agent.loop.headless-step-test
  "Characterization of one agentic-loop dispatch step through its ports."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.inbox-order :as inbox-order]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.session-registry :as sreg]))

(defn- test-loop
  [{:keys [state sent collect events observe-start]
    :or {events (atom [])}
    :as options}]
  (let [state (atom (ss/agent-session-state (or state :session/idle)))
        fixture
        {:events events
         :loop
         (reify agentic/IAgenticLoop
           (session-state [_] @state)
           (start! [_ config]
             (when observe-start (observe-start))
             (swap! events conj [:start config])
             (reset! state (ss/agent-session-state :session/running))
             {:session-id "step-test"})
           (send-message! [_ task]
             (swap! events conj [:send task])
             (if (contains? options :sent) sent {:queued? true}))
           (collect-response! [_ options]
             (swap! events conj [:collect options])
             (or collect {:result "collected"}))
           (abort! [_] {:aborted? true})
           (cost [_] {:turns 0})
           (transcript [_] []))}]
    fixture))

(defn- test-registry [events]
  (let [sessions (atom {})]
    {:sessions sessions
     :registry
     (reify
       sreg/ISessionLookup
       (find-session [_ ling-id] (get @sessions ling-id))
       (session-count [_] (count @sessions))
       sreg/ISessionRegistry
       (register! [_ ling-id loop]
         (swap! events conj [:register ling-id loop])
         (swap! sessions assoc ling-id loop)
         ling-id)
       (deregister! [_ ling-id]
         (swap! sessions dissoc ling-id)
         ling-id)
       (reconcile! [_] {:reconciled 0 :remaining (count @sessions)}))}))

(defn- reset-run-state [f]
  (run-guard/reset-all!)
  (finished/reset-all!)
  (f)
  (run-guard/reset-all!)
  (finished/reset-all!))

(use-fixtures :each reset-run-state)

(defn- step!
  [{:keys [loop task-opts retry? seen-token factory-loop config events ling-id registry]
    :or {retry? false config {:provider "step-provider"}
         events (atom [])}
    :as options}]
  (let [task-opts (merge {:task "characterize" :run-end-wait-ms 0} task-opts)
        ling-id (or ling-id (str "step-" (random-uuid)))
        {:keys [registry]} (if registry {:registry registry} (test-registry events))
        seen-token (if (contains? options :seen-token)
                     seen-token
                     (finished/current-run ling-id))]
    ((var-get #'adapter/step-agentic-loop!)
     loop task-opts 17 registry ling-id
     (fn [_ id-config]
       (swap! events conj [:factory id-config])
       factory-loop)
     #(do (swap! events conj :config) config)
     retry? seen-token)))

(deftest running-loop-queues-and-hands-off-its-ling-sequence
  (let [{:keys [loop events]} (test-loop {:state :session/running})
        ling-id (str "step-" (random-uuid))
        task-opts {:ling-seq {:epoch "characterization" :seq 7}}
        answer (step! {:loop loop :task-opts task-opts :ling-id ling-id})]
    (is (= {:queued true} answer))
    (is (= [[:send "characterize"]] @events))
    (is (inbox-order/released? ling-id "characterization" 7))
    (inbox-order/forget! ling-id)))

(deftest live-inbox-refusal-is-finalizing-with-a-present-nil-run
  (let [{:keys [loop events]} (test-loop {:state :session/idle
                                          :sent {:queued? false :reason :busy}})
        ling-id (str "step-" (random-uuid))
        answer (do (run-guard/claim! ling-id loop (constantly true))
                   (step! {:loop loop :ling-id ling-id}))]
    (is (= {:finalizing {:run nil :wait-ms 0}} answer))
    (is (contains? (:finalizing answer) :run))
    (is (= [[:send "characterize"]] @events))))

(deftest idle-loop-starts-then-collects-with-its-run-tagged
  (let [{:keys [loop events]} (test-loop {:collect {:result "idle" :optional nil}})
        ling-id (str "step-" (random-uuid))
        ling-seq {:epoch "idle-order" :seq 8}
        answer (step! {:loop loop :ling-id ling-id
                       :task-opts {:task-id "task-1" :kanban-task-id "card-1"
                                   :ling-seq ling-seq}})]
    (is (= {:result "idle" :optional nil} answer))
    (is (contains? answer :optional))
    (is (identical? loop (::adapter/run-loop (meta answer))))
    (is (= [[:start {:task "characterize" :task-id "task-1"
                     :kanban-task-id "card-1"}]
            [:collect {:timeout-ms 17}]]
           @events))
    (is (inbox-order/released? ling-id "idle-order" 8))
    (inbox-order/forget! ling-id)))

(deftest running-loop-without-inbox-collects-in-the-loop
  (let [{:keys [loop events]} (test-loop {:state :session/running :sent nil
                                          :collect {:result "legacy"}})
        answer (step! {:loop loop})]
    (is (= {:result "legacy"} answer))
    (is (= [[:send "characterize"] [:collect {:timeout-ms 17}]] @events))))

(deftest clean-ended-loop-is-refused-with-the-whole-record
  (let [{:keys [loop events]} (test-loop {:state :session/done})
        ling-id (str "step-" (random-uuid))
        token (finished/begin-run! ling-id loop)
        rec {:termination :completed :result "clean" :extra nil :ended-at 1}
        answer (do (finished/record-run! ling-id loop rec)
                   (step! {:loop loop :ling-id ling-id}))]
    (is (= {:refused (assoc rec :loop-run token)} answer))
    (is (contains? (:refused answer) :extra))
    (is (empty? @events))))

(deftest running-loop-that-just-ended-is-finalizing-with-a-nil-run
  (let [{:keys [loop events]} (test-loop {:state :session/running
                                          :sent {:reason :not-running}})
        answer (step! {:loop loop})]
    (is (= {:finalizing {:run nil :wait-ms 0}} answer))
    (is (= [[:send "characterize"]] @events))))

(deftest changed-token-without-a-record-is-finalizing-with-present-nil
  (let [{:keys [loop events]} (test-loop {:state :session/idle})
        answer (step! {:loop loop :seen-token ::supplied})]
    (is (= {:finalizing {:run nil :wait-ms 0}} answer))
    (is (contains? (:finalizing answer) :run))
    (is (empty? @events))))

(deftest errored-loop-is-recycled-through-its-dispatch-config
  (let [events (atom [])
        {old-loop :loop} (test-loop {:state :session/errored :events events})
        {new-loop :loop} (test-loop {:events events :collect {:result "recycled"}})
        {:keys [registry sessions]} (test-registry events)
        ling-id (str "step-" (random-uuid))
        answer (step! {:loop old-loop :factory-loop new-loop :events events
                       :registry registry :ling-id ling-id
                       :config {:task "from-config" :task-id "config-wins"}})]
    (is (= {:result "recycled"} answer))
    (is (= [:config
            [:factory {:task "characterize" :task-id "config-wins"}]
            [:start {}]
            [:register ling-id new-loop]
            [:collect {:timeout-ms 17}]]
           @events))
    (is (identical? new-loop (get @sessions ling-id)))
    (is (some? (finished/run-of new-loop)))
    (is (nil? (finished/run-of old-loop)))))

(deftest changed-token-clean-run-is-refused-not-recycled
  (let [events (atom [])
        {old-loop :loop} (test-loop {:state :session/errored :events events})
        {current :loop} (test-loop {:state :session/done :events events})
        ling-id (str "step-" (random-uuid))
        _ (finished/begin-run! ling-id old-loop)
        current-token (finished/begin-run! ling-id current)
        rec {:termination :completed :result "newer-clean" :ended-at 1}
        answer (do (finished/record-run! ling-id current rec)
                   (step! {:loop old-loop :ling-id ling-id :seen-token ::stale
                           :events events}))]
    (is (= {:refused (assoc rec :loop-run current-token)} answer))
    (is (empty? @events))))

(deftest changed-token-failed-run-is-recycled
  (let [events (atom [])
        {old-loop :loop} (test-loop {:state :session/errored :events events})
        {current :loop} (test-loop {:state :session/errored :events events})
        {new-loop :loop} (test-loop {:events events :collect {:result "newer-failed"}})
        ling-id (str "step-" (random-uuid))
        _ (finished/begin-run! ling-id old-loop)
        seen-token (finished/current-run ling-id)
        current-token (finished/begin-run! ling-id current)
        rec {:termination :error :result "newer-failed-before"}
        answer (do (finished/record-run! ling-id current rec)
                   (step! {:loop old-loop :factory-loop new-loop :ling-id ling-id
                           :seen-token seen-token :events events}))]
    (is (= {:result "newer-failed"} answer))
    (is (= :config (first @events)))
    (is (= [:start {}] (some #(when (and (vector? %) (= :start (first %))) %) @events)))
    (is (not= current-token (finished/run-of new-loop)))
    (is (identical? new-loop (::adapter/run-loop (meta answer))))))

(deftest retry-recycles-even-a-clean-ended-record
  (let [events (atom [])
        {old-loop :loop} (test-loop {:state :session/aborted :events events})
        {new-loop :loop} (test-loop {:events events :collect {:result "retried"}})
        ling-id (str "step-" (random-uuid))
        _ (finished/begin-run! ling-id old-loop)
        answer (do (finished/record-run! ling-id old-loop
                                        {:termination :completed :result "old"})
                   (step! {:loop old-loop :factory-loop new-loop :ling-id ling-id
                           :retry? true :events events}))]
    (is (= {:result "retried"} answer))
    (is (= [:config
            [:factory {:provider "step-provider" :task "characterize"}]
            [:start {}]
            [:register ling-id new-loop]
            [:collect {:timeout-ms 17}]]
           @events))))

(deftest clean-end-discovered-after-a-running-send-is-refused
  (let [{:keys [loop events]} (test-loop {:state :session/running
                                          :sent {:reason :not-running}})
        ling-id (str "step-" (random-uuid))
        token (finished/begin-run! ling-id loop)
        rec {:termination :completed :result "ended-during-send" :ended-at 1}
        answer (do (finished/record-run! ling-id loop rec)
                   (step! {:loop loop :ling-id ling-id}))]
    (is (= {:refused (assoc rec :loop-run token)} answer))
    (is (= [[:send "characterize"]] @events))))

(deftest live-claim-is-joined-before-a-token-change-is-judged
  (let [events (atom [])
        {old-loop :loop} (test-loop {:state :session/errored :events events})
        {live :loop} (test-loop {:state :session/running :events events
                                 :sent {:queued? true}})
        ling-id (str "step-" (random-uuid))
        answer (do (run-guard/claim! ling-id live (constantly true))
                   (step! {:loop old-loop :ling-id ling-id :events events
                           :seen-token ::old-token}))]
    (is (= {:queued true} answer))
    (is (= [[:send "characterize"]] @events))))
