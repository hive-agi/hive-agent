(ns hive-agent.events.exit-shout-test
  "The headless adapter's completion/failure shout speaks the ling exit
   contract, and names the same run as the loop's own exit shout."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.events.builders :as builders]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.llm.errors :as llm-errors]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.spawn :as spawn]))

(def ^:private completed-effects (var-get #'handlers/spawn-completed-effects))
(def ^:private failed-effects    (var-get #'handlers/spawn-failed-effects))

(defn- shout-for
  "The :hivemind/shout effect the adapter emits for RESULT."
  [result ids]
  (let [{:keys [event-type payload]} (spawn/spawn-event-payload "ling-1" result ids)]
    (:hivemind/shout ((if (= :spawn/failed event-type) failed-effects completed-effects)
                      payload))))

(def ^:private ids {:run-id "wave-1" :parent-id "coord" :project-id "proj"})

(deftest a-budget-decision-names-turns-and-minutes-only-when-asked
  (let [line (fn [m] (get-in ((var-get #'handlers/handle-budget-extension-decided)
                              {} (builders/budget-extension-decided
                                  (merge {:agent-id "l" :judge :hivemind :verdict :verdict/granted
                                          :rationale "ok" :used 9 :limit 14} m)))
                             [:hivemind/shout :message]))]
    (is (= "turn budget granted +5 (asked 16, agent, judge hivemind): ok [used 9/14]"
           (line {:requested 16 :granted 5})))
    (is (= "turn budget granted +3 min (asked 4 min, agent, judge hivemind): ok [used 9/14]"
           (line {:requested 0 :granted 0 :minutes-asked 4 :minutes 3})))
    (is (= "turn budget granted +5 + 3 min (asked 16 + 4 min, agent, judge hivemind): ok [used 9/14]"
           (line {:requested 16 :granted 5 :minutes-asked 4 :minutes 3})))
    (is (= "turn budget denied (asked 4 min, agent, judge hivemind): ok [used 9/14]"
           (line {:verdict :verdict/denied :minutes-asked 4})))))

(deftest completed-and-truncated
  (let [s (shout-for {:turns 3 :tool-calls-made 1 :result "ok"} ids)]
    (is (= :completed (:event-type s)))
    (is (= {:termination :completed :run-id "wave-1" :parent-id "coord" :project-id "proj"
            :turns 3 :tool-calls 1}
           (:data s))))
  (doseq [[result termination] [[{:max-turns? true} :max-turns]
                                [{:constraint :budget-exceeded} :constraint-hit]
                                [{:repeat-break? true} :repeat-break]]]
    (let [s (shout-for result ids)]
      (is (= :truncated (:event-type s)) (pr-str result))
      (is (= termination (get-in s [:data :termination]))))))

(deftest errors-name-their-type-and-context-overflow-is-a-death
  (let [s (shout-for {:error true :error-message "HTTP 429 slow down" :error/type :rate-limited} ids)]
    (is (= :error (:event-type s)))
    (is (= :rate-limited (get-in s [:data :error/type])))
    (is (= "HTTP 429 slow down" (get-in s [:data :error]))))
  (let [s (shout-for {:error true :error-message "prompt is too long" :error/type :context-overflow} ids)]
    (is (= :context-death (:event-type s)))
    (is (= :context-overflow (get-in s [:data :error/type]))))
  (testing "a timeout is an :error"
    (is (= :error (:event-type (shout-for {:timeout true :turns 2} ids)))))
  (testing "a bare failure payload (no termination) is still an :error, not a completion"
    (is (= :error (:event-type (:hivemind/shout (failed-effects {:agent-id "l" :error-message "x"})))))))

(deftest a-kill-is-aborted-and-not-a-completion
  (let [{:keys [event-type payload]} (spawn/spawn-event-payload
                                      "ling-1" {:aborted? true :killed-by :coordinator} ids)
        s (:hivemind/shout (failed-effects payload))]
    (is (= :spawn/failed event-type) "a killed task did not complete")
    (is (= :aborted (:event-type s)))
    (is (= :coordinator (get-in s [:data :killed-by])))))

(deftest the-loop-run-id-wins-so-duplicates-collapse
  (let [s (shout-for {:result "ok" :ling-run-id "loop-run-7"} ids)]
    (is (= "loop-run-7" (get-in s [:data :run-id]))))
  (let [s (shout-for {:error true :error-message "x" :ling-run-id "loop-run-7"} ids)]
    (is (= "loop-run-7" (get-in s [:data :run-id])))))

(deftest ling-scope-reads-parent-and-project
  (is (= {:parent-id "coord" :project-id "p"} (spawn/ling-scope {:project-id "p"} {:parent "coord"})))
  (is (= {:parent-id "c2"} (spawn/ling-scope {:slave/parent {:slave/id "c2"}} {})))
  (is (= {} (spawn/ling-scope {} {})))
  (is (= "coord" (:parent-id (spawn/build-spawn-config {:id "l"} {:parent "coord"} [])))))

(deftest a-killed-abort-is-never-retried
  (is (spawn/retryable-abort? {:aborted? true :tool-calls-made 0}))
  (is (not (spawn/retryable-abort? {:aborted? true :tool-calls-made 0 :killed-by :coordinator}))))

(deftest provider-errors-carry-a-semantic-type
  (is (= :context-overflow
         (:error/type (bb-provider/ex->error-detail
                       (ex-info "HTTP 400" {:status 400 :body "prompt is too long: 9 > 8"})))))
  (is (= :rate-limited
         (:error/type (bb-provider/ex->error-detail (ex-info "HTTP 429" {:status 429})))))
  (testing "the overflow bank is public for reuse"
    (is (seq llm-errors/context-overflow-patterns))))

(deftest a-registry-eviction-is-an-error-the-coordinator-hears
  (let [{:keys [event-type payload]} (spawn/spawn-event-payload
                                      "ling-1" {:aborted? true :killed-by :session-registry} ids)
        s (:hivemind/shout (failed-effects payload))]
    (is (= :spawn/failed event-type))
    (is (= :error (:event-type s)) "not :aborted: aborted is never a sense")
    (is (= :evicted (get-in s [:data :error/type])))
    (is (= :evicted (get-in s [:data :error-type])))
    (is (= :session-registry (get-in s [:data :killed-by])))
    (is (= "coord" (get-in s [:data :parent-id]))))
  (testing "the adapter owns the slave row of an evicted ling, not of a coordinator kill"
    (is (spawn/killed? {:aborted? true :killed-by :coordinator}))
    (is (not (spawn/killed? {:aborted? true :killed-by :session-registry})))
    (is (not (spawn/killed? {:aborted? true})))))

(deftest the-shout-names-the-task
  (let [ids+ (assoc ids :task-id "t-1" :kanban-task-id "kanban/k-1")]
    (doseq [result [{:result "ok"} {:max-turns? true} {:error true :error-message "x"}
                    {:aborted? true :killed-by :coordinator}]]
      (let [s (shout-for result ids+)]
        (is (= "t-1" (get-in s [:data :task-id])) (pr-str result))
        (is (= "kanban/k-1" (get-in s [:data :kanban-task-id])) (pr-str result)))))
  (testing "absent ids stay absent"
    (let [s (shout-for {:result "ok"} ids)]
      (is (not (contains? (:data s) :task-id)))
      (is (not (contains? (:data s) :kanban-task-id)))))
  (testing "a JSON-hopped payload's :error-type is honoured"
    (let [s (:hivemind/shout (failed-effects {:agent-id "l" :termination "error"
                                              :error-type "context-overflow"
                                              :error-message "prompt is too long"}))]
      (is (= :context-death (:event-type s))))))
