(ns hive-agent.swarm.tools.agent.dag-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.tools.agent.dag :as dag]
            [hive-spi.swarm.ports.events :as events-port]))

(deftest a-plan-start-is-scoped-to-the-plan-by-default
  (let [opts (dag/start-opts {:plan_id "p" :cwd "/w" :max_slots 3})]
    (is (true? (:require-plan-scope? opts)))
    (is (not (contains? opts :board-wide?)))
    (is (not (contains? opts :task-ids)))
    (is (= 3 (:max-slots opts)))))

(deftest task-ids-and-board-wide-reach-the-scheduler
  (testing "task_ids as an array or one separated string"
    (is (= ["a" "b"] (:task-ids (dag/start-opts {:cwd "/w" :task_ids ["a" " b "]}))))
    (is (= ["a" "b" "c"] (:task-ids (dag/start-opts {:cwd "/w" :task_ids "a, b c"}))))
    (is (not (contains? (dag/start-opts {:cwd "/w" :task_ids []}) :task-ids))))
  (testing "board_wide lifts the plan requirement"
    (doseq [bw [true "true"]]
      (let [opts (dag/start-opts {:cwd "/w" :board_wide bw})]
        (is (true? (:board-wide? opts)))
        (is (not (contains? opts :require-plan-scope?)))))))
(deftest the-caller-becomes-the-dispatched-lings-parent
  (is (= "coordinator:1" (:parent (dag/start-opts {:cwd "/w" :_caller_id "coordinator:1"}))))
  (is (= "coordinator:2" (:parent (dag/start-opts {:cwd "/w" :parent "coordinator:2"
                                                   :_caller_id "coordinator:1"}))))
  (is (not (contains? (dag/start-opts {:cwd "/w"}) :parent))))


(defn- start-with [host-scopes? params]
  (let [seen (atom nil)]
    (with-redefs [dag/host-honours-plan-scope? (constantly host-scopes?)
                  events-port/get-events (constantly ::no-host)
                  events-port/start-dag! (fn [_ plan-id opts]
                                           (reset! seen [plan-id opts])
                                           {:started true :plan-id plan-id})]
      {:response (dag/handle-dag-start params) :seen @seen})))

(deftest handle-dag-start-hands-the-scoped-opts-to-the-port
  (let [{[plan-id opts] :seen} (start-with true {:plan_id "plan-7" :cwd "/w" :max_slots 3})]
    (is (= "plan-7" plan-id))
    (is (true? (:require-plan-scope? opts)))
    (is (= 3 (:max-slots opts)))))

(deftest a-host-that-cannot-scope-is-refused-unless-the-caller-bounds-the-run
  (testing "plan-only start against an old scheduler never reaches it"
    (let [{:keys [response seen]} (start-with false {:plan_id "p" :cwd "/w"})]
      (is (nil? seen))
      (is (re-find #"cannot scope a run" (pr-str response)))))
  (testing "explicit task_ids or board_wide still start"
    (is (some? (:seen (start-with false {:plan_id "p" :cwd "/w" :task_ids ["a"]}))))
    (is (some? (:seen (start-with false {:plan_id "p" :cwd "/w" :board_wide true}))))))

(deftest no-scheduler-is-reported-before-params-are-validated
  ;; an earlier bug report: plan_id, then cwd, were demanded
  ;; before the real blocker (no scheduler in this host) was named.
  (with-redefs [events-port/get-events (constantly events-port/noop)]
    (doseq [params [{} {:plan_id "p"} {:plan_id "p" :cwd "/w"}]]
      (let [r (pr-str (dag/handle-dag-start params))]
        (is (re-find #"no DAG scheduler is installed" r) (pr-str params))
        (is (not (re-find #"is required" r)) (pr-str params))))))

(deftest plan-rules-reach-the-scheduler
  ;; an earlier bug report: plan-wide rules never reached the lings
  (is (= "own worktree" (:rules (dag/start-opts {:cwd "/w" :rules " own worktree "}))))
  (is (= "own worktree\ncap the heap"
         (:rules (dag/start-opts {:cwd "/w" :rules ["own worktree" " " "cap the heap"]}))))
  (doseq [blank [nil "" "  " []]]
    (is (not (contains? (dag/start-opts {:cwd "/w" :rules blank}) :rules)) (pr-str blank))))

(defn- start-with-rules-host [rules-host? params]
  (with-redefs [dag/host-honours-rules? (constantly rules-host?)]
    (start-with true params)))

(deftest rules-are-refused-not-dropped-by-a-host-that-cannot-carry-them
  (testing "a host scheduler that predates :rules never sees the start"
    (let [{:keys [response seen]} (start-with-rules-host false {:plan_id "p" :cwd "/w" :rules "r"})]
      (is (nil? seen))
      (is (re-find #"would not carry rules" (pr-str response)))))
  (testing "a host that carries them gets them in the opts"
    (let [{[_ opts] :seen response :response} (start-with-rules-host true {:plan_id "p" :cwd "/w" :rules "r"})]
      (is (= "r" (:rules opts)))
      (is (not (re-find #"brief-hint" (pr-str response))))))
  (testing "a start without rules says how to add them"
    (let [{:keys [response]} (start-with-rules-host true {:plan_id "p" :cwd "/w"})]
      (is (re-find #"brief-hint" (pr-str response))))))
