(ns hive-agent.swarm.ling-wave-dead-member-test
  "an earlier bug report: a wave member died (\"gave no answer
   within 270000 ms\") and its parent stayed blocked in ling-wave collect until
   the coordinator respawned the member. A dead member is reported to the
   parent at once and does not hold the wave."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.loop.finished-runs :as finished]
            [hive-spi.addon.headless :as headless]))

(defn- status-backend
  "Fake backend whose sessions report STATUSES (ling-id suffix -> status map
   or nil for no session). Dispatch never completes on its own."
  [statuses]
  (reify headless/IHeadlessBackend
    (headless-id [_] :dead-member-test)
    (headless-spawn! [_ ctx _] (:id ctx))
    (headless-dispatch! [_ _ _] {:dispatched true})
    (headless-status [_ ctx _]
      (some (fn [[suffix st]] (when (.endsWith ^String (:id ctx) suffix) st)) statuses))
    (headless-kill! [_ ctx] {:id (:id ctx) :killed? true})
    (headless-interrupt! [_ _] nil)))

(defn- collect-timed [w wave-id opts]
  (let [t0  (System/currentTimeMillis)
        out (lw/wave-collect! w wave-id opts)]
    [out (- (System/currentTimeMillis) t0)]))

(deftest a-dead-member-returns-collect-at-once
  (let [w (lw/->ling-wave (status-backend {"-m0" {:slave/status :error
                                                   :message "gave no answer within 270000 ms"}
                                           "-m1" {:slave/status :running}}))]
    (try
      (with-redefs [lw/host-store (constantly nil)]
        (binding [lw/status-grace-ms 0]
          (let [h (lw/launch! w {:task "review" :providers [{:provider :venice} {:provider :groq}]})
                [out ms] (collect-timed w (:wave-id h) {:timeout-ms 8000 :poll-ms 20
                                                        :return-on :failure})]
            (is (< ms 4000) (str "collect waited " ms " ms on a dead member"))
            (is (= [:failed :pending] (mapv :status out)))
            (is (re-find #"270000" (str (:error-message (first out)))))
            (testing "the live member keeps the wave open: collect again reads it"
              (is (= :pending (:status (second (lw/wave-collect! w (:wave-id h)
                                                                 {:timeout-ms 50 :poll-ms 10}))))))
            (testing "without return_on, collect keeps the old fold: every member or the deadline"
              (let [[out ms] (collect-timed w (:wave-id h) {:timeout-ms 300 :poll-ms 20})]
                (is (>= ms 300))
                (is (= [:failed :pending] (mapv :status out))))))))
      (finally (lw/dispose! w)))))

(deftest a-member-with-no-session-is-read-from-its-finished-run
  (finished/reset-all!)
  (let [w (lw/->ling-wave (status-backend {"-m0" nil}))]
    (try
      (with-redefs [lw/host-store (constantly nil)]
        (binding [lw/status-grace-ms 0]
          (let [h  (lw/launch! w {:task "review" :providers [{:provider :venice}]})
                id (:ling-id (first (:members h)))]
            (finished/record! id {:termination :error :error/type :llm/turn-deadline
                                  :run-id "run-dead"})
            (let [[out ms] (collect-timed w (:wave-id h) {:timeout-ms 8000 :poll-ms 20})]
              (is (< ms 4000) (str "collect waited " ms " ms on a member with no session"))
              (is (= :failed (:status (first out))))
              (is (= :finished-run (:recovered-from (first out))))
              (is (= :llm/turn-deadline (:error/type (first out))))))))
      (finally (lw/dispose! w) (finished/reset-all!)))))
