(ns hive-agent.swarm.ling-wave-heal-test
  "A wave must keep seeing its members finish after something re-registers the
   headless completion handlers (an addon remount, a hot reload). Driven offline
   over the real IHeadlessBackend with the echo provider."
  (:require [clojure.test :refer [deftest is testing]]
            [hive.events :as ev]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.headless-adapter :as ha]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-spi.addon.headless]
            [hive.events.multi]))

(def ^:private completion-events
  [:headless/spawn-completed :headless/dispatch-completed
   :headless/spawn-failed :headless/dispatch-failed])

(defn- echo-wave []
  (lw/->ling-wave
   (ha/make-agentic-loop-backend
    (bba/make-bb-loop-factory {:provider (bbp/->echo [{:content "r0"} {:content "r1"}
                                                      {:content "r2"} {:content "r3"}])})
    :echo-test #{:cap/multi-turn})))

(defn- displace-sink!
  "What a remount does: register a plain handler over every completion event."
  []
  (doseq [eid completion-events]
    (ev/register-handler! eid (fn [_ _] {}))))

(deftest a-fresh-wave-owns-the-completion-events
  (let [w (echo-wave)]
    (try
      (is (every? #(lw/sink-installed? (:results-atom w) %) completion-events))
      (displace-sink!)
      (is (not-any? #(lw/sink-installed? (:results-atom w) %) completion-events))
      (is (= (set completion-events) (set (lw/ensure-completion-sink! (:results-atom w)))))
      (is (every? #(lw/sink-installed? (:results-atom w) %) completion-events))
      (is (= [] (lw/ensure-completion-sink! (:results-atom w))) "idempotent once installed")
      (finally (lw/dispose! w)))))

(deftest launch-heals-a-displaced-sink-so-results-keep-their-text
  (let [w (echo-wave)]
    (try
      (displace-sink!)
      (let [h (lw/launch! w {:task "ping" :providers [{:provider :venice} {:provider :groq}]})
            _ (is (every? #(lw/sink-installed? (:results-atom w) %) completion-events)
                  "launch itself re-installs the sink, before any collect runs")
            c (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})]
        (is (every? #(= :completed (:status %)) c))
        (is (every? #(some? (get-in % [:result :result])) c) "captured by the healed sink, text intact")
        (is (not-any? :recovered-from c)))
      (finally (lw/dispose! w)))))

(deftest a-completion-that-was-never-captured-is-recovered-from-backend-status
  (let [w (echo-wave)]
    (try
      (let [h   (lw/launch! w {:task "ping" :providers [{:provider :venice}]})
            _   (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})
            id  (get-in h [:members 0 :ling-id])]
        ;; The event already fired; losing its capture is what a displaced sink does.
        (swap! (:results-atom w) dissoc id)
        (binding [lw/status-grace-ms 0]
          (let [[m] (lw/wave-collect! w (:wave-id h) {:timeout-ms 5000})]
            (is (= :completed (:status m)))
            (is (= :status (:recovered-from m)))
            (is (nil? (:result m))))))
      (finally (lw/dispose! w)))))

(deftest a-collect-timeout-marker-is-not-a-completion
  (let [w (echo-wave)]
    (try
      (let [eid     :headless/dispatch-completed
            handler (:handler ((get-method hive.events.multi/handle eid) [eid]))]
        (handler {} [eid {:agent-id "still-running" :result {:timeout true}}])
        (is (not (contains? @(:results-atom w) "still-running"))
            "the dispatcher gave up waiting; the member has not finished")
        (handler {} [eid {:agent-id "done" :result {:result "ok" :timeout? false}}]))
      (is (= :completed (get-in @(:results-atom w) ["done" :status])))
      (finally (lw/dispose! w)))))

(deftest launch-hands-the-member-timeout-to-every-dispatch
  (let [dispatched (atom [])
        backend    (reify hive-spi.addon.headless/IHeadlessBackend
                     (headless-spawn! [_ ctx _] (:id ctx))
                     (headless-dispatch! [_ _ opts] (swap! dispatched conj opts) true))
        w          (lw/->ling-wave backend)]
    (try
      (lw/launch! w {:tasks ["a" "b"] :strategy :wave/zip :member-timeout-ms 1800000
                     :providers [{:provider :venice} {:provider :venice}]})
      (is (= [1800000 1800000] (mapv :timeout-ms @dispatched)))
      (lw/launch! w {:task "c" :providers [{:provider :venice}]})
      (is (not (contains? (last @dispatched) :timeout-ms)) "absent means the backend default")
      (finally (lw/dispose! w)))))

(deftest the-status-fallback-waits-out-its-grace-period
  (let [w (echo-wave)]
    (try
      (let [h  (lw/launch! w {:task "ping" :providers [{:provider :venice}]})
            _  (lw/wave-collect! w (:wave-id h) {:timeout-ms 15000})
            id (get-in h [:members 0 :ling-id])]
        (swap! (:results-atom w) dissoc id)
        (binding [lw/status-grace-ms 60000]
          (let [t0  (System/currentTimeMillis)
                [m] (lw/wave-collect! w (:wave-id h) {:timeout-ms 300 :poll-ms 20})]
            (is (= :pending (:status m)) "inside the grace window the status is not trusted yet")
            (is (< (- (System/currentTimeMillis) t0) 5000)))))
      (finally (lw/dispose! w)))))
