(ns hive-agent.loop.wave-wait-stall-test
  "A ling waiting in `ling-wave collect` on a child wave completes no turn.
   While the wave's members progress it is NOT stuck: the stall watchdog asks
   the run's :wave-wait-fn port, reports it, and shouts nothing. When every
   member is quiet it is stuck still, and the :blocked shout names the wave.
   Stub ports, no with-redefs."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.wave-wait :as ww]))

(defn- blocked [shouts] (filter #(= :blocked (second %)) shouts))

(defn- run-with-wave!
  "Run a ling whose one turn is held (stall-ms 100) with WAVE-FN as its
   wave-wait port. Answers the shouts made while the turn was held."
  [shouts wave-fn]
  (let [gate (promise)
        ling (bba/make-bb-agentic-loop
              {:agent-id "ling-ww" :task "gate" :chat-points? false :stall-ms 100
               :shout-fn (fn [a e d] (swap! shouts conj [a e d]) nil)
               :heavy-wait-fn (constantly nil)
               :wave-wait-fn wave-fn
               :llm-fn (fn [_ _] (deref gate 10000 nil) {:content "done"})})]
    (agentic/start! ling {})
    (Thread/sleep 400)
    (loop [n 0]
      (when (and (empty? (blocked @shouts)) (< n 60))
        (Thread/sleep 50)
        (recur (inc n))))
    (let [held @shouts]
      (deliver gate :go)
      (agentic/collect-response! ling {:timeout-ms 5000})
      held)))

(deftest a-ling-collecting-a-progressing-wave-is-never-blocked
  (let [shouts (atom []) reported (atom [])]
    (ww/set-reporter! (fn [a e] (swap! reported conj [a (:wave-id e)])))
    (try
      (run-with-wave! shouts (fn [a] {:agent a :wave-id "wave-1" :idle-ms 0 :members 2}))
      (is (empty? (blocked @shouts)) "no blocked shout while the members progress")
      (is (seq @reported) "the reporter heard the wave wait")
      (is (every? #{["ling-ww" "wave-1"]} @reported))
      (finally (ww/set-reporter! nil)))))

(deftest a-ling-collecting-a-quiet-wave-is-blocked-and-names-the-wave
  (let [shouts (atom [])
        held   (run-with-wave! shouts (fn [a] {:agent a :wave-id "wave-9" :idle-ms 900000 :members 2}))
        b      (first (blocked held))]
    (is (= 1 (count (blocked held))))
    (is (= "wave-9" (:wave-id (nth b 2))))
    (is (re-find #"wave-9" (:message (nth b 2))))))

(deftest registry-tells-progress-from-silence
  (ww/clear! "ling-r")
  (ww/mark! "ling-r" "w")
  (is (= "w" (:wave-id (ww/waiting "ling-r"))))
  (is (ww/progressed? nil {"m0" {:turns 1}}) "first snapshot is progress")
  (is (not (ww/progressed? {"m0" {:turns 3}} {"m0" {:turns 3}})))
  (is (ww/progressed? {"m0" {:turns 3}} {"m0" {:turns 4}}))
  (is (ww/progressed? {"m0" {:turns 3}} {"m0" {:turns 3 :done? true}}))
  (ww/observe! "ling-r" {"m0" {:turns 1}})
  (is (ww/progressing? (ww/waiting "ling-r") 60000))
  (is (not (ww/progressing? {:idle-ms 70000} 60000)))
  (is (not (ww/progressing? nil 60000)))
  (ww/clear! "ling-r")
  (is (nil? (ww/waiting "ling-r"))))
