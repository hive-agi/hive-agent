(ns hive-agent.loop.heavy-wait-stall-test
  "A ling waiting on a heavy-run slot completes no turn and is NOT stuck:
   the stall watchdog asks the run's :heavy-wait-fn port before it shouts,
   so it never shouts :blocked {:reason :no-progress} while the ling waits,
   and the heavy-wait reporter hears the wait instead. Stub ports, no
   with-redefs."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.heavy-wait :as hw]))

(defn- blocked [shouts] (filter #(= :blocked (second %)) shouts))

(defn- run-with-wait!
  "Run a ling whose one turn is held (stall-ms 100) with WAIT-FN as its
   heavy-wait port; every shout lands in SHOUTS. The turn is held at least
   400ms, and until a :blocked shout arrives or 3s pass. Answers the shouts
   made while the turn was held, before it was released."
  [shouts wait-fn]
  (let [gate (promise)
        ling (bba/make-bb-agentic-loop
              {:agent-id "ling-hw" :task "gate" :chat-points? false :stall-ms 100
               :shout-fn (fn [a e d] (swap! shouts conj [a e d]) nil)
               :heavy-wait-fn wait-fn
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

(deftest a-ling-queued-on-a-slot-is-never-blocked
  (let [shouts (atom []) asked (atom [])
        reported (atom [])]
    (hw/set-reporter! (fn [a e] (swap! reported conj [a (:state e)])))
    (try
      (run-with-wait! shouts (fn [a] (swap! asked conj a) {:agent a :state :queued :source :tool}))
      (is (empty? (filter #(= :blocked (second %)) @shouts)) "no blocked shout while it waits")
      (is (seq @asked) "the watchdog asked the port")
      (is (every? #{"ling-hw"} @asked))
      (is (every? #{["ling-hw" :queued]} @reported) "the reporter heard queued-on-slot")
      (is (seq @reported))
      (finally (hw/set-reporter! nil)))))

(deftest a-ling-with-no-heavy-wait-still-shouts-blocked-once
  (let [shouts (atom [])
        held   (run-with-wait! shouts (constantly nil))]
    (is (= 1 (count (blocked held))) "one blocked shout for one held turn")
    (is (seq (blocked @shouts)))))
