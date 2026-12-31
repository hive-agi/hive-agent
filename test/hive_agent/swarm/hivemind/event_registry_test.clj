(ns hive-agent.swarm.hivemind.event-registry-test
  "The ling exit contract's terminal events are registered hivemind events:
   a shout of any of them validates, ends the workflow, and lands the slave
   in the status its ending means. Only the events a ling may say of itself
   are offered to it through the MCP shout enum."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.swarm.hivemind.event-registry :as reg]))

(deftest every-ling-terminal-event-is-registered-and-terminal
  (doseq [event xs/terminal-events]
    (testing (str event)
      (is (reg/valid-event-type? event))
      (is (reg/valid-event-type? (name event)) "the wire form validates too")
      (is (reg/terminal? event)))))

(deftest each-ending-lands-its-slave-status
  (testing "a run cut short by a limit leaves the ling free for work"
    (is (= :idle (reg/slave-status :truncated)))
    (is (= :warn (reg/severity :truncated))))
  (testing "a context death is a failure"
    (is (= :error (reg/slave-status :context-death)))
    (is (= :error (reg/severity :context-death))))
  (testing "a killed run is terminated, not idle"
    (is (= :terminated (reg/slave-status :aborted))))
  (testing "a parked run is idle and not an error: it waits, it did not fail"
    (is (= :idle (reg/slave-status :parked)))
    (is (= :info (reg/severity :parked)))))

(deftest the-mcp-enum-offers-only-what-a-ling-may-say-of-itself
  (let [enum (set (reg/mcp-enum))]
    (is (contains? enum "truncated"))
    (is (contains? enum "context-death"))
    (is (not (contains? enum "aborted"))
        "a kill is the killer's word, never a ling's")
    (is (not (contains? enum "parked"))
        "a park is made by the park tool, not by a hand-written shout")))

(deftest a-running-ling-may-end-in-any-terminal-event
  (doseq [from [:started :progress :blocked]
          to   xs/terminal-events]
    (is (reg/valid-transition? from to) (str from " -> " to))))
