(ns hive-agent.events.dispatch
  "Non-fatal dispatch boundary for hive-agent domain events."
  (:require [hive.events :as ev]
            [taoensso.timbre :as log]))

(defonce ^:private observers* (atom {}))

(defn observe!
  "Register an event observer under `key`. Re-registering replaces it."
  [key f]
  (swap! observers* assoc key f)
  key)

(defn unobserve!
  "Remove an event observer."
  [key]
  (swap! observers* dissoc key)
  nil)

(defn emit!
  "Dispatch a hive-agent event through hive-events.

   Non-fatal by design: lifecycle observability must not make the agent loop
   fail when no handler is registered yet or when an observer is degraded."
  [event-v]
  (doseq [[key observer] @observers*]
    (try (observer event-v)
         (catch Throwable t
           (log/warn t "hive-agent event observer failed" {:observer key :event (first event-v)}))))
  (try
    (when (ev/handler-registered? (first event-v))
      (ev/dispatch-multi event-v))
    event-v
    (catch Throwable t
      (log/warn t "hive-agent event dispatch failed" {:event (first event-v)})
      nil)))
