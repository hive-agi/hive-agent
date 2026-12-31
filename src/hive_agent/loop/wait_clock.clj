;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.wait-clock
  "Keeps a run's waits off its time lease (hive-agent.loop.time-budget).

   Two waits are not the run's own time, and it cannot shorten either:
     :queue       its tool batch waits for a slot of the fleet's fence, by the
                  word of `ss heavy` alone: a marker file, which any shell can
                  write, stops no clock. Sampled every `queue-poll-ms`, so a
                  wait is measured to within one sample.
     :rate-limit  its model call sleeps off a provider's rate limit
                  (hive-agent.llm.rate-limit-wait), measured exactly.
   Waits that overlap count once. Running in a slot is charged: that is work.

   A run without a clock has nothing to stop, and every function here leaves
   its budget as it is.

   Stratification: L2 effects on the budget atom; the arithmetic is
   time-budget's."
  (:require [hive-agent.loop.budget :as budget]
            [hive-agent.loop.heavy-wait :as heavy-wait]
            [hive-agent.loop.time-budget :as tb]
            [taoensso.timbre :as log]))

(def queue-poll-ms
  "How often a run's place in the heavy queue is sampled."
  5000)

(defn- on-lease! [budget* f & args]
  (swap! budget* (fn [b] (if (:time b) (update b :time #(apply f % args)) b)))
  nil)

(defn hold!
  "Stop the clock of `budget*` at `now` for the wait `why`."
  [budget* why now]
  (on-lease! budget* tb/hold why now))

(defn release!
  "The wait `why` of `budget*` is over at `now`."
  [budget* why now]
  (on-lease! budget* tb/release why now))

(defn sample-queue!
  "Hold or release the clock of `budget*` at `now`, as its run is `queued?` for
   a heavy slot or not."
  [budget* queued? now]
  (when (not= queued? (tb/held? (:time @budget*) :queue))
    (if queued?
      (hold! budget* :queue now)
      (release! budget* :queue now))))

(defn- waiting-for-slot?
  "Whether the run {:agent-id :state* :scope} stands still for the fence: it is
   in a tool batch, and `ss heavy` itself has a run of it queued. A ling that
   goes on working while something of it is queued is charged."
  [{:keys [agent-id state* scope]}]
  (and (= :tools (get-in @state* [:phase :phase]))
       (heavy-wait/queued? (heavy-wait/fence-wait agent-id (:run-id scope)))))

(defn queue-watch
  "A 0-arity fn that samples the queue for the run {:agent-id :budget* :state*
   :scope} once. Never throws: a sample that fails costs its own five seconds."
  [{:keys [agent-id budget*] :as run}]
  (fn []
    (try
      (when (:time @budget*)
        (sample-queue! budget* (waiting-for-slot? run) (budget/now-ms @budget*)))
      (catch Throwable t
        (log/debug t "[wait-clock] queue not sampled" {:agent-id agent-id})))))

(defn around-rate-limit
  "The run's rate-limit port: (fn [sleep!]) sleeps with the clock of `budget*`
   stopped, however the sleep ends."
  [budget*]
  (fn [sleep!]
    (hold! budget* :rate-limit (budget/now-ms @budget*))
    (try (sleep!)
         (finally (release! budget* :rate-limit (budget/now-ms @budget*))))))
