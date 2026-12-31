;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.hard-limit
  "When a run may be ended from OUTSIDE, by whoever collects it.

   A run ends itself: at the end of its time lease the kernel gives it one
   wrap-up turn (hive-agent.loop.time-budget). The collector is only the net
   under that, for a run that cannot reach its next turn boundary, so it may
   act on nobody whose lease, open plea or grace still runs. The lease moves
   while the collector waits (grants, queue time), so the limit is asked for
   again and again, never computed once.

   A loop says how long it still has under :ms-to-hard-stop of its
   IAgenticLoop cost. That is data on a protocol this repo does not define, on
   purpose: a reload of this namespace takes nothing away from a live loop. One
   that has no such key keeps the plain collect timeout."
  (:require [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.time-budget :as tb]
            [hive-contracts.agent.ports :as agentic]))

(defn budget-ms-to-hard-stop
  "Milliseconds until a run on `budget` may be ended from outside, zero or less
   when it may be now; nil when it has no time lease. The lease is read on its
   own clock; a plea keeps wall-clock time, so its life is read at `wall-now`."
  [budget wall-now]
  (let [now (budget/now-ms budget)]
    (when-let [stop (tb/hard-stop-at (:time budget)
                                     (when (plea/open? budget)
                                       (+ now (plea/life-left budget wall-now)))
                                     now)]
      (- (long stop) now))))

(def poll-ms
  "The longest a collector waits before it asks for the limit again."
  60000)

(defn- limit-of
  "What `loop` answers for its hard limit: ms, nil when its run has no lease, or
   ::none when it is a loop that keeps none, or that cannot say."
  [loop]
  (try (get (agentic/cost loop) :ms-to-hard-stop ::none)
       (catch Throwable _no-cost ::none)))

(defn- collect-leased!
  "Collect in steps of at most `step` ms while `left-ms` (0-arity) says there
   is time, then {:timeout true}."
  [loop left-ms step]
  (clojure.core/loop [left (long (left-ms))]
    (if-not (pos? left)
      {:timeout true}
      (let [response (agentic/collect-response! loop {:timeout-ms (min left (long step))})]
        (if (:timeout response) (recur (long (left-ms))) response)))))

(defn collect!
  "The response of `loop`'s run, or {:timeout true} once the run is past its
   hard limit. It always ends. `limits`:
     :lease-ms    how long a loop that keeps no lease is collected
     :ceiling-ms  how long a run may last that has no lease of its own
     :now-ms      0-arity ms (default tb/steady-clock)
     :poll-ms     default `poll-ms`"
  [loop {:keys [lease-ms ceiling-ms now-ms] :as limits}]
  (if (= ::none (limit-of loop))
    (agentic/collect-response! loop {:timeout-ms lease-ms})
    (let [now-ms (or now-ms tb/steady-clock)
          end    (+ (long (now-ms)) (long ceiling-ms))]
      (collect-leased! loop
                       #(let [left (limit-of loop)]
                          (if (integer? left) left (- end (long (now-ms)))))
                       (:poll-ms limits poll-ms)))))
