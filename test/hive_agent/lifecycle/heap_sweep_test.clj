(ns hive-agent.lifecycle.heap-sweep-test
  "hive-agent.lifecycle.heap-sweep: golden over the ownership protocol of the
   JVM-global bounded-atom sweep scheduler. The scheduler is stopped first so
   start! is observed taking ownership; it is restored afterwards if it was
   running before the test."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.lifecycle.heap-sweep :as heap-sweep]
            [hive-dsl.bounded-atom :as ba]
            [hive-test.golden :refer [deftest-golden]]))

(defn- ownership-trace []
  (let [was-running? (boolean (:running? (ba/sweep-scheduler-status)))]
    (ba/stop-sweep-scheduler!)
    (try
      {:first-start  (heap-sweep/start!)
       :second-start (heap-sweep/start!)
       :running?     (boolean (:running? (ba/sweep-scheduler-status)))
       :stop         (heap-sweep/stop!)
       :stopped?     (not (:running? (ba/sweep-scheduler-status)))
       :stop-again   (heap-sweep/stop!)}
      (finally
        (when was-running? (heap-sweep/start!))))))

(deftest-golden scheduler-ownership
  "test/golden/lifecycle/heap-sweep.edn"
  (ownership-trace))

(deftest the-cadence-is-a-minute
  (is (= 60000 heap-sweep/sweep-interval-ms)))
