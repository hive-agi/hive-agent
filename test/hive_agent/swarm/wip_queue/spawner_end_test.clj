(ns hive-agent.swarm.wip-queue.spawner-end-test
  "The end of who asked for a queued spawn, read from the real record of
   finished runs, also when that ling parked or is known by an instance name."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.host :as host]
            [hive-agent.swarm.wip-queue.stub :refer [ask ends! full-host row started waiting]]))

(use-fixtures :each (fn [t] (finished/reset-all!) (try (t) (finally (finished/reset-all!)))))

(defn- runs! [id] (finished/begin-run! id (Object.)))
(defn- ends-as! [id termination] (finished/record! id {:termination termination}))

(defn- after-the-pump
  "[waiting started] when `lead` queued x as `spawner`, (f) ran, and a place is free."
  [spawner f]
  (let [port (assoc (full-host) :ended host/ended)]
    (swap! (:world port) update :rows conj (row "lead" "coordinator:c" :idle))
    (queue/admit! port [(ask "x" spawner)])
    (f)
    (ends! port "r1")
    (queue/pump! port)
    [(waiting port) (started port)]))

(deftest a-spawn-leaves-the-line-when-the-successor-of-its-spawner-ended
  (is (= [[] []] (after-the-pump "lead" #(do (ends-as! "lead" :parked)
                                             (runs! "lead-wg1")
                                             (ends-as! "lead-wg1" :aborted)))))
  (testing "and starts while the successor runs"
    (finished/reset-all!)
    (is (= [[] ["x"]] (after-the-pump "lead" #(do (ends-as! "lead" :parked) (runs! "lead-wg1")))))))

(deftest a-spawn-leaves-the-line-when-its-spawner-ended-under-its-plain-name
  (is (= [[] []] (after-the-pump "lead:123" #(ends-as! "lead" :completed)))))

(deftest the-end-of-a-lineage-is-the-end-of-its-last-run
  (testing "parked, and nobody woke it yet"
    (ends-as! "lead" :parked)
    (is (nil? (host/ended "lead"))))
  (testing "its successor runs, parks and is woken again"
    (runs! "lead-wg1")
    (is (nil? (host/ended "lead")))
    (ends-as! "lead-wg1" :parked)
    (is (nil? (host/ended "lead")))
    (runs! "lead-wg2")
    (is (nil? (host/ended "lead"))))
  (testing "the last one ends"
    (ends-as! "lead-wg2" :completed)
    (is (= [:ended :ended :ended] (map host/ended ["lead" "lead-wg1" "lead-wg2"]))))
  (testing "a wake that failed is tried again"
    (ends-as! "lead-wg2" :aborted)
    (is (= :killed (host/ended "lead")))
    (runs! "lead-wg2a2")
    (is (nil? (host/ended "lead"))))
  (testing "a ling of another name says nothing about it"
    (ends-as! "leader" :parked)
    (ends-as! "lead-wg2a2" :aborted)
    (is (nil? (host/ended "leader")))))

(deftest the-successor-of-an-older-ling-of-that-name-does-not-count
  (ends-as! "lead" :parked)
  (runs! "lead-wg1")
  (ends-as! "lead-wg1" :aborted)
  (runs! "lead")
  (is (nil? (host/ended "lead")) "a new ling named lead runs")
  (ends-as! "lead" :parked)
  (is (nil? (host/ended "lead")) "it parked, and its own successor is still to come"))
