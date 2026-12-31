(ns hive-agent.sixth-sense.restart-test
  "Host restart: a registry snapshot restored with no live loops yields ONE
   host-restart sense per running ling, to its parent, and never again.
   Driven through the liveness watch over STUB ports (liveness-rig)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.liveness-rig :as rig :refer [rig advance! senses]]
            [hive-agent.sixth-sense.restart :as restart]
            [hive-agent.sixth-sense.state :as state]))

(def restored-at 50000)

(defn- restored-row
  "A registry row as boot rehydration + reconciliation leave it: restored
   from the previous host with status `before`, then retired."
  [id parent before last-event]
  {:slave/id id :slave/parent parent :slave/cwd (str "/wt/" id) :slave/project-id "hive-agent"
   :slave/spawned-at 1000 :slave/status :zombie :slave/alive? false
   :slave/restored-at restored-at :slave/restored-status before
   :slave/last-event-at last-event})

(def snapshot
  [(restored-row "w2-a" "coordinator:71152" :working 41000)
   (restored-row "w2-b" "coordinator:71152" :working 42000)
   (restored-row "x-c" "coordinator:9" :working 43000)
   (restored-row "done-d" "coordinator:71152" :idle 30000)      ; finished before the restart
   (restored-row "coord" nil :working 44000)])                  ; a coordinator: nobody to tell

(defn- restored-rig
  "The rig, attached after the restore, holding `rows` read through slave->spawn."
  [rows]
  (let [r (rig {:start (+ restored-at 10)})]
    (reset! (:spawns* r) (mapv liveness/slave->spawn rows))
    r))

(deftest a-restart-with-running-lings-yields-one-sense-per-ling-to-its-parent
  (let [r (restored-rig snapshot)]
    (liveness/tick! (:src r))
    (let [ss (senses r)]
      (is (= #{"w2-a" "w2-b" "x-c"} (set (map :sense/agent ss)))
          "every ling cut off mid-run, and only those")
      (is (= 3 (count ss)))
      (is (every? #(= :sense/error (:sense/class %)) ss))
      (is (every? :sense/terminal? ss))
      (let [a (first (filter #(= "w2-a" (:sense/agent %)) ss))]
        (is (= "coordinator:71152" (:sense/parent a)))
        (is (= "hive-agent" (:sense/project a)))
        (is (= {:termination :host-restart :cwd "/wt/w2-a"
                :restored-at restored-at :last-event-at 41000}
               (:sense/detail a))
            "last-event-at is the last REAL event; the restore time rides separately")))
    (testing "the right parent hears it through its receptor"
      (is (= #{"w2-a" "w2-b"}
             (set (map :sense/agent
                       (:senses (state/drain (:sensorium r) nil
                                             (core/->receptor {:parent "coordinator:71152"}) nil)))))))))

(deftest a-restored-ling-is-reported-once-and-never-as-never-started
  (let [r (restored-rig snapshot)]
    (liveness/tick! (:src r))
    (advance! r 600000)
    (liveness/tick! (:src r))
    (advance! r 600000)
    (liveness/tick! (:src r))
    (is (= 3 (count (senses r))) "later ticks add nothing")
    (is (not-any? #(= :sense/never-started (:sense/class %)) (senses r)))))

(deftest a-second-restart-does-not-re-emit-for-the-same-ling
  ;; the sensorium outlives the restart through its store; a second restart
  ;; restores the same dead ling under a new restore time
  (let [r1 (restored-rig snapshot)
        _  (liveness/tick! (:src r1))
        r2 (restored-rig (mapv #(assoc % :slave/restored-at (* 2 restored-at)) snapshot))
        s  (:sensorium r1)]
    (doseq [shout (liveness/tick! (:src r2))] (state/sense! s shout))
    (is (= 3 (count (senses r1))) "same agent + last event = same sense id")))

(deftest the-pure-rule
  (let [spawn (liveness/slave->spawn (restored-row "l" "p" :working 7))]
    (is (restart/orphaned? spawn))
    (is (not (restart/orphaned? (assoc spawn :retired? false))) "a loop still backs it")
    (is (not (restart/orphaned? (assoc spawn :restored-status :idle))) "it had finished")
    (is (not (restart/orphaned? (dissoc spawn :restored-at))) "never restored")
    (is (= {} (restart/restore-facts {:slave/id "fresh" :slave/status :working})))))
