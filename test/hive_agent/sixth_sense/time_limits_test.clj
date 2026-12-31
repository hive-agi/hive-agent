;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.sixth-sense.time-limits-test
  "A coordinator sees a ling's limits coming: in the pulse, and on the answer
   of the spawn that started it."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.arm :as arm]
            [hive-agent.sixth-sense.time-limits :as limits]))

(def ^:private minute 60000)

(defn- entry
  "A live lease of 180 minutes started at STARTED under PARENT."
  [parent started]
  {:parent-id parent
   :budget*   (atom (assoc (budget/initial {:max-turns 80}) :used 30 :time (tb/lease started (* 180 minute))))})

(deftest a-pulse-row-carries-what-its-lease-has-left
  (let [entries {"a" (entry "coordinator:1" 0)
                 "b" (update (entry "coordinator:1" 0) :budget* (fn [b*] (atom (dissoc @b* :time))))}]
    (is (= [{"agent" "a" "turns-left" 50 "minutes-left" 170.0}
            {"agent" "b" "turns-left" 50}
            {"agent" "c"}]
           (limits/with-limits [{"agent" "a"} {"agent" "b"} {"agent" "c"}] entries (* 10 minute))))))

(deftest a-spawn-answer-names-the-limit-of-what-was-just-spawned
  (let [now     (* 60 minute)
        entries {"new"   (entry "coordinator:1" (- now 2000))
                 "old"   (entry "coordinator:1" (- now (* 5 minute)))
                 "other" (entry "coordinator:2" (- now 2000))}]
    (is (= {"new" 180.0} (limits/just-spawned entries "coordinator:1" now)))
    (is (= {"new" 180.0} (limits/just-spawned entries "coordinator:1-hive-agent" now))
        "a caller id may carry its project")
    (is (nil? (limits/just-spawned entries "coordinator:3" now)))))

(deftest both-surfaces-read-the-live-ledger
  (let [id     (str "tl-" (random-uuid))
        parent (str "coordinator:" (subs (str (random-uuid)) 0 8))
        lease  (entry parent (System/currentTimeMillis))]
    (ledger/register! id lease)
    (try
      (testing "the spawn block"
        (let [block (edn/read-string (arm/spawn-block {:tool-name "agent" :cues #{"spawn"} :caller-id parent}))]
          (is (= {id 180.0} (:minutes-left block)))
          (is (= parent (:parent block)))))
      (testing "ss pulse"
        (api/note-heavy! id {:state :running :slot 0 :slots 1})
        (doseq [rows [(api/pulse) ((:pulse (api/sense-port)) {})]]
          (is (= {"turns-left" 50 "minutes-left" 180.0}
                 (select-keys (first (filter #(= id (get % "agent")) rows)) ["turns-left" "minutes-left"])))))
      (finally (ledger/deregister! id (:budget* lease))
               (api/note-kill! id :aborted)))))
