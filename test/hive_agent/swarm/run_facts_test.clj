;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.swarm.run-facts-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.swarm.run-facts :as facts]))

(deftest records-only-real-run-owned-pids
  (let [run (str (random-uuid))
        start (java.time.Instant/now)]
    (is (nil? (facts/record-child! run (.pid (java.lang.ProcessHandle/current)) start)))
    (is (nil? (facts/record-child! run -1 start)))
    (is (nil? (facts/record-child! run 42 nil)))
    (is (= 42 (facts/record-child! run 42 start)))
    (is (= #{42} (:child-pids (facts/facts run))))
    (is (= start (get-in (facts/facts run) [:started-at 42])))
    (is (= #{42} (:child-pids (facts/take-facts! run))))
    (is (nil? (facts/facts run)))))
