(ns hive-agent.lifecycle.kill-all-lings-test
  "hive-agent.lifecycle.kill-all-lings: a golden over start!/stop! against the
   hive-spi shutdown-hook registry, and the hook's own identity."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.lifecycle.kill-all-lings :as kill-all]
            [hive-spi.lifecycle.ports :as lifecycle]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden kill-all-lings-registration
  "test/golden/lifecycle/kill-all-lings.edn"
  (let [hook (kill-all/->KillAllLings)]
    {:started   (kill-all/start!)
     :restarted (kill-all/start!)
     :stopped   (kill-all/stop!)
     :name      (lifecycle/shutdown-name hook)
     :priority  (lifecycle/shutdown-priority hook)}))

(deftest stop-is-idempotent
  (kill-all/stop!)
  (is (nil? (kill-all/stop!))))
