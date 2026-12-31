(ns hive-agent.lifecycle.transcript-tools-test
  "hive-agent.lifecycle.transcript-tools: golden over stop! (idempotent, never
   throws) and the shape start! reports. The sweeper runs against the sandboxed
   user.home of the test alias."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.lifecycle.transcript-tools :as transcript-tools]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden start-stop-shape
  "test/golden/lifecycle/transcript-tools.edn"
  (let [handle (transcript-tools/start!)
        shape  (when handle (vec (sort (filter #{:interval-ms :age-ms :max-attempts} (keys handle)))))]
    {:started?    (map? handle)
     :handle-keys shape
     :stop        (transcript-tools/stop!)
     :stop-again  (transcript-tools/stop!)}))

(deftest stop-without-start-is-true
  (is (true? (transcript-tools/stop!))))
