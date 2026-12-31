(ns hive-agent.swarm.wip-queue.resend-test
  "The caller of a queued spawn sends it again while the line starts it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.stub :refer [ask ends! full-host]]))

(deftest a-spawn-that-the-line-starts-is-not-started-twice
  (let [start (atom nil)
        port  (assoc (full-host) :async! #(reset! start %))
        again #(str (queue/admit! port [(ask "x")]))]
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (is (= ["x"] (queue/pump! port)))
    (testing "while its start runs"
      (is (str/includes? (again) "a ling named x already waits or runs")))
    (testing "and when it has started and the registry does not show it yet"
      (@start)
      (ends! port "x")
      (is (str/includes? (again) "a ling named x already waits or runs")))))
