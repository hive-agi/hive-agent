(ns hive-agent.swarm.wip-queue.failing-shout-test
  "Telling is not starting: a shout that throws, or a thread that cannot be
   made, costs no other spawn its start or its place."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.stub :refer [ask ends! full-host row started told waiting]]))

(deftest a-throwing-shout-loses-no-other-spawn
  (let [{:keys [world] :as port} (full-host)
        port (assoc port :shout! (fn [_] (throw (ex-info "nobody hears" {}))))]
    (swap! world update :rows conj (row "lead" "coordinator:c" :idle))
    (queue/admit! port [(ask "a" "lead")])
    (queue/admit! port [(ask "b")])
    (swap! world assoc :ended {"lead" :killed})
    (ends! port "r1")
    (is (= ["b"] (queue/pump! port)) "a is dropped and b starts in the same look")
    (is (= [["b" false]] (map (juxt :id :starting?) (vals (:reserved @(:state* port)))))
        "the place of b waits for its row only")
    (is (= [["b"] []] [(started port) (waiting port)]))))

(deftest a-start-without-a-thread-gives-its-place-back
  (let [{:keys [world] :as port} (full-host)
        threads (atom 0)
        port    (assoc port :async! (fn [thunk]
                                      (if (= 1 (swap! threads inc))
                                        (throw (OutOfMemoryError. "unable to create native thread"))
                                        (thunk))))]
    (queue/admit! port [(ask "x")])
    (queue/admit! port [(ask "y")])
    (swap! world assoc :rows [])
    (is (= ["x" "y"] (queue/pump! port)))
    (is (= ["y"] (started port)))
    (is (= ["y"] (map :id (vals (:reserved @(:state* port))))))
    (is (= [["x" :error]] (filter (comp #{"x"} first) (told port))))
    (testing "and the parent hears why"
      (is (some #(str/includes? (:message %) "unable to create native thread") (:shouts @world))))))
