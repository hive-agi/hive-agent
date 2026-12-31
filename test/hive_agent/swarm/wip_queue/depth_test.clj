(ns hive-agent.swarm.wip-queue.depth-test
  "A queued spawn never starts nearer to the root than it was asked, because
   its grant would then let it spawn deeper than allowed."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.stub :refer [ask ends! full-host row started told waiting]]))

(def ^:private grant {"max_depth" 3})

(defn- x-of-an-unknown-caller
  "A full host on which a caller nobody knows queued x under w, at depth 2. As
   in the host, the depth then comes from the row of the named parent."
  []
  (let [{:keys [world] :as port} (full-host)
        port (assoc port :authority
                    (fn [_asker {:keys [parent]}]
                      {:grant grant
                       :depth (if (some #(= parent (:slave/id %)) (:rows @world)) 3 1)}))]
    (swap! world #(-> % (assoc :spawners {"x" nil}) (update :rows conj (row "w" "coordinator:c" :idle))))
    (queue/admit! port [(ask "x" "w")])
    (ends! port "r1")
    port))

(deftest a-spawn-does-not-start-nearer-to-the-root-than-it-was-asked
  (let [port (x-of-an-unknown-caller)]
    (ends! port "w")
    (queue/pump! port)
    (is (= [[] []] [(started port) (waiting port)]))
    (is (= {} (:reserved @(:state* port))) "its place is free again")
    (is (= [["x" :error]] (told port)))
    (is (str/includes? (:message (first (:shouts @(:world port)))) "at depth 3 and would start at depth 1")))
  (testing "it starts while its parent is there"
    (let [port (x-of-an-unknown-caller)]
      (queue/pump! port)
      (is (= ["x"] (started port))))))
