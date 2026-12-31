(ns hive-agent.swarm.wip-queue.neutral-shout-test
  "What the line says about a ling does not change the registry row of that
   ling, judged by the host's own reading of a shout."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.stub :refer [ask ends! full-host told]]))

(defn- status-of
  "The status the host gives the ling that `shout` is about, or nil."
  [{:keys [event-type] :as shout}]
  ((requiring-resolve 'hive-mcp.hivemind.messaging/shout-slave-status)
   event-type (dissoc shout :agent-id :event-type)))

(deftest a-shout-about-a-ling-leaves-its-row-alone
  (let [{:keys [world state*] :as port} (full-host)]
    (is (= :working (status-of {:agent-id "x" :event-type :progress :message "on it"}))
        "the host does read a status from the shout of a ling")
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (swap! state* assoc-in [:reserved "t"] {})
    (doseq [answer [{:error "heap" :retry-ms 0 :hold :heap} {:ok? true}]]
      (swap! world assoc-in [:answers "x"] answer)
      (queue/pump! port))
    (queue/admit! port [(ask "y")])
    (ends! port "r2")
    (swap! world assoc-in [:answers "y"] {:error "card is claimed"})
    (queue/pump! port)
    (is (= #{["x" :progress] ["y" :error] ["spawn-queue" :error]} (set (told port))))
    (is (= [nil] (distinct (map status-of (:shouts @world)))))))
