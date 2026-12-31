(ns hive-agent.sixth-sense.host-channel-test
  "Host integration: the SenseChannel against hive-mcp's REAL IDeliveryChannel
   protocol and registry (the :test alias pins the released host). The
   subject IS the integration: that the runtime `extend` satisfies the host's
   protocol and that the host's own fanout reaches the sink."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.state :as state]))

(deftest sense-channel-rides-the-host-fanout
  (let [port (collect/host-delivery-port)]
    (is (some? port) "hive-mcp delivery registry resolvable on the test classpath")
    (when port
      (let [dc-get   (requiring-resolve 'hive-mcp.protocols.delivery-channel/get-channel)
            fanout!  (requiring-resolve 'hive-mcp.protocols.delivery-channel/fanout!)
            s        (state/->sensorium {:clock (constantly 1)})
            src      (collect/delivery-channel-source (constantly port))
            ;; The host fanout is process-wide: a ling an earlier test left
            ;; running may still shout through it (its late completion). Only
            ;; this test's own agent is the subject.
            own      (fn [] (filterv #(= "h1" (:sense/agent %)) (:senses (state/drain s nil))))]
        (try
          (collect/attach! src (partial state/sense! s))
          (is (satisfies? @(:protocol port) (dc-get :sixth-sense)))
          (fanout! {:agent-id "h1" :event-type :blocked :message "via host" :shout-id "h-1"})
          (fanout! {:agent-id "h1" :event-type :progress :message "chatter"})
          (let [deadline (+ (System/currentTimeMillis) 5000)]
            (while (and (empty? (own))
                        (< (System/currentTimeMillis) deadline))
              (Thread/sleep 20)))
          (is (= [["h-1" :sense/blocked "via host"]]
                 (mapv (juxt :sense/id :sense/class :sense/text) (own))))
          (finally
            (collect/detach! src)
            (is (nil? (dc-get :sixth-sense)))))))))
