(ns hive-agent.sixth-sense.liveness-remount-test
  "A remounted liveness watch replaces the previous one: ticker, sink and
   api registry."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.events.dispatch :as events]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.liveness-rig :refer [->StubSpawns stub-port]]))

(defn- make-source [now spawns* channels window]
  (liveness/liveness-source
   {:spawn-source (->StubSpawns spawns* (atom 0))
    :evidence nil :changes nil :clock #(deref now) :window-ms window
    :tick-ms 1000000
    :channel (collect/delivery-channel-source
              (constantly (stub-port channels)) liveness/life-channel-id collect/agent-event?)}))

(deftest remount-replaces-the-old-liveness-ticker
  (let [now (atom 1000)
        spawns* (atom [])
        channels (atom {})
        old (make-source now spawns* channels 90000)
        new (make-source now spawns* channels 300000)
        old-shouts (atom [])
        new-shouts (atom [])]
    (try
      (collect/attach! old #(swap! old-shouts conj %))
      (let [old-ticker @(:ticker* old)]
        (is (some? old-ticker))
        (collect/attach! new #(swap! new-shouts conj %))
        (is (.isShutdown ^java.util.concurrent.ScheduledExecutorService old-ticker))
        (is (nil? @(:ticker* old)) "the prior ticker was stopped and cleared"))
      (is (nil? @(:sink* old)))
      (is (some? @(:ticker* new)))
      (swap! spawns* conj {:agent "heard" :spawned-at 2000})
      (events/emit! [:loop/turn-started {:agent-id "heard"}])
      (reset! now 302000)
      (liveness/tick! old)
      (liveness/tick! new)
      (is (empty? @new-shouts) "the replacement observer heard the ling")
      (is (empty? @old-shouts) "the previous sink cannot shout")
      (finally (collect/detach! new) (collect/detach! old)))))

(deftest remount-detaches-source-from-previous-api-registry
  (let [now (atom 1000)
        spawns* (atom [])
        channels (atom {})
        old (make-source now spawns* channels 300000)
        new (make-source now spawns* channels 300000)]
    (try
      (api/start! [old])
      (is (some? @(:ticker* old)))
      ;; A remount calls stop! on the defonce registry, then starts fresh.
      (api/stop!)
      (is (nil? @(:ticker* old)))
      (api/start! [new])
      (is (some? @(:ticker* new)))
      (is (nil? @(:sink* old)))
      (finally (api/stop!)))))
