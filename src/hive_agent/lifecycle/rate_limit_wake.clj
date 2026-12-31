;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.lifecycle.rate-limit-wake
  "Observe identified account switches for durable rate-limit parks. The
   normal await deadline stays armed. Only the registry can start a wake,
   so a concurrent deadline, manual wake or cancel cannot start it twice."
  (:require [hive-agent.auth.quota-account :as quota]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.loop.rate-limit-park :as park]
            [hive-dsl.resolve :refer [try-resolve]]
            [hive-spi.agent.spawn-route.registry :as route]
            [taoensso.timbre :as log]
            [malli.core :as m])
  (:import [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]))

(defn- resolved-vendor [owner]
  (let [r (:ok (route/route-spawn {:provider (:provider owner) :model (:model owner)
                                  :agent-type :ling
                                  :spawn-mode (or (:spawn-mode owner) "hive-agent")}))]
    (when (= :substrate/oauth-direct (:substrate r))
      (some-> (:provider r) keyword))))

(def ParkAwaiter
  "The keys of an await registry row the watcher reads. Only a rate-limit
   park of an identified account carries :rate-limit/account."
  [:map
   [:id :string]
   [:status :keyword]
   [:deadline {:optional true} [:maybe :int]]
   [:owner [:map
            [:ling-id {:optional true} [:maybe :string]]
            [:rate-limit/account {:optional true}
             [:maybe [:map [:vendor :keyword] [:id :string]]]]]]])

(defn wake-switches!
  "Once per tick, read the current account once per vendor with an armed
   park. `offer!` is the await registry's conditional event delivery port.
   No ledger entry is shortened or cleared. Returns the number offered.
   All six arguments are required."
  [awaiters route-vendor account-of & [ledger-value now offer!]]
  (let [active (memoize account-of)]
    (reduce (fn [n {:keys [owner id status] :as awaiter}]
              (let [vendor (get-in owner [:rate-limit/account :vendor])]
                (if (and (= :armed status) vendor
                         (= vendor (route-vendor owner))
                         (let [account (active vendor)]
                           (park/switch-wake? awaiter account
                                              (ledger/verdict ledger-value vendor now 0 account)
                                              now)))
                  (do (offer! id {:type :manual :data {:to (:ling-id owner)
                                                      :reason :quota-account-changed}})
                      (inc n))
                  n)))
            0 awaiters)))

(m/=> wake-switches!
  [:=> [:cat [:sequential ParkAwaiter] ifn? ifn? ledger/Ledger :int ifn?] nat-int?])

(defn- daemon-executor
  "A single-thread scheduler whose thread never holds the JVM open."
  ^ScheduledExecutorService []
  (Executors/newSingleThreadScheduledExecutor
   (reify ThreadFactory
     (newThread [_ task]
       (doto (Thread. ^Runnable task "hive-agent-rate-limit-wake")
         (.setDaemon true))))))

(defn- tick!
  "One check of the live registry, if there is one. An Exception is logged by
   class only and swallowed: a throw would cancel the schedule."
  [registry awaiters offer!]
  (try
    (when-let [reg (registry)]
      (wake-switches! (awaiters reg) resolved-vendor
                      quota/*active-id* (ledger/snapshot)
                      (ledger/*now*) #(offer! reg %1 %2)))
    (catch Exception e
      (log/warn "Rate-limit wake check failed" (class e)))))

(defn start!
  "Start one bounded poller while the addon is mounted. Returns a stop fn
   (or nil off-host). Never initializes the registry just to inspect it."
  []
  (let [registry (try-resolve 'hive-mcp.await.registry/current-registry)
        awaiters (try-resolve 'hive-mcp.await.registry/awaiters)
        offer! (try-resolve 'hive-mcp.await.registry/offer!)]
    (when (and registry awaiters offer!)
      (let [^ScheduledExecutorService executor (daemon-executor)]
        (.scheduleWithFixedDelay executor
                                 ^Runnable (fn [] (tick! registry awaiters offer!))
                                 0 5 TimeUnit/SECONDS)
        #(.shutdownNow executor)))))

(m/=> start! [:=> [:cat] [:maybe fn?]])
