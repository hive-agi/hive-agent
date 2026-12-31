;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.rewire
  "Re-route a live host without remounting the addon.

   `plan` is pure: from the mounted addon's state and a routing env it builds
   the single-ling backend to register and the wave fields to swap. `rewire!`
   applies a plan through injected ports, so the running wave and the lings
   it owns are untouched."
  (:require [hive-agent.provider.wave :as pwave]
            [hive-agent.provider.door-routes :as door-routes]))

(defn plan
  "What re-routing the addon whose state is STATE under routing ENV changes:
   {:substrate-opts :headless-backend :wave {:resolve-fn :known-providers}}.
   :headless-backend wraps the live composed (:backend STATE) over the door
   routes (:door-routes STATE), else `door-routes/store`, so a ling spawned
   through the previous door keeps its route."
  [state env]
  (let [opts (pwave/substrate-opts env)]
    {:substrate-opts   opts
     :headless-backend (pwave/single-ling-backend (:backend state) opts
                                                  (or (:door-routes state) door-routes/store))
     :wave             (select-keys opts [:resolve-fn :known-providers])}))

(defn rewire!
  "Re-route the addon whose state atom is STATE through PORTS:
   :routing-env  (fn [{:subscriptions s}] -> env)
   :register!    (fn [id backend opts]) registers the host's headless backend
   :update-wave! (fn [f & args]) swaps the live wave
   Returns {:registered :wave-keys}, or {:error :rewire/not-mounted} when the
   addon holds no composed backend."
  [state {:keys [routing-env register! update-wave!]}]
  (let [s @state]
    (if-not (:backend s)
      {:error :rewire/not-mounted}
      (let [p (plan s (routing-env {:subscriptions (:subscriptions s)}))]
        (register! :hive-agent (:headless-backend p) (pwave/headless-registration (:substrate-opts p)))
        (update-wave! (fn [w] (when w (merge w (:wave p)))))
        (swap! state assoc :substrate-opts (:substrate-opts p))
        {:registered :hive-agent :wave-keys (vec (sort (keys (:wave p))))}))))

(defn live-ports
  "The production ports of `rewire!`, soft-resolved so this namespace loads
   without hive-mcp."
  []
  {:routing-env  @(requiring-resolve 'hive-agent.provider.host/routing-env)
   :register!    (fn [id backend opts]
                   (when-let [f (requiring-resolve 'hive-mcp.agent.ling.headless-registry/register-headless!)]
                     (f id backend opts)))
   :update-wave! @(requiring-resolve 'hive-agent.swarm.mcp-tool/update-wave!)})
