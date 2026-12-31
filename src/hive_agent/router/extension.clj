(ns hive-agent.router.extension
  "Effectful shell joining config.edn, health observations and the pure router.
   Every extension invocation fails closed to the original spawn opts."
  (:require [hive-agent.config :as config]
            [hive-agent.router.health :as health]
            [hive-agent.router.overlay :as overlay]
            [hive-agent.router.pools :as pools]
            [hive-agent.swarm.admission :as admission]
            [malli.core :as m]))

(def ^:dynamic *config-fn*
  "Read the router section of config.edn in the shape the pure router expects."
  (fn [] {:router (config/config-edn-value [:router])}))

(defonce ^:private state
  (atom {:events [] :cursor 0}))

(defn record-event!
  "Append one provider/model health observation."
  [event]
  (:events (swap! state update :events conj event)))

(defn strategy-ctx
  "Return the live health set and round-robin cursor at `now` (epoch ms).
   A pool member the host's spawn admission refuses (the operator's model
   pin, GUARD-ROUTE-PIN) counts as unhealthy, so the
   strategy never picks it: the cheap pool runs a pinned member, or chooses
   none and the spawn keeps the host's route."
  [now]
  (let [health-config (get-in (*config-fn*) [:router :health])
        unhealthy (when health-config
                    (health/unhealthy
                     health-config now
                     (health/prune health-config now (:events @state))))
        off-policy (try (admission/refused-members
                         (into [] cat (vals (pools/pools (*config-fn*)))))
                        (catch Throwable _ #{}))]
    {:unhealthy (into (or unhealthy #{}) off-policy)
     :cursor (:cursor @state)}))

(defn spawn-overlay
  "Route spawn opts, advancing the cursor only when the router chose a member."
  [opts spawn-ctx]
  (try
    (let [routed ((overlay/overlay-fn *config-fn*
                                      #(strategy-ctx (System/currentTimeMillis)))
                  opts spawn-ctx)]
      (when (:router/choice routed)
        (swap! state update :cursor inc))
      routed)
    (catch Throwable _ opts)))

(defn reset-state!
  "Clear health observations and rewind round-robin selection."
  []
  (reset! state {:events [] :cursor 0}))

(m/=> record-event! [:=> [:cat health/Event] [:vector health/Event]])
(m/=> strategy-ctx [:=> [:cat :int]
                   [:map [:unhealthy [:set [:tuple :string :string]]]
                    [:cursor [:and :int [:>= 0]]]]])
(m/=> spawn-overlay [:=> [:cat overlay/Opts :any] overlay/Opts])
(m/=> reset-state! [:=> [:cat]
                    [:map [:events [:vector health/Event]]
                     [:cursor [:and :int [:>= 0]]]]])
