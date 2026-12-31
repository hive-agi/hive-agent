(ns hive-agent.hygiene.observer
  "Effectful tool-observation shell over the pure session-activity ledger."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.config :as config]
            [hive-agent.hygiene.ledger :as ledger]
            [malli.core :as m]))

(def ^:private Observation
  [:map
   [:tool :string]
   [:command [:maybe :string]]
   [:input :map]
   [:cwd :any]
   [:agent-id :any]
   [:caller-id {:optional true} :string]
   [:verified-caller-id {:optional true} :string]
   [:at :int]
   [:outcome [:enum :ok :error]]])

(def ^:private defaults
  (delay (edn/read-string
          (slurp (io/resource "hive_agent/hygiene/defaults.edn")))))

(def ^:dynamic *config-fn*
  "Read the hygiene section of config.edn in the ledger's expected shape."
  (fn [] {:hygiene (config/config-edn-value [:hygiene])}))

(defonce ^:private state (atom {}))

(defn session-of
  "Prefer a verified caller over its claimed identity, then the agent id."
  [observation]
  (some (fn [id]
          (when-not (str/blank? (str id))
            (str id)))
        ((juxt :verified-caller-id :caller-id :agent-id) observation)))

(defn event-kind
  "Classify a tool observation, ignoring a transport's tool-name prefixes."
  [config observation]
  (let [tool (last (str/split (:tool observation) #"__" -1)) ; pattern-exempt: split a tool transport's literal delimiter
        kinds (merge (:event-kinds @defaults)
                     (get-in config [:hygiene :event-kinds]))]
    (get kinds [tool (:command observation)]
         (or (get-in config [:hygiene :default-kind])
             (:default-kind @defaults)))))

(defn observation->event
  "Turn a successful, identified observation into a ledger event."
  [config observation]
  (when-let [session (and (= :ok (:outcome observation))
                          (session-of observation))]
    {:session session
     :kind (event-kind config observation)
     :at (:at observation)}))

(defn observe!
  "Record one observation; a malformed observation or failed port cannot escape."
  [observation]
  (try
    (let [config (*config-fn*)]
      (when-let [event (observation->event config observation)]
        (swap! state #(ledger/record (:hygiene config) % event))))
    (catch Throwable _ nil)))

(defn session-summary
  "Summarize one session when the analysis thresholds are configured."
  [session now]
  (try
    (let [config (:hygiene (*config-fn*))]
      (when (:idle-gap-ms config)
        (ledger/summary config @state session now)))
    (catch Throwable _ nil)))

(defn ledger
  "The current ledger: session string -> vector of events."
  []
  @state)

(defn reset-state!
  "Forget all recorded session activity."
  []
  (reset! state {}))

(m/=> session-of [:=> [:cat Observation] [:maybe :string]])
(m/=> event-kind [:=> [:cat [:maybe :map] Observation] :keyword])
(m/=> observation->event [:=> [:cat [:maybe :map] Observation]
                         [:maybe ledger/Event]])
(m/=> observe! [:=> [:cat Observation] :any])
(m/=> session-summary [:=> [:cat :string :int] [:maybe ledger/Summary]])
(m/=> ledger [:=> [:cat] [:map-of :string [:vector ledger/Event]]])
(m/=> reset-state! [:=> [:cat] [:map-of :string [:vector ledger/Event]]])
