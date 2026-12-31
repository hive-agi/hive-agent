(ns hive-agent.sixth-sense.liveness-rig
  "Stub ports for the spawn-liveness tests: a spawn source over an atom that
   COUNTS its reads and, like the host slave index, notifies change
   subscribers whenever the atom changes; a recording process-evidence stub;
   a recording change feed; a stub delivery registry; a stub clock and a
   RECORDING sink in front of a real sensorium. No thread: tests drive
   `tick!`."
  (:require [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.liveness-probe :as probe]
            [hive-agent.sixth-sense.state :as state]))

(defprotocol StubDeliveryChannel
  (channel-id [this])
  (available? [this])
  (deliver! [this event]))

(defrecord StubSpawns [spawns* reads*]
  liveness/ISpawnSource
  (spawns [_] (swap! reads* inc) @spawns*))

(defrecord StubEvidence [claims* probes*]
  probe/IProcessEvidence
  (claimed [_ agents _roots]
    (swap! probes* conj (set agents))
    (into #{} (filter @claims*) agents)))

(defrecord StubChanges [subs*]
  probe/ISlaveChanges
  (subscribe! [_ key f] (swap! subs* assoc key f) true)
  (unsubscribe! [_ key] (swap! subs* dissoc key) nil))

(defn stub-port
  "A delivery registry over the `channels` atom."
  [channels]
  {:protocol    StubDeliveryChannel
   :register!   (fn [ch] (swap! channels assoc (channel-id ch) ch))
   :unregister! (fn [id] (swap! channels dissoc id))})

(defn rig
  "A liveness source wired to stubs, attached to a recording sink over a
   sensorium. `start` is the clock at attach."
  ([] (rig {}))
  ([{:keys [start initial window-ms] :or {start 1000 initial [] window-ms 90000}}]
   (let [now         (atom start)
         spawns*     (atom initial)
         reads*      (atom 0)
         claims*     (atom #{})
         probes*     (atom [])
         pid-probes* (atom [])
         live-pids*  (atom #{})
         subs*       (atom {})
         channels    (atom {})
         s           (state/->sensorium {:clock #(deref now)})
         emitted     (atom [])
         src         (liveness/liveness-source
                      {:spawn-source (->StubSpawns spawns* reads*)
                       :evidence     (->StubEvidence claims* probes*)
                       :alive?       (fn [pid] (swap! pid-probes* conj pid) (contains? @live-pids* pid))
                       :changes      (->StubChanges subs*)
                       :agent-keys   (fn [a] (if-let [[_ base] (re-matches #"(.+):\d+" a)] [a base] [a]))
                       :channel      (collect/delivery-channel-source
                                      (constantly (stub-port channels)) liveness/life-channel-id
                                      collect/agent-event?)
                       :clock        #(deref now)
                       :window-ms    window-ms
                       :tick-ms      nil})]
     ;; the registry notifies its subscribers on every slave change
     (add-watch spawns* ::changes (fn [_ _ _ _] (doseq [f (vals @subs*)] (f))))
     (collect/attach! src (fn [shout] (swap! emitted conj shout) (state/sense! s shout)))
     {:now now :spawns* spawns* :reads* reads* :claims* claims* :probes* probes*
      :channels channels :pid-probes* pid-probes* :live-pids* live-pids* :subs* subs*
      :sensorium s :emitted emitted :src src
      :fanout! (fn [event] (doseq [ch (vals @channels)] (deliver! ch event)))})))

(defn spawn! [{:keys [spawns*]} agent at]
  (swap! spawns* conj {:agent agent :parent "coord-1" :cwd "/work/repo" :project "hive" :spawned-at at}))

(defn spawn-pid! [{:keys [spawns*]} agent at pid]
  (swap! spawns* conj {:agent agent :parent "coord-1" :cwd "/work/repo" :project "hive"
                       :spawned-at at :pid pid}))

(defn advance! [{:keys [now]} ms] (swap! now + ms))

(defn senses [{:keys [sensorium]}] (:senses (state/drain sensorium nil)))
