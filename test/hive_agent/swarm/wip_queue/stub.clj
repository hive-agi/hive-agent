(ns hive-agent.swarm.wip-queue.stub
  "A stub host for the line of waiting spawns: a port over atoms that a test
   changes and reads. Nothing is spawned."
  (:require [clojure.string :as str]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.host :as host])
  (:import [java.lang.management ManagementFactory]))

(def on {:enabled? true :places {:ok 2 :tight 1 :low 1} :read-only-presets ["explorer"]})

(defn row
  ([id parent] (row id parent :working))
  ([id parent status] #:slave{:id id :parent parent :spawned-by parent :status status}))

(defn stub
  "A stub host with `config`."
  ([] (stub on))
  ([config]
   (let [world (atom {:config config :rows [] :snapshot {:state :ok} :now 1000
                      :answers {} :started [] :shouts [] :ctx {:request {:caller-id "coordinator:c"} :ling-id nil}})]
     {:world      world
      :state*     (atom {:waiting [] :reserved {}})
      :config     #(:config @world)
      :snapshot   #(:snapshot @world)
      :rows       #(:rows @world)
      :wave-root? #(str/starts-with? % "wave-")
      :ended      #(get-in @world [:ended %])
      :card-taken #(get-in @world [:cards (:card %)])
      :priority   {"urgent" :high "later" :low}
      :context    #(:ctx @world)
      ;; who calls, as the host knows it: by default the parent the spawn names
      :spawner    #(get-in @world [:spawners (:name %)] (:parent %))
      :caller     #(:_caller_id %)
      :authority  (fn [asker _params] (get-in @world [:authority asker] {:grant nil :depth 1}))
      :ticket     #(host/ticket)
      :now-ms     #(:now @world)
      :start!     (fn [{:keys [id] :as request}]
                    (swap! world update :started conj request)
                    (let [answer (get-in @world [:answers id] {:ok? true})]
                      (when (:ok? answer)
                        (swap! world update :rows conj (row id (:parent request))))
                      answer))
      :shout!     #(swap! world update :shouts conj %)
      :async!     (fn [thunk] (thunk))
      :pump-soon! (constantly nil)})))

(defn full-host
  "A stub host whose two places r1 and r2 of coordinator:c have taken."
  []
  (doto (stub) (-> :world (swap! assoc :rows [(row "r1" "coordinator:c") (row "r2" "coordinator:c")]))))

(defn ask
  ([id] (ask id "coordinator:c"))
  ([id parent] {:name id :parent parent :params {:type "ling" :name id :parent parent}}))

(defn started [{:keys [world]}] (mapv :id (:started @world)))
(defn waiting [port] (mapv :name (queue/waiting-rows port)))
(defn told [{:keys [world]}] (mapv (juxt :agent-id :event-type) (:shouts @world)))
(defn ends! [{:keys [world]} id] (swap! world update :rows (partial filterv #(not= id (:slave/id %)))))

(defn waits-for?
  "Is `thread` stopped at the monitor of `lock`, which another thread holds?"
  [^Thread thread lock]
  (boolean
   (when (= Thread$State/BLOCKED (.getState thread))
     (when-let [info (.getThreadInfo (ManagementFactory/getThreadMXBean) (.getId thread))]
       (and (not= -1 (.getLockOwnerId info))
            (some-> (.getLockInfo info) .getIdentityHashCode (= (System/identityHashCode lock))))))))

(defn spin-until
  "Wait, without sleeping, until (f) is true. Throws after ten seconds."
  [f]
  (let [end (+ (System/nanoTime) 10000000000)]
    (loop []
      (when-not (f)
        (when (< end (System/nanoTime)) (throw (ex-info "the threads of the test never came to rest" {})))
        (Thread/onSpinWait)
        (recur)))))
