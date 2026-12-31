;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip-queue
  "The line of spawns that wait for a place on this host, and the pump that
   starts them. Who may start is decided by hive-agent.swarm.wip.

   OFF by default: config.edn [:services :agent :swarm :admission]
     {:enabled? true                             exactly true turns it on
      :places {:ok 10 :tight 6 :low 3}           builder places by host memory
      :overshoot-places 2                        the most over the limit
      :max-load-per-core 1.0 :max-swap-pct 90.0
      :aging-ms 1200000 :helper-wait-ms 600000 :max-wait-ms 7200000
      :read-only-presets [\"...\"]}              lings of only these cost half
   While it is off nothing is computed here for a spawn.

   `admit!` is asked by hive-agent.swarm.spawn-gate after its own checks. It
   answers nil (go on) or the text the caller reads instead of a spawn: QUEUED,
   or refused when it could never start.

   WHO ASKS is what the host itself knows of the call. The `parent` a spawn
   names is told what happens and decides nothing. Callers the host does not
   know share one swarm, are nobody's helpers and cannot cancel.

   A PLACE is reserved from the moment a ling is admitted until the swarm
   registry shows its row, so two spawns at once cannot take the last one. It
   belongs to a ticket, not to a name. A registry that cannot be read counts as
   a full host.

   THE START goes through the host's own gated spawn, under the request context
   of the call that queued it, with the grant decided at the ask; the host may
   narrow that grant and never widen it. Every other check of the gate runs
   again. The nearest ancestor that still runs hears once when the ling starts,
   when the host holds it back for a passing reason (full heap, rate limit; it
   keeps its place and does not stop the others), and when it is dropped:
     - its spawner ended, was killed, or has no registry row any more
     - its parent was killed
     - its card is done or claimed by a stranger
     - it waited longer than :max-wait-ms, or its start has not answered in time
     - it would now start nearer to the root than it was asked
     - the decision refuses it, or the host does for a reason that stays

   The line is in memory: a host restart loses it. Turning the config off
   queues nobody new; who already waits still starts in turn.

   Lings that start without `agent spawn` (dispatch of an idle ling, ling-wave,
   the DAG scheduler, the resume of a parked run) are counted, never queued."
  (:require [clojure.string :as str]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.response :refer [mcp-error mcp-json]]
            [hive-agent.swarm.wip :as wip]
            [hive-agent.swarm.wip-queue.host :as host]
            [hive-agent.swarm.wip-queue.rows :as rows]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-agent.swarm.wip-queue.places :as places]
            [hive-agent.swarm.wip-queue.pump :as pump]
            [hive-agent.swarm.wip-queue.reading :refer [look observe! reserve!]]
            [hive-agent.swarm.wip.reason :as reason])
  (:import [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]))

(def reservation-ms places/reservation-ms)

(def tick-ms 15000)

(def after-run-ms
  "The pause between the end of a run and the look at the line: the registry
   row of the ended ling needs a moment to say so."
  2000)

;; =============================================================================
;; State and ports
;; =============================================================================

(defonce ^{:private true :doc "See hive-agent.swarm.wip-queue.places."} state* (atom places/nobody))

(defonce ^:private worker* (atom nil))

(defn- on?
  "Is the limit on? Only when the raw `config` says exactly true. Reads nothing
   else of it, so a broken config is off and not a failed spawn."
  [config]
  (and (map? config) (true? (get (into {} config) :enabled?))))

(declare pump-soon!)

(defn default-port []
  {:state*     state*
   :config     host/config
   :snapshot   host/snapshot
   :rows       host/rows
   :wave-root? host/wave-root?
   :ended      host/ended
   :card-taken host/card-taken
   :priority   host/priority
   :context    host/context
   :spawner    host/spawner
   :caller     host/caller
   :authority  host/authority
   :ticket     host/ticket
   :now-ms     #(System/currentTimeMillis)
   :start!     host/start!
   :shout!     host/shout!
   :async!     (fn [thunk] (future (thunk)))
   :pump-soon! #(pump-soon! 0)})

;; =============================================================================
;; Asking for places
;; =============================================================================

(defn- ->request
  "What the line keeps of an ask {:name :parent :card :presets :params}. The
   named :parent is told what becomes of it and decides nothing. The :spawner,
   who really asked, decides whose share it takes, who waits for it and who may
   cancel it. When the host does not know who asked (nil), that is the share of
   the unknown swarm, nobody, and nobody. The :grant and :depth of the new ling
   are decided here, once, and go with it to its start; :refused says why it
   may not be spawned at all."
  [{:keys [priority context spawner authority]} {:keys [limits parents now]}
   {:keys [name parent card presets batch? params]}]
  (let [id    (or name (str "ling-" (random-uuid)))
        asker (spawner params)
        {:keys [grant depth refused]} (authority asker params)]
    {:id        id
     :ticket    (str (random-uuid))
     :grant     grant
     :depth     depth
     :refused   refused
     :named?    (some? name)
     :batch?    (boolean batch?)
     :spawner   asker
     :swarm     (rows/swarm-of parents asker)
     :kind      (rows/kind-of limits presets)
     :priority  (or (when card (priority card)) :medium)
     :ancestors (into #{} (filter some?) (cons (kinship/canonical-id asker) (rows/above parents asker)))
     :at        now
     :parent    parent
     :card      card
     :above     (rows/above parents parent)
     :project   (:project_id params)
     :params    (cond-> (assoc params :name id) grant (assoc :grant grant))
     :context   (context)}))

(defn- numbered
  "`requests` with their arrival numbers. No number is given twice."
  [{:keys [state*]} requests]
  (let [last-given (:arrivals (swap! state* update :arrivals (fnil + 0) (count requests)))
        first-new  (- last-given (dec (count requests)))]
    (mapv #(assoc %1 :arrival %2) requests (iterate inc first-new))))

(defn- holds-place?
  "Does one of `reserved` stand for this ask? By the ticket of the start that
   runs, or by the name, for the caller who asked before: the host asks twice
   for each operation of a batch, and a caller may send a spawn again that the
   host refused after its place was given. A name alone is not enough, and
   callers nobody knows are not one caller. A place the line itself starts from
   counts by its ticket only, or its caller could start the ling twice."
  [{:keys [spawner ticket]} reserved {:keys [name params]}]
  (let [asker (spawner params)]
    (or (= name (:id (get reserved (ticket))))
        (some (fn [{:keys [id batch? from-line?] by :spawner}]
                (and (not from-line?) (= name id) (= asker by) (or (some? asker) batch?)))
              (vals reserved)))))

(defn- line-up
  "`requests` behind `waiting`: {:waiting [r] :refuse [{:request :rule :reason}]}."
  [waiting requests]
  (reduce (fn [{:keys [waiting refuse]} request]
            (update (wip/enqueue waiting request) :refuse #(into refuse %)))
          {:waiting (vec waiting) :refuse []}
          requests))

(defn- queued-line
  "What became of one request that was put in the line."
  [{:keys [limits snapshot blind?] :as host} waiting starting {:keys [id]}]
  (cond
    (starting id)
    (str id " starts now")

    blind?
    (str id " is at place " (inc (count (take-while #(not= id (:id %)) waiting)))
         " (the swarm registry cannot be read, so the host counts as full)")

    :else
    (let [request (some #(when (= id (:id %)) %) waiting)
          {:keys [place reason used limit]}
          (wip/decide limits snapshot (assoc host :waiting (wip/cancel waiting id)) request)]
      (str id " is at place " place " (" reason "; " used " of " limit " units used)"))))

(defn- refusal [text] (str "agent spawn refused, nothing was spawned or queued: " text))

(defn- queued-text [{:keys [max-wait-ms]} lines]
  (str "QUEUED, this is not a failure: " (str/join "; " lines)
       ". Each starts by itself when a place is free, so do NOT send this spawn again. "
       "See the line with `agent spawn-queue`, leave it with `agent spawn-queue cancel=<name>`. "
       "It waits at most " (reason/minutes max-wait-ms) ", and you are told when it starts or is dropped. "
       "A restart of the host loses the line."))

(defn- place!
  "Give `requests` their places when all may start now (nil), else put them all
   in the line and answer the text. A nameless operation of a batch takes no
   place here: it asks again under a name nobody knows yet. Call it under the
   lock."
  [{:keys [state*] :as port} {:keys [waiting now] :as host} requests]
  (let [{line :waiting twice :refuse} (line-up waiting requests)
        {:keys [start refuse]}        (look host line)
        starting (into #{} (map (comp :id :request)) start)
        mine?    (into #{} (map :id) requests)
        refused  (filter (comp mine? :id :request) (concat twice refuse))]
    (cond
      (seq refused)
      (refusal (str (str/join " " (map :reason refused))
                    (when (seq twice)
                      (str ". One that waits starts by itself; to replace it, first call "
                           "`agent spawn-queue cancel=<name>`"))))

      (every? (comp starting :id) requests)
      (run! #(reserve! port now false %) (remove #(and (:batch? %) (not (:named? %))) requests))

      :else
      (do (swap! state* assoc :waiting line)
          (queued-text (:limits host) (mapv #(queued-line host line starting %) requests))))))

(defn- ask!
  "Places for those of `asks` that hold none yet."
  [{:keys [state* ticket] :as port} asks]
  (locking state*
    (let [host     (observe! port)
          reserved (places/whole @state*)
          holds?   #(and (:name %) (holds-place? port reserved %))
          requests (numbered port (map #(->request port host %) (remove holds? asks)))
          denied   (if (some #(places/abandoned? @state* (ticket) (:name %)) asks)
                     "the line gave up on this start, because it took too long"
                     (some :refused requests))]
      (if denied
        (refusal denied)
        (when-let [text (place! port host requests)]
          (if (some :depends-on? asks)
            (do (swap! state* assoc :waiting (:waiting host))
                (refusal "the host is full, and a batch with depends_on cannot wait in the line. Spawn its operations one by one, in order."))
            text))))))

(defn admit!
  "May the lings of `asks` start now? nil when they may, or when the limit is
   off; else the text for the caller: they wait in the line, or why they cannot.
   An ask is {:name :parent :card :presets :batch? :depends-on? :params}."
  ([asks] (admit! (default-port) asks))
  ([port asks]
   (when (and (seq asks) (on? ((:config port))))
     (when-let [text (ask! port asks)]
       ((:pump-soon! port))
       text))))

(defn enabled?
  "Is the limit on?"
  []
  (on? (host/config)))

(defn pump!
  "Start everyone in the line who may start now. Answers their ids."
  ([] (pump! (default-port)))
  ([port] (pump/pump! port)))

;; =============================================================================
;; Reading and leaving the line
;; =============================================================================

(defn pulse-entry
  "The line of `ss pulse` about the limit, or nil while it is off."
  ([] (pulse-entry (default-port)))
  ([{:keys [state* config] :as port}]
   (when (on? (config))
     (let [{:keys [limits snapshot running waiting blind?]} (locking state* (observe! port))
           {:keys [state total]} (wip/capacity limits snapshot)]
       {:running       (count running)
        :queued        (count waiting)
        :used          (if blind? total (wip/units limits running))
        :limit         total
        :state         state
        :load-per-core (:load-per-core snapshot)
        :swap-used-pct (:swap-used-pct snapshot)}))))

(defn asked-children
  "The spawns that wait in the line or start from it, as [{:id :parent}]."
  ([] (asked-children (default-port)))
  ([{:keys [state*]}] (places/children @state*)))

(defn waiting-rows
  "The line as data, first to start first."
  [{:keys [state*] :as port}]
  (let [{:keys [limits snapshot now] :as host} (locking state* (observe! port))]
    (->> (wip/line limits (wip/capacity limits snapshot) host)
         (map-indexed (fn [i {:keys [id parent swarm kind priority at]}]
                        {:place (inc i) :name id :parent parent :swarm swarm :kind kind
                         :priority priority :waiting-s (quot (- now at) 1000)}))
         vec)))

(defn cancel!
  "Take the spawn `id` out of the line for `caller`, who spawned it or stands
   above who did. {:cancelled id} or {:error s}. One whose start already runs
   cannot be called back, but it does not return to the line."
  [{:keys [state* rows]} caller id]
  (locking state*
    (let [{:keys [waiting] :as state} @state*
          mine     #(when (= id (:id %)) %)
          [ticket place] (some (fn [[_ r :as entry]] (when (and (:starting? r) (mine r)) entry))
                               (places/whole state))
          {:keys [spawner] :as request} (or (some mine waiting) place)
          parents (assoc (rows/spawners (rows)) id (str spawner))]
      (cond
        (nil? request)
        {:error (str "no spawn named " id " waits")}

        (not (kinship/may-extend? parents caller id))
        {:error (str "only an ancestor of " id " may cancel it" (when caller (str ", and " caller " is not one")))}

        ticket
        (do (swap! state* places/change ticket assoc :cancelled? true)
            {:error (str id " starts right now, too late to cancel. If the host sends it back, it does not "
                         "wait again; if it runs, end it with `agent kill`")})

        :else
        (do (swap! state* update :waiting wip/cancel id)
            {:cancelled id})))))

(defn handle-spawn-queue
  "`agent spawn-queue`: the line, or cancel=<name> to leave it."
  ([params] (handle-spawn-queue (default-port) params))
  ([port {:keys [cancel] :as params}]
   (if-let [id (some-> cancel str str/trim not-empty)]
     (let [answer (cancel! port ((:caller port) params) id)]
       (if (:error answer) (mcp-error (:error answer)) (mcp-json answer)))
     (mcp-json {:enabled (on? ((:config port))) :queue (waiting-rows port)}))))

;; =============================================================================
;; Worker
;; =============================================================================

(defn- quietly [f]
  (fn [] (try (f) (catch Throwable t (log/warn t "[wip-queue] the pump failed")))))

(defn pump-soon!
  "Look at the line in `ms`, on the worker. Nothing without one."
  [ms]
  (when-let [^ScheduledExecutorService w @worker*]
    (.schedule w ^Runnable (quietly pump!) (long ms) TimeUnit/MILLISECONDS)
    nil))

(defn- run-ended!
  "A run that ended frees its place."
  [[event {:keys [agent-id]}]]
  (when (= :loop/session-ended event)
    (swap! state* places/run-ended (str agent-id))
    (pump-soon! after-run-ms)))

(defn- new-worker ^ScheduledExecutorService []
  (Executors/newSingleThreadScheduledExecutor
   (reify ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "swarm-wip-queue") (.setDaemon true))))))

(defn uninstall!
  "Stop the pump. The line stays, for the next install in this JVM."
  []
  (dispatch/unobserve! ::wip-queue)
  (when-let [^ScheduledExecutorService w (first (reset-vals! worker* nil))]
    (.shutdownNow w))
  nil)

(defn install!
  "Pump the line when a run ends, and every `tick-ms`. One worker."
  []
  (uninstall!)
  (let [w (new-worker)]
    (reset! worker* w)
    (.scheduleWithFixedDelay w ^Runnable (quietly pump!) (long tick-ms) (long tick-ms) TimeUnit/MILLISECONDS)
    (dispatch/observe! ::wip-queue run-ended!)
    true))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Ask
  [:map
   [:name [:maybe :string]]
   [:parent :string]
   [:params :map]
   [:card {:optional true} [:maybe :string]]
   [:presets {:optional true} :any]
   [:depends-on? {:optional true} :boolean]])

(m/=> pump! [:function [:=> [:cat] [:vector :string]] [:=> [:cat :map] [:vector :string]]])
(m/=> cancel! [:=> [:cat :map [:maybe :string] :string]
               [:or [:map [:cancelled :string]] [:map [:error :string]]]])
(m/=> admit! [:function
              [:=> [:cat [:maybe [:sequential Ask]]] [:maybe :string]]
              [:=> [:cat :map [:maybe [:sequential Ask]]] [:maybe :string]]])
