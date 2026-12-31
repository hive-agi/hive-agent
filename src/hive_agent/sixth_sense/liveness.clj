;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.liveness
  "Spawn liveness: a ling spawned and never heard from within a window
   becomes ONE :sense/never-started sense naming the agent, its parent and
   its cwd.

   Pure      the WATCH value {agent-id Watch}, :state one of :pending :alive
             :reported :orphaned (`observe-spawns`, `heard`, `step`, ...).
   Ports     ISpawnSource (who is registered, with the pid each RECORDED);
             liveness-probe's IProcessEvidence and ISlaveChanges. Life
             signals: a collect delivery channel plus the loop event
             dispatcher; caller id \"<agent>:<session>\" counts for <agent>.
   Boundary  LivenessSource (collect/IShoutSource) and `tick!`.

   Cost per tick: the registry is re-read only after it reported a change
   (every tick without a change feed). Only PENDING watches are probed: a
   recorded pid by `pid-alive?` (no file read); a pid-less ling by the
   environ of the recorded pids and their children, never every
   /proc/*/environ. A change ticks at once (coalesced).


   Window: opts :window-ms > config.edn [:services :agent :sixth-sense
   :never-started-ms] > AGENT_SS_NEVER_STARTED_MS env > 300000 (5 min)."
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.liveness-probe :as probe]
            [taoensso.timbre :as log]
            [hive-agent.events.dispatch :as events]
            [hive-agent.sixth-sense.restart :as restart])
  (:import [java.util Date]
           [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]))

(def event-type :never-started)
(def life-channel-id :sixth-sense/liveness)
(def default-window-ms 300000)
(def default-tick-ms 5000)

;; =============================================================================
;; Pure: the watch value
;; =============================================================================

(defn reportable?
  "Does watch or spawn `m` name its PARENT? Only then is a never-started
   sense worth sending: coordinators and restored stale entries register
   parentless (2026-10-13: 367 of 512 retained senses were those). Pure."
  [{:keys [parent]}]
  (and (string? parent) (not (str/blank? parent))))

(defn- track
  "`watch` with `spawn` watched in `state`. A watched agent keeps state and
   clock but LEARNS a parent named later (a nil erases nothing); an
   :orphaned watch gaining a parent is pending again."
  [watch {:keys [agent] :as spawn} state]
  (if-let [seen (get watch agent)]
    (if (and (not (reportable? seen)) (reportable? spawn))
      (assoc watch agent
             (cond-> (into seen (filter (comp some? val)) (select-keys spawn [:parent :cwd :project]))
               (= :orphaned (:state seen)) (assoc :state :pending)))
      watch)
    (assoc watch agent (assoc spawn :state state))))

(defn observe-spawns
  "`watch` fitted to the registered `spawns`: unregistered agents are
   dropped (a ling killed before it started is not reported), new ones are
   watched. A spawn older than `since` is taken as alive; one with no time
   counts from `now`. A spawn restored from an earlier host is never
   pending: its silence comes from the restart, and `restarted` reports it.
   :process? true on a spawn is a life signal. Pure."
  [watch spawns since now]
  (let [spawns (filter #(string? (:agent %)) spawns)
        fitted (reduce (fn [w {:keys [spawned-at] :as s}]
                         (let [at (if (number? spawned-at) (long spawned-at) now)]
                           (track w (-> s (dissoc :process? :pid) (assoc :spawned-at at))
                                  (if (or (< at since) (restart/restored? s)) :alive :pending))))
                       (select-keys watch (map :agent spawns))
                       spawns)]
    (reduce (fn [w {:keys [agent process?]}]
              (if (and process? (= :pending (get-in w [agent :state])))
                (assoc-in w [agent :state] :alive)
                w))
            fitted spawns)))

(defn heard
  "A life signal from `agent`: pending becomes alive, reported records the
   late signal, a restarted watch keeps its state (it was already reported
   once), an unwatched agent is remembered as alive. Pure."
  [watch agent]
  (case (get-in watch [agent :state])
    :pending (assoc-in watch [agent :state] :alive)
    :reported (assoc-in watch [agent :life?] true)
    :restarted (assoc-in watch [agent :life?] true)
    :alive watch
    (assoc watch agent {:agent agent :state :alive})))

(def restart-keys [:parent :cwd :project :restored-at :restored-status :last-event-at])

(defn restarted
  "`watch` with each watched ling of `spawns` that the host restart left
   without a loop (`restart/orphaned?`) marked :restarted, only once. Pure."
  [watch spawns]
  (reduce (fn [w {:keys [agent] :as s}]
            (if (and (contains? w agent)
                     (not= :restarted (get-in w [agent :state]))
                     (restart/orphaned? s))
              (update w agent merge
                      (into {} (filter (comp some? val)) (select-keys s restart-keys))
                      {:state :restarted})
              w))
          watch spawns))

(defn step
  "`watch` after one pass over `spawns` at `now`: a watch pending for
   `window-ms` becomes :reported (names a parent) or :orphaned, and a ling
   the host restart stopped becomes :restarted (`restarted`). Pure."
  [watch spawns since now window-ms]
  (let [w (observe-spawns watch spawns since now)
        w (reduce-kv (fn [acc agent {:keys [state spawned-at] :as v}]
                       (if (and (= :pending state) (>= (- now spawned-at) window-ms))
                         (assoc-in acc [agent :state] (if (reportable? v) :reported :orphaned))
                         acc))
                     w w)]
    (restarted w (filter #(string? (:agent %)) spawns))))

(defn newly-reported
  "Watches reported in `new` and not in `old`, oldest spawn first. Pure."
  [old new]
  (->> (vals new)
       (filter #(and (= :reported (:state %))
                     (not= :reported (get-in old [(:agent %) :state]))))
       (sort-by (juxt :spawned-at :agent))
       vec))

(defn newly-restarted
  "Watches :restarted in `new` and not in `old`, sorted by last event, oldest first. Pure."
  [old new]
  (->> (vals new)
       (filter #(and (= :restarted (:state %))
                     (not= :restarted (get-in old [(:agent %) :state]))))
       (sort-by (juxt #(or (:last-event-at %) 0) :agent))
       vec))

(defn unproven
  "Agents `spawns` would leave pending in `watch` at `now`: the only ones a
   process probe can still change. Pure."
  [watch spawns since now]
  (let [w (observe-spawns watch spawns since now)]
    (into #{} (comp (map :agent) (filter #(= :pending (get-in w [% :state])))) spawns)))

(defn pending-pids
  "{agent pid} for the agents of `spawns` in `pending` that recorded a pid:
   the only pids worth probing. Pure."
  [pending spawns]
  (into {} (comp (filter #(and (contains? pending (:agent %)) (some? (:pid %))))
                 (map (juxt :agent :pid)))
        spawns))

(defn with-processes
  "`spawns` with :process? true on every agent in `proven`. Pure."
  [proven spawns]
  (if (seq proven)
    (mapv #(cond-> % (contains? proven (:agent %)) (assoc :process? true)) spawns)
    spawns))

(defn never-started-shout
  "The shout a reported watch is perceived through. Pure."
  [{:keys [agent parent cwd project spawned-at backend-error wire-tail sandbox-args]} now window-ms]
  {:agent-id   agent
   :event-type event-type
   :shout-id   (str "never-started:" agent "@" spawned-at)
   :parent-id  parent
   :project-id project
   :timestamp  now
   :message    (str "ling " agent " never started: no life signal "
                    (quot window-ms 1000) " s after spawn (parent "
                    (or parent "none") ", cwd " (or cwd "unknown") ")"
                    (when (seq backend-error) (str ". Backend reported: " backend-error))
                    (when (and (not (seq backend-error)) (seq wire-tail))
                      (str ". Last wire message: " wire-tail))
                    (when (seq sandbox-args) (str ". Resolved sandbox: " sandbox-args)))})

;; =============================================================================
;; Port: who was spawned
;; =============================================================================

(defprotocol ISpawnSource
  (spawns [this]
    "Every ling registered now as [{:agent :parent :cwd :project
     :spawned-at :pid?}], or nil when the registry cannot be read. :pid is
     the process id the registry RECORDED for the ling, unprobed."))

(defn- id-str [v]
  (cond (string? v) (when-not (str/blank? v) v)
        (keyword? v) (name v)
        (some? v) (str v)
        :else nil))

(defn slave->spawn
  "A host swarm-registry slave entity as a spawn. Pure: nothing is probed,
   and :slave/status and :slave/alive? are ignored (life is EVIDENCE),
   except that a row restored from an earlier host carries its restore
   facts (restart/restore-facts). A recorded :slave/process-pid rides along
   as :pid."
  [slave]
  (let [t   (or (:slave/spawned-at slave) (:slave/created-at slave))
        pid (:slave/process-pid slave)
        kb  (id-str (:slave/kanban-task-id slave))]
    (cond-> (merge {:agent      (id-str (:slave/id slave))
                    :parent     (id-str (or (:slave/parent slave) (:slave/parent-id slave)))
                    :cwd        (:slave/cwd slave)
                    :project    (id-str (:slave/project-id slave))
                    :spawned-at (cond (instance? Date t) (.getTime ^Date t)
                                      (number? t) (long t)
                                      :else nil)}
                   (restart/restore-facts slave))
      (some? pid) (assoc :pid pid)
      (some? kb) (assoc :kanban-task-id kb)
      (string? (:slave/error-message slave)) (assoc :backend-error (:slave/error-message slave))
      (string? (:slave/wire-tail slave)) (assoc :wire-tail (:slave/wire-tail slave))
      (sequential? (:slave/sandbox-args slave)) (assoc :sandbox-args (:slave/sandbox-args slave)))))

(defrecord RegistrySpawnSource [slaves-fn]
  ISpawnSource
  (spawns [_]
    (when-let [f (slaves-fn)]
      (try (mapv slave->spawn (f))
           (catch Throwable t
             (log/debug t "[sixth-sense] swarm registry unreadable")
             nil)))))

(defn host-slaves-fn
  "hive-mcp's swarm registry reader, or nil off-host."
  []
  (try (requiring-resolve 'hive-mcp.swarm.datascript/get-all-slaves)
       (catch Throwable _off-host nil)))

(defn registry-spawn-source
  "Spawns read through `slaves-fn` (0-arity returning the registry reader,
   default the host's). Recorded pids are reported, not probed."
  ([] (registry-spawn-source host-slaves-fn))
  ([slaves-fn] (->RegistrySpawnSource slaves-fn)))

(defn host-agent-keys
  "Watch keys for a speaker id: hive-dsl's caller-id rule (\"he-x:42\" ->
   [\"he-x:42\" \"he-x\"]) when shipped, else the id alone."
  [agent]
  (or (try (when-let [f (requiring-resolve 'hive-dsl.context.identity/caller-id-lookup-keys)]
             (seq (f agent)))
           (catch Throwable _older-hive-dsl nil))
      [agent]))

;; --- Config ---

(defn- positive-long [v]
  (cond (and (integer? v) (pos? v)) (long v)
        (string? v) (let [n (parse-long (str/trim v))] (when (and n (pos? n)) n))
        :else nil))

(defn configured-window-ms
  "The liveness window in ms: config.edn > env > `default-window-ms`."
  []
  (or (try (when-let [getter (requiring-resolve 'hive-mcp.config.core/get-in-config)]
             (positive-long (getter [:services :agent :sixth-sense :never-started-ms])))
           (catch Throwable _no-host-config nil))
      (positive-long (System/getenv "AGENT_SS_NEVER_STARTED_MS"))
      default-window-ms))

;; --- Boundary: the source ---

(defn- quietly
  "(f) or nil when it throws: a failed probe proves nothing."
  [what f]
  (try (f) (catch Throwable t (log/debug t "[sixth-sense] probe failed" what) nil)))

(def refresh-ms
  "Longest a cached registry read is trusted, even with a quiet feed."
  60000)

(defn- read-spawns!
  "The registry's spawns at `now`: with a live change feed the last read is
   reused until a change (or `refresh-ms`); a failed read is not cached."
  [{:keys [spawn-source subscribed* cache*]} now]
  (let [{:keys [fresh? read-at] :as cached} @cache*]
    (if (and fresh? @subscribed* (< (- now read-at) refresh-ms))
      (:spawns cached)
      (let [ss (spawns spawn-source)]
        (when (some? ss) (reset! cache* {:fresh? true :spawns ss :read-at now}))
        ss))))

(defn- proven
  "The pending agents of `ss` a process proves alive: a recorded pid that
   runs (`alive?`), else a process under the recorded pids claiming them."
  [{:keys [evidence alive?]} pending ss]
  (let [recorded   (pending-pids pending ss)
        by-pid     (into #{} (keep (fn [[a pid]] (when (quietly a #(alive? pid)) a))) recorded)
        unrecorded (into #{} (remove recorded) pending)
        by-env     (when (and evidence (seq unrecorded))
                     (quietly :claimed #(probe/claimed evidence unrecorded
                                                       (into [] (keep :pid) ss))))]
    (into by-pid by-env)))

(defn tick!
  "One pass: read the registry (or reuse it, see `read-spawns!`), prove
   life only for watches still pending (`proven`), and push into the sink
   one never-started shout per watch newly overdue that is `reportable?`,
   plus one host-restart shout per ling newly `restarted`. Returns the
   shouts it pushed."
  [{:keys [clock window-ms watch* since* sink*] :as source}]
  (let [now (clock)]
    (if-let [ss (read-spawns! source now)]
      (let [since     (or @since* now)
            pending   (unproven @watch* ss since now)
            ss        (with-processes (when (seq pending) (proven source pending ss)) ss)
            [old new] (swap-vals! watch* step ss since now window-ms)
            ;; A life event can race the step above; recheck before delivery.
            shouts    (into (into [] (comp (filter reportable?)
                                          (remove #(get-in @watch* [(:agent %) :life?]))
                                          (map #(never-started-shout % now window-ms)))
                                  (newly-reported old new))
                            (map #(restart/orphan-shout % now))
                            (newly-restarted old new))]
        (when-let [sink @sink*]
          (doseq [s shouts] (sink s)))
        shouts)
      [])))

(defn- start-ticker! [source tick-ms]
  (let [ex (Executors/newSingleThreadScheduledExecutor
            (reify ThreadFactory
              (newThread [_ r]
                (doto (Thread. ^Runnable r "sixth-sense-liveness") (.setDaemon true)))))]
    (.scheduleWithFixedDelay ex
                             ^Runnable (fn []
                                         (try (tick! source)
                                              (catch Throwable t
                                                (log/warn t "[sixth-sense] liveness tick failed"))))
                             (long tick-ms) (long tick-ms) TimeUnit/MILLISECONDS)
    ex))

(defonce ^:private active-sources* (atom {}))

(def changes-key :sixth-sense/liveness)

(defn- slave-changed!
  "The registry changed a slave: the cached read is stale, and one tick runs
   soon on the ticker thread. Never blocks the transacting thread; a burst
   while a tick is queued collapses into it. No ticker, no tick."
  [{:keys [cache* ticker* queued*] :as source}]
  (swap! cache* assoc :fresh? false)
  (when-let [^ScheduledExecutorService ex @ticker*]
    (when (compare-and-set! queued* false true)
      (try (.execute ex ^Runnable (fn []
                                    (reset! queued* false)
                                    (try (tick! source)
                                         (catch Throwable t
                                           (log/warn t "[sixth-sense] liveness change tick failed")))))
           (catch Throwable _rejected (reset! queued* false))))))

(defn- hear-fn [watch* agent-keys]
  (fn [a] (doseq [k ((or agent-keys vector) a)] (swap! watch* heard k))))

(def ^:private loop-life-kinds
  #{:loop/session-started :loop/turn-started :llm/request-started
    :llm/response-received :tools/execution-requested :tools/execution-completed})

(defrecord LivenessSource [spawn-source evidence alive? changes agent-keys channel clock window-ms tick-ms
                           watch* since* sink* ticker* queued* subscribed* cache*]
  collect/IShoutSource
  (attach! [this sink]
    (when-let [previous (get @active-sources* life-channel-id)]
      (when-not (identical? previous this)
        (collect/detach! previous)))
    (swap! active-sources* assoc life-channel-id this)
    (when-not @sink*
      (reset! sink* sink)
      (reset! since* (clock))
      ;; Loop events do not pass through hivemind fanout: hear them at their
      ;; own dispatch boundary.
      (let [hear! (hear-fn watch* agent-keys)]
        (events/observe! [life-channel-id watch*]
                         (fn [[kind payload]]
                           (when (or (contains? loop-life-kinds kind)
                                     (and (= :headless/status-changed kind)
                                          (get-in payload [:native-run :run-id])))
                             (some-> (collect/agent-of payload) hear!)))))
      (when (and tick-ms (pos? tick-ms))
        (reset! ticker* (start-ticker! this tick-ms)))
      (log/info "[sixth-sense] liveness watch started" {:window-ms window-ms}))
    ;; The registry may not exist at startup: a repeated attach retries.
    (when (and changes (not @subscribed*))
      (swap! cache* assoc :fresh? false)
      (reset! subscribed* (boolean (probe/subscribe! changes changes-key #(slave-changed! this)))))
    ;; Nor may the host delivery registry: retry the channel alone.
    (when-not (collect/source-attached? channel)
      (let [hear! (hear-fn watch* agent-keys)]
        (collect/attach! channel (fn [event] (some-> (collect/agent-of event) hear!)))))
    this)
  (detach! [this]
    (when-let [^ScheduledExecutorService ex @ticker*]
      (.shutdownNow ex)
      (reset! ticker* nil))
    (events/unobserve! [life-channel-id watch*])
    (when (and changes @subscribed*)
      (probe/unsubscribe! changes changes-key))
    (reset! subscribed* false)
    (when (identical? this (get @active-sources* life-channel-id))
      (collect/detach! channel)
      (swap! active-sources* dissoc life-channel-id))
    (reset! sink* nil)
    this)
  collect/IAttachReport
  (source-id [_] :liveness)
  (attached? [_] (and (some? @sink*) (collect/source-attached? channel))))

(defn liveness-source
  "A never-started watch. Options (all optional): :spawn-source
   (ISpawnSource), :evidence (probe/IProcessEvidence; nil = lings without a
   recorded pid are proven by signals alone), :alive? (pid -> bool, default
   `probe/pid-alive?`), :changes (probe/ISlaveChanges, nil = none; default
   the host slave index), :agent-keys (speaker id -> watch keys), :channel
   (collect/IShoutSource delivering agent events), :clock (0-arity epoch
   ms), :window-ms, :tick-ms (nil or 0 = no ticker; the caller drives
   `tick!`)."
  ([] (liveness-source {}))
  ([{:keys [spawn-source channel clock window-ms] :as opts}]
   (->LivenessSource (or spawn-source (registry-spawn-source))
                     (if (contains? opts :evidence) (:evidence opts) (probe/proc-environ-evidence))
                     (or (:alive? opts) probe/pid-alive?)
                     (if (contains? opts :changes) (:changes opts) (probe/host-slave-changes))
                     (or (:agent-keys opts) host-agent-keys)
                     (or channel (collect/delivery-channel-source collect/host-delivery-port
                                                                  life-channel-id
                                                                  collect/agent-event?))
                     (or clock #(System/currentTimeMillis))
                     (or window-ms (configured-window-ms))
                     (if (contains? opts :tick-ms) (:tick-ms opts) default-tick-ms)
                     (atom {}) (atom nil) (atom nil) (atom nil) (atom false) (atom false)
                     (atom {:fresh? false :spawns nil}))))
