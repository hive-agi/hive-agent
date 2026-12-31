;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.silence
  "Silence a WRAPPED coordinator's own wakers for the compact window, so its
   pane can go idle and the one compactor (hive-tmux S2,
   hive-tmux.claude.watch) can compact it. an earlier design decision:
   a wrapped coordinator's own event Monitor wakes it on every fleet event,
   so its pane is never idle and nobody can compact it.

   What wakes a coordinator, and what silencing does to each:
     - its `ss monitor` tail (a bb process, hive-agent.ss-monitor): a MUTE
       entry in the shared mute file (`mute-path`). A monitor whose --parent
       (the caller `ss monitor` was asked by) is a muted id HOLDS its cursor while muted: it prints
       and consumes nothing, and once the mute lifts it prints what it held,
       so the compacted session loses no sense.
     - its live awaiters in the hive await registry (owner :ling-id is the
       coordinator or a resume of it, or a manual filter {:to <coordinator>}):
       CANCELLED. A snapshot of each is kept on the mute entry, and the
       restore re-creates it under a new id (re-armed when it was armed and
       names a run).

   Restore (`restore!`): explicitly (`api/unsilence-wakers!`), on reseed (the
   compacted session asks `ss monitor` again), or once the TTL passes (a
   timer, plus a sweep on every silence and unmute). A failed compact
   therefore never leaves a coordinator deaf longer than the TTL. A monitor
   honours :until by itself, so even an unswept mute expires for it.

   Scope: only `coordinator:<token>` ids are acted on, and only awaiters owned
   by or addressed to one of the GIVEN ids. Other coordinators' wakers are
   never touched.

   Strata:
     Promote   coordinator-id? / own-awaiter? / muted? / silence-plan /
               restore-plan / recreate-request                       pure
     Port      {:mutes {:read :write!} :awaiters {:list :cancel! :create! :arm!}
                :now-ms}                                             fns
     Boundary  file-mutes / host-awaiters / default-ports / silence! /
               restore! / schedule-restore!"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.loop.park-owner :as park-owner]
            [malli.core :as m])
  (:import (java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit)))

(def default-ttl-ms
  "How long a silence holds when nothing restores it first."
  (* 15 60 1000))

(def max-ttl-ms
  "No silence holds longer than this, whatever the caller asks."
  (* 60 60 1000))

;;; Schemas

(def AwaiterSnapshot
  "What is kept of a cancelled awaiter so it can be re-created."
  [:map
   [:id :string]
   [:status :keyword]
   [:owner :map]
   [:subscription :map]
   [:deadline {:optional true} [:maybe :int]]
   [:prompt {:optional true} [:maybe :string]]])

(def Mute
  "One silenced coordinator id."
  [:map
   [:until :int]
   [:at :int]
   [:session-id {:optional true} [:maybe :string]]
   [:awaiters [:vector AwaiterSnapshot]]])

(def Mutes [:map-of :string Mute])

(def SilenceRequest
  "What hive-tmux S2 passes (hive-tmux.claude.ready/host-silencer)."
  [:map
   [:agent-ids [:sequential :string]]
   [:session-id {:optional true} [:maybe :string]]
   [:ttl-ms {:optional true} [:maybe :int]]])

(def SilenceResult
  "What silencing answers: the ids muted now, the ids that already were,
   the ids refused (not coordinator ids), the awaiters cancelled, and when
   the mute lifts by itself."
  [:map
   [:silenced [:vector :string]]
   [:already [:vector :string]]
   [:refused [:vector :string]]
   [:awaiters-cancelled [:vector :string]]
   [:until [:maybe :int]]
   [:ttl-ms :int]])

(def RestoreResult
  [:map
   [:restored [:vector :string]]
   [:awaiters-restored [:vector [:map
                                 [:was :string]
                                 [:now {:optional true} :string]
                                 [:error {:optional true} :any]]]]])

;;; Promote

(defn- text [v]
  (when (some? v)
    (let [s (if (keyword? v) (name v) (str v))]
      (when-not (str/blank? s) (str/trim s)))))

(defn coordinator-id?
  "Is `id` a coordinator id (`coordinator:<token>`, a token without dash or
   colon)? Pure."
  [id]
  (boolean (and (string? id) (re-matches #"coordinator:[^-\s:]+" (str/trim id)))))

(defn own-awaiter?
  "Is awaiter `a` a waker of coordinator `id`: owned by it (its :ling-id, or
   a resume of it), or addressed to it ({:to id} filter)? An awaiter that
   only names `id` as :parent / :spawned-by wakes a LING, not `id`. Pure."
  [id a]
  (let [ling (text (get-in a [:owner :ling-id]))
        to   (text (get-in a [:subscription :filter :to]))]
    (boolean (or (= id ling) (park-owner/resumed-from? id ling) (= id to)))))

(defn live-awaiter?
  "May `a` be cancelled: :pending or :armed. A :waking one is mid-resume
   and left alone. Pure."
  [a]
  (contains? #{:pending :armed} (:status a)))

(defn snapshot
  "What re-creating awaiter `a` needs. Pure."
  [a]
  (cond-> {:id (str (:id a)) :status (:status a) :owner (:owner a)
           :subscription (:subscription a)}
    (contains? a :deadline) (assoc :deadline (:deadline a))
    (contains? a :prompt) (assoc :prompt (:prompt a))))

(defn active-mutes
  "`mutes` without the entries whose :until has passed at `now`. Pure."
  [mutes now]
  (into {} (filter (fn [[_ mu]] (> (long (or (:until mu) 0)) (long now)))) mutes))

(defn muted?
  "Is any of `ids` muted at `now` in `mutes`? Pure."
  [mutes ids now]
  (let [live (active-mutes mutes now)]
    (boolean (some #(contains? live %) (keep text ids)))))

(defn clamp-ttl
  "`ttl-ms` within (0, max-ttl-ms]; `default-ttl-ms` when absent. Pure."
  [ttl-ms]
  (if (and (integer? ttl-ms) (pos? ttl-ms)) (min (long ttl-ms) max-ttl-ms) default-ttl-ms))

(defn silence-plan
  "What silencing `agent-ids` at `now` does, over the current `mutes` and
   registry `awaiters`. Pure.
   -> {:mutes mutes' :cancel [awaiter-id] :silenced [id] :already [id]
       :refused [id] :until ms-or-nil :ttl-ms n}
   An id already muted (not expired) is :already: nothing is cancelled twice
   and its :until does not move, so a repeated call is a no-op. Expired
   entries are kept for `restore-plan` to lift (their awaiters come back)."
  [{:keys [agent-ids session-id ttl-ms]} mutes awaiters now]
  (let [ttl     (clamp-ttl ttl-ms)
        until   (+ (long now) ttl)
        ids     (vec (distinct (keep text agent-ids)))
        coords  (filterv coordinator-id? ids)
        live    (active-mutes mutes now)
        fresh   (filterv #(not (contains? live %)) coords)
        per-id  (loop [[id & more] fresh taken #{} acc {}]
                  (if-not id
                    acc
                    (let [mine (filterv #(and (live-awaiter? %) (own-awaiter? id %)
                                              (not (taken (str (:id %)))))
                                        awaiters)]
                      (recur more (into taken (map (comp str :id)) mine) (assoc acc id mine)))))]
    {:mutes    (reduce (fn [acc id]
                         (assoc acc id (cond-> {:until until :at (long now)
                                                :awaiters (mapv snapshot (get per-id id))}
                                         (text session-id) (assoc :session-id (text session-id)))))
                       (or mutes {}) fresh)
     :cancel   (vec (mapcat #(map (comp str :id) (get per-id %)) fresh))
     :silenced fresh
     :already  (filterv #(contains? live %) coords)
     :refused  (vec (remove coordinator-id? ids))
     :until    (when (seq fresh) until)
     :ttl-ms   ttl}))

(defn restore-plan
  "What restoring at `now` does: every id of `agent-ids` (nil: none) and
   every entry whose :until has passed is lifted. Pure.
   -> {:mutes mutes' :restored [id] :recreate [AwaiterSnapshot]}"
  [agent-ids mutes now]
  (let [ids    (set (keep text agent-ids))
        lift?  (fn [[id mu]] (or (contains? ids id) (<= (long (or (:until mu) 0)) (long now))))
        lifted (sort-by key (filter lift? mutes))]
    {:mutes    (into {} (remove lift?) mutes)
     :restored (mapv key lifted)
     :recreate (vec (mapcat (comp :awaiters val) lifted))}))

(defn recreate-request
  "The registry create! request that brings cancelled awaiter `snap` back
   at `now`, or nil when its deadline has passed. Pure."
  [snap now]
  (let [dl (:deadline snap)]
    (when-not (and (integer? dl) (<= (long dl) (long now)))
      (cond-> {:owner (:owner snap) :subscription (:subscription snap)}
        (integer? dl) (assoc :deadline dl)
        (:prompt snap) (assoc :prompt (:prompt snap))))))

;;; Boundary

(defn mute-path
  "The mute file every process on the host shares: AGENT_SS_MUTE_PATH, else
   ~/.local/state/hive-agent/ss-mutes.edn. hive-agent.ss-monitor reads it."
  []
  (or (not-empty (System/getenv "AGENT_SS_MUTE_PATH"))
      (str (System/getProperty "user.home") "/.local/state/hive-agent/ss-mutes.edn")))

(defn file-mutes
  "The mutes port over the EDN file `path`: {:read (fn [] mutes) :write!
   (fn [mutes])}. An absent or unreadable file reads as no mutes; a write is
   a temp file moved over the old one, so a monitor never reads it torn."
  ([] (file-mutes (mute-path)))
  ([path]
   (let [f (io/file path)]
     {:read   (fn [] (or (try (let [v (edn/read-string (slurp f))] (when (map? v) v))
                              (catch Exception _ nil))
                         {}))
      :write! (fn [mutes]
                (io/make-parents f)
                (let [tmp (io/file (str path ".tmp"))]
                  (spit tmp (pr-str mutes))
                  (when-not (.renameTo tmp f) (spit f (pr-str mutes)))))})))

(defn host-awaiters
  "The awaiters port over the host's await registry
   (hive-mcp.await.registry, process registry), resolved softly; nil
   off-host."
  []
  (let [rr     (fn [s] (try (requiring-resolve s) (catch Throwable _ nil)))
        reg    (rr 'hive-mcp.await.registry/default-registry)
        lst    (rr 'hive-mcp.await.registry/awaiters)
        cancel (rr 'hive-mcp.await.registry/cancel!)
        create (rr 'hive-mcp.await.registry/create!)
        arm    (rr 'hive-mcp.await.registry/arm!)]
    (when (and reg lst cancel create)
      {:list    (fn [] (lst (reg)))
       :cancel! (fn [id] (cancel (reg) id))
       :create! (fn [req] (create (reg) req))
       :arm!    (fn [id run-id] (when arm (arm (reg) id run-id)))})))

(defn default-ports
  "The host ports: the shared mute file, the host await registry (nil
   off-host), the wall clock."
  []
  {:mutes (file-mutes) :awaiters (host-awaiters) :now-ms #(System/currentTimeMillis)})

(defonce ^:private lock (Object.))

(defn restore!
  "Lift the mutes of `agent-ids` (nil: none) and every expired one through
   `ports`, and re-create their cancelled awaiters. One awaiter that cannot
   come back is reported, never thrown."
  [{:keys [mutes awaiters now-ms]} agent-ids]
  (locking lock
    (let [now (long (now-ms))
          {mutes' :mutes :keys [restored recreate]} (restore-plan agent-ids ((:read mutes)) now)]
      (when (seq restored) ((:write! mutes) mutes'))
      {:restored restored
       :awaiters-restored
       (vec (for [snap recreate]
              (if-let [req (and awaiters (recreate-request snap now))]
                (try (let [a   ((:create! awaiters) req)
                           run (text (get-in snap [:owner :run-id]))]
                       (when (and (= :armed (:status snap)) run)
                         ((:arm! awaiters) (:id a) run))
                       {:was (:id snap) :now (str (:id a))})
                     (catch Throwable e {:was (:id snap) :error (or (ex-message e) (str e))}))
                {:was (:id snap) :error (if awaiters :deadline-passed :no-registry)})))})))

(defn silence!
  "Silence the wakers of `request`'s coordinator ids through `ports`: lift
   expired mutes first (`restore!`), then mute and cancel per
   `silence-plan`. Idempotent."
  [{:keys [mutes awaiters now-ms] :as ports} request]
  (restore! ports nil)
  (locking lock
    (let [now  (long (now-ms))
          plan (silence-plan request ((:read mutes)) (if awaiters (vec ((:list awaiters))) []) now)]
      (when (seq (:silenced plan)) ((:write! mutes) (:mutes plan)))
      (assoc (select-keys plan [:silenced :already :refused :until :ttl-ms])
             :awaiters-cancelled
             (filterv #(try ((:cancel! awaiters) %) true (catch Throwable _ false)) (:cancel plan))))))

(defonce ^:private timer
  (delay (Executors/newSingleThreadScheduledExecutor
          (reify ThreadFactory
            (newThread [_ r] (doto (Thread. ^Runnable r "ss-silence-restore") (.setDaemon true)))))))

(defn schedule-restore!
  "Run `(restore! ports nil)` after `delay-ms` on a daemon timer, so expired
   silences come back even when nobody calls. Returns nil."
  [ports delay-ms]
  (.schedule ^ScheduledExecutorService @timer
             ^Runnable (fn [] (try (restore! ports nil) (catch Throwable _ nil)))
             (long (max 0 delay-ms)) TimeUnit/MILLISECONDS)
  nil)

(m/=> coordinator-id? [:=> [:cat :any] :boolean])
(m/=> own-awaiter? [:=> [:cat :string :map] :boolean])
(m/=> muted? [:=> [:cat [:maybe :map] [:sequential :any] :int] :boolean])
(m/=> silence-plan [:=> [:cat SilenceRequest [:maybe :map] [:sequential :map] :int] :map])
(m/=> restore-plan [:=> [:cat [:maybe [:sequential :any]] [:maybe :map] :int] :map])
(m/=> recreate-request [:=> [:cat AwaiterSnapshot :int] [:maybe :map]])
(m/=> silence! [:=> [:cat :map SilenceRequest] SilenceResult])
(m/=> restore! [:=> [:cat :map [:maybe [:sequential :any]]] RestoreResult])
