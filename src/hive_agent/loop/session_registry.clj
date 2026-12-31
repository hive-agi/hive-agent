;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.session-registry
  "Bounded, self-reconciling registry of ling-id -> IAgenticLoop sessions.

   Replaces the unbounded `(atom {})` inside make-agentic-loop-backend.
   Backed by hive-dsl.bounded-atom (LRU cap + TTL age-out as the hard
   memory backstop) and a liveness-reconciliation sweep that drops
   sessions whose loop has reached a terminal state beyond a grace window.

   SOLID:
   - ISP : ISessionLookup (read port) split from ISessionRegistry (command).
   - DIP : terminal?-fn / abort-fn / release-fn injected; this ns has no dep
           on the agentic-loop concretion. The registry OWNS teardown of loops
           it evicts (abort! cancels the per-ling future; release closes the
           per-ling channels) because bounded-atom's :on-evict hands back only a
           COUNT, never the evicted loop — see swap-capturing-evicted!.
   - OCP : alternate backing stores implement the protocols without touching
           callers; an event-driven eager-deregister adapter can call the
           command port (deregister!) without modification here."
  (:require [hive-dsl.bounded-atom :as ba]))

(defprotocol ISessionLookup
  "Read port — lookups (touch LRU recency on find)."
  (find-session [_ ling-id]
    "The loop registered for ling-id, or nil. Touches LRU recency.")
  (session-count [_]
    "Number of live sessions currently held."))

(defprotocol ISessionRegistry
  "Command port — mutations + liveness reconciliation."
  (register! [_ ling-id loop]
    "Add or replace ling-id -> loop. Returns ling-id.")
  (deregister! [_ ling-id]
    "Remove ling-id (terminal/kill). Returns ling-id.")
  (reconcile! [_]
    "Drop sessions whose loop is terminal beyond the grace window.
     Returns {:reconciled n :remaining n}."))

(def ^:private default-max-entries 256)
(def ^:private default-grace-ms (* 5 60 1000))    ;; 5m terminal grace before sweep

;; =============================================================================
;; Eviction teardown — the registry OWNS abort!/release for evicted loops.
;; The backing bounded-atom is built with NO TTL and no effective cap, so it
;; never drops an entry on its own (its own eviction cannot ask whether a loop
;; is live). Age and capacity are this registry's policy instead, and both
;; reclaim TERMINAL loops only: a live loop is never evicted (an earlier bug report: the old 2 h TTL ended a working lead ling).
;; swap-capturing-evicted! still diffs the raw map around every mutation, so
;; a live loop removed by an explicit deregister! is torn down, never leaked.
;; =============================================================================

(defn- swap-capturing-evicted!
  "Apply a bounded-atom mutation (`ba/bput!` / `ba/bounded-swap!`) to the
   registry's batom, then abort!+release every loop whose key disappeared as a
   result.

   Conservative: only loops actually REMOVED from the map are torn down (they
   are orphaned/unreachable, so cancelling their future + closing their channels
   is correct), and only NON-terminal ones — terminal loops have finished
   futures. Each teardown is isolated in try/catch so one bad loop can't strand
   the rest. Returns the mutation's return value."
  [{:keys [batom terminal?-fn abort-fn release-fn]} swap-fn & args]
  (let [before @(:atom batom)
        ret    (apply swap-fn batom args)
        after  @(:atom batom)]
    (doseq [[ling-id entry] before
            :let  [loop (:data entry)]
            :when (and (not (contains? after ling-id))
                       (some? loop)
                       (not (terminal?-fn loop)))]
      (when abort-fn   (try (abort-fn loop)      (catch Throwable _ nil)))
      (when release-fn (try (release-fn ling-id) (catch Throwable _ nil))))
    ret))

(defn capacity-victims
  "Keys to drop so the entry map M fits MAX-ENTRIES: its least recently used
   TERMINAL entries (TERMINAL? over the entry's loop). A live entry is never a
   victim, so a map whose live entries alone exceed the cap stays over it.
   Pure given TERMINAL?."
  [m max-entries terminal?]
  (let [over (- (count m) max-entries)]
    (if (pos? over)
      (->> m
           (filter (fn [[_ entry]] (terminal? (:data entry))))
           (sort-by (fn [[_ entry]] (:last-accessed entry)))
           (take over)
           (mapv key))
      [])))

(defn- enforce-capacity!
  "Drop REG's capacity victims (terminal loops only). Returns the count dropped."
  [{:keys [batom terminal?-fn max-entries] :as reg}]
  (let [victims (capacity-victims @(:atom batom) max-entries terminal?-fn)]
    (doseq [k victims] (swap-capturing-evicted! reg ba/bounded-swap! dissoc k))
    (count victims)))

(defrecord BoundedSessionRegistry [batom terminal?-fn grace-ms abort-fn release-fn max-entries]
  ISessionLookup
  (find-session [_ ling-id]
    (ba/bget batom ling-id))
  (session-count [_]
    (ba/bcount batom))

  ISessionRegistry
  (register! [this ling-id loop]
    (swap-capturing-evicted! this ba/bput! ling-id loop)
    ;; Amortized liveness sweep: every spawn cleans up dead siblings, then
    ;; the cap is met from terminal loops only. Bounded by the map size.
    (reconcile! this)
    (enforce-capacity! this)
    ling-id)
  (deregister! [this ling-id]
    (swap-capturing-evicted! this ba/bounded-swap! dissoc ling-id)
    ling-id)
  (reconcile! [this]
    (let [now  (System/currentTimeMillis)
          snap @(:atom batom)
          dead (for [[k entry] snap
                     :let [loop (:data entry)]
                     :when (and (terminal?-fn loop)
                                (> (- now (:last-accessed entry)) grace-ms))]
                 k)]
      (doseq [k dead] (swap-capturing-evicted! this ba/bounded-swap! dissoc k))
      {:reconciled (count dead) :remaining (ba/bcount batom)})))

(defn make-session-registry
  "Construct a BoundedSessionRegistry.

   A live (non-terminal) loop is never evicted, by age or by capacity: only
   terminal loops are reclaimed, past :grace-ms (reconcile!) or to meet
   :max-entries (least recently used first). The cap is soft: live loops
   alone may exceed it.

   opts:
     :terminal?-fn  (fn [loop] -> bool)  REQUIRED — true when loop is terminal
                                          (done/errored/aborted).
     :abort-fn      (fn [loop] -> _)     teardown for a NON-terminal loop that
                                          is removed (explicit deregister!).
                                          nil = no abort.
     :release-fn    (fn [ling-id] -> _)  per-ling resource release for such a
                                          loop (close its channels). nil = skip.
     :max-entries   soft cap, terminal loops only (default 256)
     :ttl-ms        accepted and ignored: age alone never removes a session
     :grace-ms      terminal grace        (default 5m)
     :name          string name"
  [{:keys [terminal?-fn abort-fn release-fn max-entries grace-ms name]
    :or   {max-entries default-max-entries
           grace-ms    default-grace-ms
           name        "session-registry"}}]
  (assert (fn? terminal?-fn) "terminal?-fn is required")
  (let [batom (ba/bounded-atom {:max-entries     Integer/MAX_VALUE
                                :ttl-ms          nil
                                :eviction-policy :lru
                                :name            name})]
    (->BoundedSessionRegistry batom terminal?-fn grace-ms abort-fn release-fn max-entries)))
