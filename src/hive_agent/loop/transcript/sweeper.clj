;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.sweeper
  "Re-emitter for SplitTranscriptStore `:embedding-status :pending` watermark.

   Periodic background sweeper. Every tick:
     1. enumerate active transcript stores (via the hive-mcp registry),
     2. for each SplitTranscriptStore, query its Datalevin half for rows
        with `:transcript/embedding-status :pending` older than
        `(config/resolve-transcript-sweep-age-ms)` and with
        `:transcript/embedding-attempts < max-attempts`,
     3. re-dispatch `:transcript/embed-pending` so the embed+upsert fx retries.

   Cadence: `(config/resolve-transcript-sweep-interval-ms)` (default 60s).
   Age threshold: `(config/resolve-transcript-sweep-age-ms)` (default 30s).

   DIP: `:list-stores` and `:dispatch-fn` injectable via opts so tests
   can drive a sweep without standing up hive-events or hive-mcp."
  (:require [hive-agent.config :as config]
            [hive-agent.events.builders :as builders]
            [hive-agent.loop.transcript.datalevin-store :as dl]
            ;; Side-effect require: auto-registers transcript handlers + drains
            ;; on hive.events. Without this load the bounded event-queue would
            ;; accumulate pending-puts under sweep pressure (incident 20260508).
            [hive-agent.loop.transcript.handlers]
            [hive-agent.loop.transcript.split-store :as split]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent
            Executors
            ScheduledExecutorService
            ThreadFactory
            TimeUnit]))

;; =============================================================================
;; L1 Calculations — pure
;; =============================================================================

(defn- split-store?
  "Duck-type a SplitTranscriptStore: a record with `:structural` + `:index` slots.
   Avoids importing the concrete class so the sweeper stays decoupled."
  [store]
  (and (record? store)
       (contains? store :structural)
       (contains? store :index)))

(defn entry->embed-pending-event
  "Project a pending Datalevin entry into the `:transcript/embed-pending`
   event vector. Pure."
  [entry]
  (builders/transcript-embed-pending
    {:agent-id       (:transcript/agent-id       entry)
     :project-id     (:transcript/project-id     entry)
     :turn           (:transcript/turn           entry)
     :vec-storage-id (:transcript/vec-storage-id entry)
     :role           (:transcript/role           entry)
     :content        (:transcript/content        entry)}))

;; =============================================================================
;; L2 Boundary — DIP resolvers
;; =============================================================================

(defn- default-list-stores
  "Enumerate active transcript stores via the hive-mcp registry. Tries the
   public `store-registry-snapshot` helper first, then falls back to
   dereffing the (private) `store-registry` atom directly so the sweeper
   keeps working against older hive-mcp jars that predate the snapshot fn.
   Returns [] when hive-mcp is absent."
  []
  (try
    (or (when-let [snapshot (requiring-resolve
                              'hive-agent.loop.transcript.handlers/store-registry-snapshot)]
          (vec (snapshot)))
        (when-let [reg-var (requiring-resolve
                             'hive-agent.loop.transcript.handlers/store-registry)]
          (vec @@reg-var))
        [])
    (catch Throwable _ [])))

(defn- default-dispatch-fn
  "Resolve `hive.events/dispatch` lazily. Returns nil if hive-events is absent."
  []
  (try (requiring-resolve 'hive.events/dispatch)
       (catch Throwable _ nil)))

(defn- default-orphan-sweep!
  "Resolve `handlers/sweep-orphan-stores!` lazily (keeps the sweeper importable
   without forcing the handlers ns at compile time) and run one orphan-store
   reclamation pass. Returns the sweep summary, or nil when unavailable."
  [opts]
  (try
    (when-let [f (requiring-resolve
                   'hive-agent.loop.transcript.handlers/sweep-orphan-stores!)]
      (f opts))
    (catch Throwable t
      (log/debug "[transcript-sweeper] orphan sweep skipped" {:err (.getMessage t)})
      nil)))

(defn- default-retention-tick!
  "Resolve `reaper/retention-tick!` lazily and run one interval-gated
   retention pass over the on-disk store roots. Deletion stays off until an
   operator arms it (see `reaper/retention-tick!`); unarmed ticks only log
   the plan. Returns the sweep summary, or nil when unavailable."
  [opts]
  (try
    (when-let [f (requiring-resolve
                   'hive-agent.loop.transcript.reaper/retention-tick!)]
      (f opts))
    (catch Throwable t
      (log/debug "[transcript-sweeper] retention tick skipped" {:err (.getMessage t)})
      nil)))

(defn- pending-from-split
  "Fetch pending entries from the structural half of a SplitTranscriptStore.
   Tolerates non-Datalevin structural backends by catching the type-hinted
   `pending-entries` call's failure and returning []."
  [split-st {:keys [older-than-ms max-attempts] :as opts}]
  (try
    (let [structural (split/structural-store split-st)
          r          (dl/pending-entries structural opts)]
      (if (r/ok? r) (:ok r) []))
    (catch Throwable t
      (log/debug "[transcript-sweeper] pending-entries skipped"
                 {:err (.getMessage t)})
      [])))

;; =============================================================================
;; Sweep tick
;; =============================================================================

(def ^:const overflow-threshold
  "Per-store pending-row count above which the sweeper treats the queue as
   stuck (likely missing handler) and skips the dispatch round entirely.
   This is the OOM backstop — re-dispatching tens of thousands of events
   per tick to a no-op router builds heap pressure regardless of any
   per-batch :limit. Surfaces a loud ERROR log so on-call sees the stall."
  10000)

(defn sweep-once!
  "Run a single sweep pass. Returns a summary map.

   opts:
     :older-than-ms — overrides `(config/resolve-transcript-sweep-age-ms)`.
     :max-attempts  — skip rows whose `:transcript/embedding-attempts` >= this
                      (default 5).
     :list-stores   — DIP fn []->[[agent-id store] ...] (default: hive-mcp registry).
     :dispatch-fn   — DIP fn [event-vec]->any (default: `hive.events/dispatch`).
     :pending-fn    — DIP fn [split-store {:older-than-ms :max-attempts}] -> seq
                      of pending entries. Default delegates to `pending-from-split`
                      which calls `dl/pending-entries` on the structural half.
     :overflow-threshold — per-store count above which the sweeper skips
                           (default `overflow-threshold`). Set `nil` to disable.

   Returns: {:scanned int :re-emitted int :skipped int :stores int
             :overflowed int}.
   :overflowed counts stores that hit the safety cap and were skipped."
  [{:keys [older-than-ms max-attempts list-stores dispatch-fn pending-fn
           overflow-threshold]
    :or   {max-attempts       5
           overflow-threshold overflow-threshold}}]
  (let [age       (or older-than-ms (config/resolve-transcript-sweep-age-ms))
        list!     (or list-stores  default-list-stores)
        dispatch! (or dispatch-fn  (default-dispatch-fn))
        pending!  (or pending-fn   pending-from-split)
        stores    (list!)
        results   (atom {:scanned 0 :re-emitted 0 :skipped 0
                         :stores 0 :overflowed 0})]
    (doseq [[agent-id store] stores
            :when (split-store? store)]
      (swap! results update :stores inc)
      (let [entries (pending! store {:older-than-ms age
                                     :max-attempts  max-attempts})
            n       (count entries)]
        (if (and overflow-threshold (> n (long overflow-threshold)))
          (do
            (swap! results update :overflowed inc)
            (log/error "[transcript-sweeper] OVERFLOW — skipping dispatch round"
                       {:agent-id   agent-id
                        :pending    n
                        :threshold  overflow-threshold
                        :hint       "Likely a missing :transcript/embed-pending handler. Check `hive.events` registry, then ensure `hive-agent.events.core` is loaded in the host JVM."}))
          (doseq [entry entries]
            (swap! results update :scanned inc)
            (if dispatch!
              (try
                (dispatch! (entry->embed-pending-event entry))
                (swap! results update :re-emitted inc)
                (catch Throwable t
                  (swap! results update :skipped inc)
                  (log/warn "[transcript-sweeper] dispatch failed"
                            {:vec-storage-id (:transcript/vec-storage-id entry)
                             :err            (.getMessage t)})))
              (swap! results update :skipped inc))))))
    @results))

;; =============================================================================
;; Scheduler lifecycle
;; =============================================================================

(defonce ^:private sweeper-state (atom nil))

(defn- ^ScheduledExecutorService new-scheduler []
  (Executors/newSingleThreadScheduledExecutor
    (reify ThreadFactory
      (newThread [_ runnable]
        (doto (Thread. ^Runnable runnable "hive-agent-transcript-sweeper")
          (.setDaemon true))))))

(defn start!
  "Start the periodic sweeper. Idempotent: returns the existing handle if
   one is already running unless `:force?` is set.

   Each tick runs three passes: (1) re-emit `:transcript/embed-pending` for
   SplitTranscriptStore pending rows (`sweep-once!`), (2) reclaim orphaned
   transcript stores whose session-ended event was lost
   (`handlers/sweep-orphan-stores!`), and (3) an interval-gated retention
   pass over the on-disk store roots (`reaper/retention-tick!` — dry run
   unless armed via config). All are isolated so one failing never starves
   the others.

   opts:
     :interval-ms   — cadence (default `(config/resolve-transcript-sweep-interval-ms)`).
     :older-than-ms — pending age threshold (default
                      `(config/resolve-transcript-sweep-age-ms)`).
     :max-attempts  — skip rows whose attempts >= this (default 5).
     :force?        — replace existing sweeper if running (default false).
     :list-stores   :dispatch-fn — DIP injection (see `sweep-once!`).

   Returns: {:scheduler ^ScheduledExecutorService :interval-ms n :age-ms n
             :max-attempts n :started-at epoch-ms}."
  ([] (start! {}))
  ([{:keys [interval-ms older-than-ms max-attempts force?
            list-stores dispatch-fn]
     :or   {max-attempts 5
            force?       false}}]
   (if (and @sweeper-state (not force?))
     @sweeper-state
     (do
       (when-let [old @sweeper-state]
         (some-> ^ScheduledExecutorService (:scheduler old) .shutdownNow))
       (let [interval (long (or interval-ms
                                (config/resolve-transcript-sweep-interval-ms)))
             age      (long (or older-than-ms
                                (config/resolve-transcript-sweep-age-ms)))
             sched    (new-scheduler)
             tick     (fn []
                        (try
                          (sweep-once! {:older-than-ms age
                                        :max-attempts  max-attempts
                                        :list-stores   list-stores
                                        :dispatch-fn   dispatch-fn})
                          (catch Throwable t
                            (log/warn "[transcript-sweeper] tick error"
                                      {:err (.getMessage t)})))
                        (try
                          (default-orphan-sweep! {})
                          (catch Throwable t
                            (log/warn "[transcript-sweeper] orphan-tick error"
                                      {:err (.getMessage t)})))
                        (try
                          (default-retention-tick! {})
                          (catch Throwable t
                            (log/warn "[transcript-sweeper] retention-tick error"
                                      {:err (.getMessage t)}))))]
         (.scheduleAtFixedRate sched ^Runnable tick interval interval
                               TimeUnit/MILLISECONDS)
         (let [handle {:scheduler    sched
                       :interval-ms  interval
                       :age-ms       age
                       :max-attempts max-attempts
                       :started-at   (System/currentTimeMillis)}]
           (reset! sweeper-state handle)
           (log/info "[transcript-sweeper] started"
                     {:interval-ms interval :age-ms age :max-attempts max-attempts})
           handle))))))

(defn stop!
  "Stop the periodic sweeper if running. Idempotent — returns nil."
  []
  (when-let [{:keys [^ScheduledExecutorService scheduler]} @sweeper-state]
    (.shutdownNow scheduler)
    (reset! sweeper-state nil)
    (log/info "[transcript-sweeper] stopped")
    nil))

(defn status
  "Return the current sweeper handle map or nil when not running."
  []
  @sweeper-state)