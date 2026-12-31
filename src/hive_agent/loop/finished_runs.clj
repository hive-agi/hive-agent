;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.finished-runs
  "The last finished run of each agent id, process-wide.

   A ling whose run has ended is not restarted by a message: a dispatch
   (an `ss reply` nudge, `agent dispatch`) to it is refused with the run it
   finished, the coordinator that spawned it and the `agent spawn resume`
   path. The record is process-wide for the same reason as
   hive-agent.loop.run-guard: a ling spawned through one backend instance can
   be dispatched through another, whose session registries do not see each
   other.

   A record lives until the agent id is spawned again by the same parent
   (`forget!`) or a new run of it begins (`begin-run!`), so the refusal
   still holds after the session registry has dropped the ended loop.

   A record belongs to one run: `begin-run!` gives the loop that starts it a
   run token, `record-run!` stores the token of the loop that ended as
   :loop-run (and drops the late record of a run another has since
   replaced), and `lookup-run` answers a loop only the record of its own
   run, so a loop recycled into a new run never reads the record its
   predecessor left."
  (:require [clojure.string :as str]))

(defonce ^:private runs
  ;; agent-id -> {:run-id :parent-id :cwd :termination :loop-run}
  (atom {}))

(defonce ^:private current-runs
  ;; agent-id -> run token of the run begun last.
  (atom {}))

(defonce ^:private owners
  ;; agent-id -> parent-id of the coordinator that spawned it. Saved at spawn,
  ;; because the dispatch paths of the host carry no parent.
  (atom {}))

(defn own!
  "Record PARENT-ID as the coordinator that spawned AGENT-ID; a nil parent
   clears it. Returns nil."
  [agent-id parent-id]
  (when agent-id
    (if (some? parent-id)
      (swap! owners assoc agent-id (str parent-id))
      (swap! owners dissoc agent-id)))
  nil)

(defn owner
  "The coordinator recorded as AGENT-ID's spawner, else nil."
  [agent-id]
  (get @owners agent-id))

(defn record!
  "Record that AGENT-ID finished the run FINISHED describes. A record with no
   :parent-id keeps the spawner (`own!`) or the parent of the record it
   replaces, so a run that ended after a parentless dispatch still names
   its owner. It gets the time as :ended-at (epoch ms) unless it has one, so a
   reader can tell it from a later end. A nil id is never recorded. Returns nil."
  [agent-id finished]
  (when agent-id
    (let [now (System/currentTimeMillis)]
      (swap! runs (fn [m]
                    (let [parent (or (:parent-id finished)
                                     (get @owners agent-id)
                                     (get-in m [agent-id :parent-id]))]
                      (assoc m agent-id (cond-> (merge {:ended-at now} finished)
                                          parent (assoc :parent-id parent))))))))
  nil)

(defn lookup
  "The finished run recorded for AGENT-ID, else nil."
  [agent-id]
  (get @runs agent-id))

(defn all
  "{agent-id finished run}: every record held now."
  []
  @runs)

(defn parent-links
  "{agent-id parent-id} of every ling whose spawner is known here, a killed one
   included: the host swarm registry forgets those. The spawner (`own!`) wins
   over the parent a finished run names. In memory, so empty after a restart."
  []
  (into {} (keep (fn [[id parent]] (when (and id parent) [(str id) (str parent)])))
        (merge (update-vals @runs :parent-id) @owners)))

(defn forget!
  "Drop the record of AGENT-ID: it is being run again. Returns nil."
  [agent-id]
  (swap! runs dissoc agent-id)
  nil)

(defonce ^:private loop-runs
  ;; loop -> run token. Weak keys: a token never keeps an ended loop alive.
  (java.util.Collections/synchronizedMap (java.util.WeakHashMap.)))

(defonce ^:private run-count (atom 0))

(defn- new-token
  "A run token that no other run has. It starts with the number of the run, so
   the current tokens say which run began later, also after a refused start put
   an older token back."
  []
  (str (swap! run-count inc) "/" (random-uuid)))

(defn- run-number
  "The number of the run TOKEN names; 0 for none, or for a token without one."
  [token]
  (or (when-let [end (some-> token (str/index-of "/"))]
        (parse-long (subs token 0 end)))
      0))

(defn begin-run!
  "LOOP begins a new run of AGENT-ID: drop the record the previous run left
   and give LOOP a fresh run token, now AGENT-ID's current run. Returns the
   token."
  [agent-id loop]
  (let [token (new-token)]
    (forget! agent-id)
    (when agent-id (swap! current-runs assoc agent-id token))
    (when (some? loop) (.put ^java.util.Map loop-runs loop token))
    token))

(defn run-of
  "The run token `begin-run!` last gave LOOP, else nil."
  [loop]
  (when (some? loop) (.get ^java.util.Map loop-runs loop)))

(defn current-run
  "The run token of AGENT-ID's current run (the run begun last), else nil."
  [agent-id]
  (get @current-runs agent-id))

(defn begun-after
  "The agent ids whose current run began after AGENT-ID's, the latest last."
  [agent-id]
  (let [current @current-runs
        number  (comp run-number current)]
    (->> (keys current)
         (filter #(< (number agent-id) (number %)))
         (sort-by number)
         vec)))

(defn lookup-token
  "The finished run recorded for AGENT-ID when it is the end of the run
   TOKEN names: the record's :loop-run is TOKEN, or it carries none (a
   record is dropped when a run begins, so one with no token was written
   after TOKEN's run began). nil for a nil TOKEN or no such record."
  [agent-id token]
  (when (some? token)
    (let [rec (lookup agent-id)]
      (when (and rec (contains? #{nil token} (:loop-run rec)))
        rec))))

(defonce ^:private run-locks
  ;; agent-id -> the monitor that serialises the starts and the recorded
  ;; ends of AGENT-ID's runs (`with-run-lock`).
  ;; A ReentrantLock, present only while a thread holds or waits for it: the
  ;; outermost holder to leave removes it (`release-run-lock!`), and a kill
  ;; drops it (`drop-run-lock!`), so no entry outlives the runs of its id.
  (java.util.concurrent.ConcurrentHashMap.))

(def ^:private no-id-lock
  ;; The monitor of the runs of a nil agent id.
  (java.util.concurrent.locks.ReentrantLock.))

(defn- run-lock
  "The monitor `with-run-lock` holds for AGENT-ID."
  [agent-id]
  (if (nil? agent-id)
    no-id-lock
    (.computeIfAbsent ^java.util.concurrent.ConcurrentHashMap run-locks agent-id
                      (reify java.util.function.Function
                        (apply [_ _] (java.util.concurrent.locks.ReentrantLock.))))))

(defn- acquire-run-lock!
  "Lock AGENT-ID's run lock and return it. A lock that was removed from
   `run-locks` between being read and being locked is no longer AGENT-ID's:
   it is unlocked and the current one is taken instead, so two threads never
   hold two different locks of one agent id."
  [agent-id]
  (clojure.core/loop []
    (let [^java.util.concurrent.locks.ReentrantLock l (run-lock agent-id)]
      (.lock l)
      (if (or (nil? agent-id)
              (identical? l (.get ^java.util.concurrent.ConcurrentHashMap run-locks agent-id)))
        l
        (do (.unlock l) (recur))))))

(defn- drop-idle-lock!
  "Remove L, AGENT-ID's run lock, from `run-locks` when no thread holds or
   waits for it."
  [agent-id ^java.util.concurrent.locks.ReentrantLock l]
  (when (some? agent-id)
    (.computeIfPresent ^java.util.concurrent.ConcurrentHashMap run-locks agent-id
                       (reify java.util.function.BiFunction
                         (apply [_ _ cur]
                           (if (and (identical? cur l)
                                    (not (.isLocked l))
                                    (not (.hasQueuedThreads l)))
                             nil
                             cur))))))

(defn- release-run-lock!
  "Unlock L, AGENT-ID's run lock. The outermost holder also removes it from
   `run-locks` when no other thread waits for it (`drop-idle-lock!`), so a
   reentrant hold keeps it."
  [agent-id ^java.util.concurrent.locks.ReentrantLock l]
  (let [outermost? (= 1 (.getHoldCount l))]
    (.unlock l)
    (when outermost? (drop-idle-lock! agent-id l))))

(defn drop-run-lock!
  "Remove AGENT-ID's run lock entry when no thread holds or waits for it:
   the ling was killed or removed. A lock in use is left alone. Returns nil."
  [agent-id]
  (when-let [l (when (some? agent-id)
                 (.get ^java.util.concurrent.ConcurrentHashMap run-locks agent-id))]
    (drop-idle-lock! agent-id l))
  nil)

(defn run-lock-entry?
  "True when `run-locks` holds an entry for AGENT-ID."
  [agent-id]
  (and (some? agent-id)
       (.containsKey ^java.util.concurrent.ConcurrentHashMap run-locks agent-id)))

(defn with-run-lock
  "Call (F) holding AGENT-ID's run lock, process-wide, and return its value.
   One start of a run of AGENT-ID is decided at a time (`start-run!`), and a
   run's end is recorded (`record-run!`) only between two such decisions.
   The lock is reentrant, so F may itself call `start-run!`."
  [agent-id f]
  (let [l (acquire-run-lock! agent-id)]
    (try
      (f)
      (finally
        (release-run-lock! agent-id l)))))

(defn start-run!
  "Begin a new run of AGENT-ID for LOOP (`begin-run!`) and start it with
   (START-FN), under AGENT-ID's run lock. Returns START-FN's answer.

   When START-FN throws (the start was refused, e.g. by run-guard because
   another loop's run of AGENT-ID is live), no run began: AGENT-ID's
   current run token and the record `begin-run!` dropped are put back as
   they were, and the exception is rethrown. LOOP keeps the token it was
   given, which is no run's current one, so nothing LOOP ends with is ever
   recorded. A refused start therefore never turns the live run's end into
   a late one, nor drops or rewrites the record it is judged by."
  [agent-id loop start-fn]
  (with-run-lock agent-id
    (fn []
      (let [prior-record  (lookup agent-id)
            prior-current (get @current-runs agent-id)
            token         (begin-run! agent-id loop)]
        (try
          (start-fn)
          (catch Throwable t
            (when agent-id
              (swap! current-runs
                     (fn [m]
                       (cond
                         (not= token (get m agent-id)) m
                         (some? prior-current)        (assoc m agent-id prior-current)
                         :else                        (dissoc m agent-id))))
              (when prior-record
                (swap! runs (fn [m] (if (contains? m agent-id) m (assoc m agent-id prior-record))))))
            (throw t)))))))

(defn record-run!
  "`record!` FINISHED as the run LOOP ended: it carries LOOP's run token as
   :loop-run. The late end of a run that is no longer AGENT-ID's current
   one (another run was begun since) is not recorded: it would overwrite
   the record of the run that replaced it. Waits for a start of AGENT-ID
   that is being decided (`start-run!`), so the end is judged against the
   token in force once that start succeeded or was rolled back. Returns
   nil."
  [agent-id loop finished]
  (with-run-lock agent-id
    (fn []
      (let [token (run-of loop)]
        (if (nil? token)
          (record! agent-id finished)
          (when (= token (get @current-runs agent-id))
            (record! agent-id (assoc finished :loop-run token))))))))

(defn lookup-run
  "The finished run recorded for AGENT-ID when it is LOOP's own run: the
   record's :loop-run is LOOP's run token. A record another run left is not
   LOOP's and answers nil. For a LOOP with no token (no run of it was begun
   in this process) this is `lookup`."
  [agent-id loop]
  (let [rec   (lookup agent-id)
        token (run-of loop)]
    (when (or (nil? token) (= token (:loop-run rec)))
      rec)))

(defn reset-all!
  "Forget every record, owner, run token and idle run lock. Tests only."
  []
  (reset! owners {})
  (reset! runs {})
  (reset! current-runs {})
  (.clear ^java.util.Map loop-runs)
  (doseq [id (vec (.keySet ^java.util.concurrent.ConcurrentHashMap run-locks))]
    (drop-run-lock! id)))
