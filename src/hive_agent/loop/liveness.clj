(ns hive-agent.loop.liveness
  "Whether a loop's run thread is still executing, as distinct from whether
   its run has ended.

   An abort ends a run at once: the result is delivered, the exit is shouted,
   the single-loop claim (hive-agent.loop.run-guard) is released. The thread
   that drives the run is only interrupted, so it can still be inside a tool
   call or a provider request, and it stops at its next turn boundary. Until
   it has, the ling is :aborting, not gone: a kill keeps it registered so a
   retried kill or interrupt still finds it, and the registry sweep does not
   evict it.

   A kill also reaches both loops that can hold a ling id: the one in the
   backend's own session registry and the process-wide live claim, since a
   ling spawned through one backend instance (a wave, the single-ling door)
   can run behind a registry that does not see it."
  (:require [hive-contracts.agent.ports :as agentic]
            [taoensso.timbre :as log]))

(defn still-running?
  "True when LOOP's run thread has not returned: its cost map carries
   :thread-live? true (the bb loop does). A loop that does not report it is
   taken as exited. Never throws."
  [loop]
  (boolean (and (some? loop)
                (try (:thread-live? (agentic/cost loop))
                     (catch Exception cost-unavailable
                       (log/debug cost-unavailable "[liveness] cost failed; taking the loop as exited")
                       false)))))

(defn kill-targets
  "The distinct loops a kill of one ling must end: REGISTERED (this backend's
   session registry) and LIVE (the run-guard claim), by identity. Pure."
  [registered live]
  (cond
    (and registered live (not (identical? registered live))) [registered live]
    registered [registered]
    live       [live]
    :else      []))

(defn kill-answer
  "The answer of a kill of LING-ID that ended the loops whose abort answers
   are RESULTS. RUNNING is a loop whose thread has not returned yet, or nil:
   then the kill is not done (:killed? false, :state :aborting), so the host
   keeps the ling registered and a retried kill can finish it. Pure."
  [ling-id results running]
  (if running
    {:killed? false :id ling-id :state :aborting :reason :aborting
     :message (str "abort requested; " ling-id " is finishing its current turn and"
                   " stays registered until its loop exits; kill again to retry")}
    {:killed? (every? #(:aborted? % true) results) :id ling-id}))

(def default-exit-grace-ms
  "How long a kill waits for an aborted loop's thread to return before it
   answers :aborting. An interrupted provider call returns well inside it; a
   tool call that ignores interrupts may not."
  2000)

(defn end-ling!
  "End every loop of one ling: REGISTERED and LIVE (see kill-targets), each
   through END! (fn [loop] abort-answer), then wait up to GRACE-MS for their
   threads to return. Returns {:targets [..] :results [..] :running loop-or-nil},
   :running naming a loop still finishing its turn."
  ([registered live end!] (end-ling! registered live end! default-exit-grace-ms))
  ([registered live end! grace-ms]
   (let [targets  (kill-targets registered live)
         results  (mapv end! targets)
         deadline (+ (System/currentTimeMillis) (long grace-ms))
         running  (loop []
                    (let [r (first (filter still-running? targets))]
                      (if (and r (< (System/currentTimeMillis) deadline))
                        (do (Thread/sleep 50) (recur))
                        r)))]
     {:targets targets :results results :running running})))

(def default-exit-wait-ms
  "How long a run's completion monitor waits for the run thread to return
   before it leaves the ling registered for a retried kill or the sweep."
  600000)

(defn await-exit!
  "Block until LP's run thread has returned or MAX-MS passed. True when it
   returned (or LP never reported a live thread)."
  [lp max-ms]
  (let [deadline (+ (System/currentTimeMillis) (long max-ms))]
    (loop []
      (cond
        (not (still-running? lp))                  true
        (>= (System/currentTimeMillis) deadline)   false
        :else (do (Thread/sleep 50) (recur))))))
