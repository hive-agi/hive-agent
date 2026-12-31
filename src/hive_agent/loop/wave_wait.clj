;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.wave-wait
  "Which lings wait in `ling-wave collect` on a child wave right now, and
   whether that wave's members still progress.

   A ling blocked in a collect completes no turn, so the bb-ling stall
   watchdog would shout :blocked after its window (300 s). That is not a
   stuck run while the wave's members move: a turn counted, a member
   finished. Same shape as hive-agent.loop.heavy-wait:

     - the collect (hive-agent.swarm.ling-wave) `mark!`s the waiting ling,
       feeds `observe!` the member snapshot as it polls, `clear!`s on exit;
     - the watchdog asks `waiting`. An entry whose members progressed within
       the stall window is `progressing?`: reported to the `reporter` (the
       pulse shows :waiting-on-wave) and never shouted blocked. An entry whose
       members are all quiet is a stuck run still: its :blocked shout names
       the wave.

   Stratum: no dependency on the loop, the wave or the sensorium; the
   registry is one atom."
  (:require [hive-spi.time.ports :as time]))

(defonce ^:private registry* (atom {}))

(defn progressed?
  "Did the wave move between two member snapshots ({member-id {:turns n
   :done? bool}})? True on the first snapshot (`prev` nil), a new member, a
   member with more turns, or one that finished since. Pure."
  [prev snapshot]
  (or (nil? prev)
      (boolean
       (some (fn [[id {:keys [turns done?]}]]
               (let [old (get prev id)]
                 (or (nil? old)
                     (and (number? turns) (> (long turns) (long (or (:turns old) -1))))
                     (and done? (not (:done? old))))))
             snapshot))))

(defn progressing?
  "Is `entry` (see `waiting`) a wave wait whose members moved within the last
   `window-ms`? Pure."
  [entry window-ms]
  (boolean (and entry (< (long (:idle-ms entry 0)) (long window-ms)))))

(defn mark!
  "Record that `agent` waits in a collect on `wave-id`; progress starts now.
   Returns nil."
  [agent wave-id]
  (when (string? agent)
    (let [t (time/now-millis)]
      (swap! registry* assoc agent {:agent agent :wave-id wave-id :since t
                                    :progress-at t :snapshot nil})))
  nil)

(defn observe!
  "Feed `agent`'s wait the wave's member `snapshot`; stamps progress when the
   snapshot `progressed?`. Returns nil."
  [agent snapshot]
  (swap! registry*
         (fn [m]
           (if-let [e (get m agent)]
             (assoc m agent
                    (cond-> (assoc e :snapshot snapshot)
                      (progressed? (:snapshot e) snapshot) (assoc :progress-at (time/now-millis))))
             m)))
  nil)

(defn clear!
  "Forget `agent`'s wave wait. Returns nil."
  [agent]
  (swap! registry* dissoc agent)
  nil)

(defn registry [] @registry*)

(defn waiting
  "`agent`'s wave wait {:agent :wave-id :since :progress-at :idle-ms
   :members} or nil. :idle-ms is the time since the members last progressed."
  [agent]
  (when-let [e (and (string? agent) (get @registry* agent))]
    (-> e
        (assoc :idle-ms (max 0 (- (time/now-millis) (:progress-at e)))
               :members (count (:snapshot e)))
        (dissoc :snapshot))))

(defonce ^:private reporter* (atom nil))

(defn set-reporter!
  "`f` is called (f agent entry) when the watchdog finds `agent` waiting on a
   progressing wave."
  [f]
  (reset! reporter* f))

(defn report!
  "Tell the reporter, if any, that `agent` waits on wave `entry`. Never
   throws. Returns nil."
  [agent entry]
  (when-let [f @reporter*]
    (try (f agent entry) (catch Throwable _reporter-failed nil)))
  nil)
