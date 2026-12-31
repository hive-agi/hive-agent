(ns hive-agent.test-support.wait
  "Wait ceilings for tests that block on a background loop.

   A ceiling is not a speed assertion: a scripted loop that finishes in 50 ms
   on an idle box can need far longer when the machine runs at a load average
   several times its core count (measured 2026-09-26: load ~85 turned 15 s
   waits into spurious failures). `scaled-wait-ms` is the pure rule; `wait-ms`
   reads the host once through the JVM's OperatingSystemMXBean.

   The load average alone is not enough. The FIRST loop in a JVM also pays
   the one-per-JVM namespace load, agent registry auto-register and logging
   init, which no load number reflects: measured 2026-11-13, ~16 s of it at
   load ~35 on 22 cores, more than a 15 s base ceiling on its own and before
   the loop's first turn. So a ceiling also stretches by `baseline-ratio`
   times the slowest run the caller has actually observed (`ceiling-ms`).")

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:const max-factor
  "Upper bound on the load stretch, so a wedged loop still fails within minutes."
  8)

(def ^:const baseline-ratio
  "How many times the slowest observed run a ceiling stretches to. Three is
   enough to cover the jitter left once the run is warm, and small enough that
   a wedge still fails in tens of seconds rather than hours."
  3)

(defn scaled-wait-ms
  "BASE-MS stretched by how oversubscribed the host is: the ratio LOAD / CORES,
   rounded up, clamped to [1, max-factor]. A negative or nil LOAD (the JVM
   reports -1 where the load average is unavailable) means no stretch."
  [base-ms load cores]
  (let [cores  (max 1 (or cores 1))
        load   (if (and load (pos? load)) load 0)
        factor (-> (Math/ceil (/ (double load) cores)) long (max 1) (min max-factor))]
    (* base-ms factor)))

(defn baseline-wait-ms
  "BASE-MS floored: BASE-MS or BASELINE-MS given `baseline-ratio` headroom,
   whichever is larger. A nil or non-positive BASELINE-MS (nothing measured
   yet) leaves BASE-MS alone."
  [base-ms baseline-ms]
  (if (and baseline-ms (pos? baseline-ms))
    (max base-ms (* baseline-ratio baseline-ms))
    base-ms))

(defn hard-cap-ms
  "The most any ceiling derived from BASE-MS may reach: BASE-MS times
   `max-factor` (2 minutes on a 15 s base). Neither the load stretch nor the
   measured baseline may pass it."
  [base-ms]
  (* base-ms max-factor))

(defn ceiling-ms
  "A ceiling for BASE-MS that stretches by whichever is worse: this host's
   load average, or the slowest run BASELINE-MS the caller measured. Never
   below BASE-MS and never above `hard-cap-ms`, so a wedged loop still fails
   in bounded time. Use the slowest observed run, INCLUDING a cold one — the
   cold run is exactly the cost a load average cannot see."
  [base-ms baseline-ms load cores]
  (min (hard-cap-ms base-ms)
       (max (scaled-wait-ms base-ms load cores)
            (baseline-wait-ms base-ms baseline-ms))))

(defn await-shout
  "The first element of the SHOUTS atom (a vector a loop's shout port appends
   to) matching PRED, waiting up to 5 s for one to be added; nil when none
   came. Woken by a watch on the atom, so it never sleeps past the shout."
  [shouts pred]
  (let [hit (promise)
        k   (gensym "await-shout")]
    (add-watch shouts k (fn [_ _ _ v] (when-let [s (some #(when (pred %) %) v)] (deliver hit s))))
    (try
      (or (some #(when (pred %) %) @shouts) (deref hit 5000 nil))
      (finally (remove-watch shouts k)))))

(defn wait-ms
  "BASE-MS scaled for this host's current load."
  [base-ms]
  (let [os (java.lang.management.ManagementFactory/getOperatingSystemMXBean)]
    (scaled-wait-ms base-ms (.getSystemLoadAverage os) (.getAvailableProcessors os))))
