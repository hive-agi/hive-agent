(ns hive-agent.test-support.wait-trifecta-test
  "Trifecta coverage for the load- and baseline-scaled wait ceiling. Mutants:
   the fixed ceiling this replaced, an unbounded stretch, a stretch that
   rounds down (so a box at 1.5x its cores is not stretched at all), and a
   ceiling that scales by load alone (the shipped defect: it cannot see
   namespace-load cold start, which a load average does not report)."
  (:require [hive-agent.test-support.wait :as wait]
            [hive-test.trifecta :as tri]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- ratio
  "LOAD / CORES with a nil or negative load read as 0."
  [load cores]
  (/ (double (if (and load (pos? load)) load 0)) (max 1 cores)))

(defn- unclamped
  "The unbounded mutant's rule: ceil the ratio, never clamp it."
  [load cores]
  (max 1 (long (Math/ceil (ratio load cores)))))

(defn- floored
  "The rounds-down mutant's rule: floor, then clamp."
  [load cores]
  (-> (Math/floor (ratio load cores)) long (max 1) (min wait/max-factor)))

(tri/deftrifecta scaled-wait-ceiling
  hive-agent.test-support.wait/scaled-wait-ms
  {:golden-path "test/golden/hive-agent/scaled-wait-ms.edn"
   :apply? true
   :cases {:idle          [15000 0.5 16]
           :at-capacity   [15000 16.0 16]
           :one-and-half  [15000 24.0 16]
           :loaded-85     [15000 85.0 16]
           :wedged-1000   [15000 1000.0 16]
           :unavailable   [15000 -1.0 8]
           :nil-load      [15000 nil 8]}
   :mutations
   [;; The original defect: a fixed ceiling whatever the load.
    ["fixed" (fn [base _load _cores] base)]
    ;; No clamp: a runaway load makes a wedged loop hang for hours.
    ["unbounded" (fn [base load cores] (* base (unclamped load cores)))]
    ;; Rounds down, so moderate oversubscription is ignored.
    ["floor" (fn [base load cores] (* base (floored load cores)))]]})

(tri/deftrifecta ceiling-from-baseline
  hive-agent.test-support.wait/ceiling-ms
  {:golden-path "test/golden/hive-agent/ceiling-ms.edn"
   :apply? true
   :cases {;; The shipped defect, as a case: idle host, but a cold run was
           ;; measured at 16 s. Load alone says 15 s; the baseline must win.
           :cold-run-seen-idle-host [15000 16000 0.2 22]
           ;; A warm box measures milliseconds, so the base still governs.
           :warm-run [15000 40 0.2 22]
           ;; No measurement yet: fall back to the base, never below it.
           :nothing-measured       [15000 nil 0.2 22]
           ;; Load worse than the baseline: the load stretch wins.
           :loaded-worse           [15000 40 88.0 22]
           ;; Degenerate baseline does not shrink the ceiling.
           :zero-baseline          [15000 0 0.2 22]
           ;; A wedged cold run (100 s): 3x would be 300 s, the hard cap
           ;; holds the ceiling at base * max-factor.
           :wedged-cold-run        [15000 100000 0.2 22]}
   :mutations
   [;; The shipped defect: load only, blind to the measured cold start.
    ["load-only" (fn [base _baseline load cores] (wait/scaled-wait-ms base load cores))]
    ;; Ignores the load: a loaded box waits only the baseline stretch.
    ["baseline-only" (fn [base baseline _load _cores] (wait/baseline-wait-ms base baseline))]
    ;; No headroom over the measured run, so it flakes at its own timing.
    ["no-headroom" (fn [base baseline load cores]
                     (max (wait/scaled-wait-ms base load cores) base (or baseline base)))]
    ;; No hard cap: a wedged cold run stretches every later wait without bound.
    ["uncapped" (fn [base baseline load cores]
                  (max (wait/scaled-wait-ms base load cores)
                       (wait/baseline-wait-ms base baseline)))]]})
