;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.spawn-budget
  "Opt-in host capacity gate. No measurement occurs when disabled."
  (:require [hive-agent.swarm.reap-effect :as effect]
            [hive-agent.swarm.reap :as reap]))

(defn decision
  "Pure refusal decision. All thresholds are optional; disabled is the default."
  [{:keys [enabled? min-free-mb max-test-jvms]} {:keys [free-mb test-jvms]}]
  (when (true? enabled?)
    (cond
      (and (number? min-free-mb) (pos? min-free-mb)
           (or (nil? free-mb) (< free-mb min-free-mb)))
      {:reason :low-free-memory :free-mb free-mb :floor-mb min-free-mb}

      (and (integer? max-test-jvms) (pos? max-test-jvms)
           (or (nil? test-jvms) (>= test-jvms max-test-jvms)))
      {:reason :test-jvm-cap :test-jvms test-jvms :cap max-test-jvms})))

(defn test-jvm? [{:keys [argv] :as row}]
  (and (reap/jvm? row)
       (or (some #{"kaocha.runner"} argv)
           (and (some #{"clojure.main"} argv)
                (some #{"-M:test" "-A:test" "-X:test" ":test"} argv)))))

(defn measurements []
  (let [os (java.lang.management.ManagementFactory/getOperatingSystemMXBean)
        free (when (instance? com.sun.management.OperatingSystemMXBean os)
               (.getFreeMemorySize ^com.sun.management.OperatingSystemMXBean os))]
    {:free-mb (when free (quot free 1048576))
     :test-jvms (count (filter test-jvm? (effect/process-table)))}))

(defn check!
  "Check configured thresholds before a spawn; throws with a structured reason.
   opts and measure-fn are ports for tests. Disabled skips measure-fn entirely."
  ([opts] (check! opts measurements))
  ([opts measure-fn]
   (when (true? (:enabled? opts))
     (when-let [refusal (decision opts (measure-fn))]
       (throw (ex-info "Ling spawn capacity budget exceeded" refusal))))))
