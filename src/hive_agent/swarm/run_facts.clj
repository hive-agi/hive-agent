;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.run-facts
  "Run-scoped ownership facts. Only explicitly observed process handles are recorded.")

(defonce ^:private facts* (atom {}))

(defn record-child!
  "Register an observed JVM PID and its process birth instant. A PID alone
   cannot safely identify a process after it exits and is recycled."
  [run-id pid started-at]
  (when (and (string? run-id) (seq run-id) (integer? pid) (pos? pid)
             (instance? java.time.Instant started-at)
             (not= pid (.pid (java.lang.ProcessHandle/current))))
    (swap! facts* (fn [facts]
                    (-> facts
                        (update-in [run-id :child-pids] (fnil conj #{}) pid)
                        (assoc-in [run-id :started-at pid] started-at))))
    pid))

(defn facts [run-id]
  (get @facts* run-id))

(defonce ^:private agent-runs* (atom {}))

(defn register-run!
  "Associate an agent with its observed run. A later run under the same id
   replaces the old association; no worktree path grants ownership."
  [agent-id run-id]
  (when (and (string? agent-id) (seq agent-id)
             (string? run-id) (seq run-id))
    (swap! agent-runs* assoc agent-id run-id)
    run-id))

(defn run-for-agent
  "The registered run id for an agent, or nil."
  [agent-id]
  (get @agent-runs* agent-id))

(defn release-run!
  "Remove only the matching run's agent association, preserving replacements."
  [run-id]
  (swap! agent-runs* (fn [m] (into {} (remove (fn [[_ id]] (= id run-id))) m)))
  nil)

(defn take-facts!
  "Atomically consume this run's facts, so an exit or kill cannot reap twice."
  [run-id]
  (let [[before _] (swap-vals! facts* dissoc run-id)]
    (get before run-id)))
