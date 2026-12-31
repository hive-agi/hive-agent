;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.reap
  "Pure, conservative selection of JVMs owned by a ling. No process is signalled here.")

(defn jvm? [{:keys [exe]}]
  (boolean
   (when (string? exe)
     (let [name (.getName (java.io.File. exe))
           suffix (subs name (min 4 (count name)))]
       (or (= name "java")
           (and (.startsWith name "java")
                (seq suffix)
                (every? #(<= (int \0) (int %) (int \9)) suffix)))))))

(defn- process-descendants [rows root]
  (loop [owned #{root}]
    (let [next (into owned (keep (fn [{:keys [pid ppid]}]
                                   (when (and (integer? pid) (contains? owned ppid)) pid))) rows)]
      (if (= next owned) owned (recur next)))))

(defn plan
  "Select live JVMs by a recorded child PID with matching birth instant, or
   by descent from that verified child. CWD alone never proves ownership;
   the birth instant is checked again at the signal boundary."
  [{:keys [child-pids session-pids started-at]} rows]
  (let [rows (filter #(and (map? %) (integer? (:pid %)) (pos? (:pid %))) rows)
        by-pid (into {} (map (juxt :pid identity)) rows)
        recorded (set (filter #(and (integer? %) (pos? %))
                              (concat child-pids session-pids)))
        roots (set (filter (fn [pid]
                             (and (some? (get started-at pid))
                                  (= (get started-at pid)
                                     (:started-at (get by-pid pid))))) recorded))
        owned (reduce (fn [acc pid] (into acc (process-descendants rows pid))) #{} roots)]
    (->> rows
         (keep (fn [{:keys [pid started-at] :as row}]
                 (when (and (contains? owned pid) (some? started-at) (jvm? row))
                   {:pid pid :started-at started-at :signal :term
                    :reason (if (contains? roots pid) :recorded-child :child-descendant)})))
         (sort-by :pid)
         vec)))
