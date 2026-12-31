;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.tools.process-tree-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.tools.process-tree :as process-tree])
  (:import [java.lang ProcessHandle]))

(defn- spawn ^Process [script]
  (.start (ProcessBuilder. ^java.util.List ["bash" "-c" script])))

(defn- pids [handles]
  (set (map #(.pid ^ProcessHandle %) handles)))

(defn- await-descendants
  "Poll until `proc` has at least `n` descendants, or 5 s pass."
  [proc n]
  (loop [tries 50]
    (let [hs (process-tree/descendant-handles proc)]
      (if (or (>= (count hs) n) (zero? tries))
        hs
        (do (Thread/sleep 100) (recur (dec tries)))))))

(deftest matches-jdk-descendants-across-nesting
  ;; The trailing `true` stops the inner bash from exec-ing into sleep, so
  ;; the sleep is a grandchild of `proc`.
  (let [proc (spawn "bash -c 'sleep 30; true' & wait")]
    (try
      (let [walked (await-descendants proc 2)
            parent-pid (fn [^ProcessHandle h] (some-> (.orElse (.parent h) nil) .pid))
            grandchildren (remove #(= (.pid proc) (parent-pid %)) walked)]
        (is (= 2 (count walked)) "the inner bash and its sleep")
        (is (= 1 (count grandchildren)) "the walk crosses one level of nesting")
        (is (= (pids (-> proc .toHandle .descendants .toList)) (pids walked))))
      (finally
        (run! #(.destroyForcibly ^ProcessHandle %) (-> proc .toHandle .descendants .toList))
        (.destroyForcibly proc)))))

(deftest exited-process-has-no-descendants
  (let [proc (spawn "true")]
    (.waitFor proc)
    (is (= [] (process-tree/descendant-handles proc)))))

(deftest a-child-older-than-its-parent-is-a-reused-pid
  (let [born-after? #'process-tree/born-after?
        t0 (java.time.Instant/parse "2026-10-20T15:00:00Z")
        t1 (.plusSeconds t0 1)]
    (is (born-after? t1 t0))
    (is (born-after? t0 t0) "same instant: clock granularity, keep it")
    (is (not (born-after? t0 t1)) "older than its parent: the PID was reused")
    (is (born-after? nil t0) "unknown start: keep, as ProcessHandle.descendants does")
    (is (born-after? t0 nil))))
