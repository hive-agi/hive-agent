;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.flow.worker
  "The bounded worker one flow subscriber runs on: one daemon thread, at most
   CAP deliveries waiting for it, and a delivery that finds the queue full
   counted instead of blocking the loop thread that emitted it."
  (:import (java.util.concurrent ArrayBlockingQueue ExecutorService
                                 RejectedExecutionHandler ThreadFactory
                                 ThreadPoolExecutor TimeUnit)))

(defn executor
  "One bounded single-thread executor for subscriber KEY: at most CAP events
   wait for it, and a delivery that finds the queue full is counted in DROPS
   instead of blocking the loop thread that emitted it."
  [key drops cap]
  (ThreadPoolExecutor.
   1 1 0 TimeUnit/MILLISECONDS
   (ArrayBlockingQueue. (int cap))
   (reify ThreadFactory
     (newThread [_ r]
       (doto (Thread. ^Runnable r (str "flow-sub-" key)) (.setDaemon true))))
   (reify RejectedExecutionHandler
     (rejectedExecution [_ _ _] (swap! drops inc)))))

(defn stop!
  "Stop SUB's worker (its queued deliveries are abandoned). Never throws."
  [sub]
  (when-let [^ExecutorService e (:exec sub)]
    (try (.shutdownNow e) (catch Throwable _already-stopped nil)))
  nil)
