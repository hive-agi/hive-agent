;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.llm-worker
  "The worker thread one window of an LLM call runs on, and the clock it is
   awaited with. hive-agent.loop.bb-provider decides what a window is for and
   what follows it; the policy (how long, how often) is
   hive-agent.llm.turn-deadline.

   A window is a map:
     :attempts    atom, provider attempts started, over all windows of the call
     :t0          nanoTime the call began
     :limit-ms    what all windows of the call may take together, or nil
     :last-error  atom, the Err of the window's last failed attempt
     :outcome     atom, set once: the answer the worker claimed (`claim!`), or
                  ::expired when the window ended without one
     :over-limit? atom, true once the window refused an attempt on :limit-ms
     :alive-at*   atom, nanoTime of the last sign of life"
  (:require [hive-dsl.result :as r])
  (:import [java.util.concurrent Callable ExecutionException ExecutorService
            Executors Future ThreadFactory TimeUnit TimeoutException]))

(defonce ^:private ^ExecutorService pool
  (Executors/newCachedThreadPool
   (reify ThreadFactory
     (newThread [_ r]
       (doto (Thread. ^Runnable r "hive-agent-llm-call")
         (.setDaemon true))))))

(defn elapsed-ms
  "Milliseconds since the nanoTime `t0`."
  [t0]
  (quot (- (System/nanoTime) (long t0)) 1000000))

(defn window
  "A fresh window of `call` ({:attempts :t0 :limit-ms}), begun now."
  [call]
  (assoc call
         :last-error  (atom nil)
         :outcome     (atom nil)
         :over-limit? (atom false)
         :alive-at*   (atom (System/nanoTime))))

(defn alive!
  "Note a sign of life of `window`: its deadline counts from now."
  [{:keys [alive-at*]}]
  (reset! alive-at* (System/nanoTime)))

(defn closed?
  "True when `window` may start no further attempt: it has its outcome already,
   or the call used up the limit its windows share. Attempts that stream and
   then break can reach that limit without ever falling silent."
  [{:keys [outcome over-limit? limit-ms t0]}]
  (or (some? @outcome)
      (boolean (and limit-ms (>= (elapsed-ms t0) limit-ms)
                    (reset! over-limit? true)))))

(defn claim!
  "Whether `result`, what an attempt of `window` ended with, still counts. An
   answer that counts becomes the window's outcome in the same step, so it can
   be told to others at once: the window can no longer expire and be replaced. A
   failed attempt leaves the window open."
  [{:keys [outcome]} result]
  (if (r/ok? result)
    (compare-and-set! outcome nil result)
    (nil? @outcome)))

(defn- await-answer!
  "What `fut` answers, or ::silent once `deadline-ms` have passed since the
   last sign of life."
  [^Future fut deadline-ms alive-at*]
  (loop []
    (let [left (- (* 1000000 (long deadline-ms)) (- (System/nanoTime) (long @alive-at*)))]
      (if (or (pos? left) (.isDone fut))
        (let [v (try (.get fut (max 0 left) TimeUnit/NANOSECONDS)
                     (catch TimeoutException _ ::waiting))]
          (if (= ::waiting v) (recur) v))
        ::silent))))

(defn run-within!
  "Run `work!` (0-arity, answering a Result) on a worker thread and wait for it
   at most `deadline-ms` past the last sign of life of `window`. Past that the
   answer the worker has claimed (`claim!`) is taken without waiting for the
   worker to finish. With none the window expires: the worker's thread is
   interrupted, it starts no further attempt, its late answer is dropped, and
   `on-expiry` answers the Result. An interrupt of the waiting thread (a
   coordinator abort) cancels the worker and is rethrown."
  [work! deadline-ms {:keys [outcome alive-at*]} on-expiry]
  (let [^Future fut (.submit pool ^Callable (bound-fn* work!))
        expire!     (fn [] (compare-and-set! outcome nil ::expired))]
    (try
      (let [answer (await-answer! fut deadline-ms alive-at*)]
        (cond
          (not= ::silent answer) answer
          (expire!)              (do (.cancel fut true) (on-expiry))
          :else                  @outcome))
      (catch InterruptedException ie
        (expire!)
        (.cancel fut true)
        (throw ie))
      (catch ExecutionException ee
        (throw (or (.getCause ee) ee))))))
