(ns hive-agent.loop.await-test
  "Bounded waits for asynchronous headless test observations."
  (:require [clojure.test :refer [is]]))

(defn await-until
  "Return the first truthy predicate result, or fail naming the awaited condition."
  [label pred]
  (let [deadline (+ (System/nanoTime) (* 5 1000000000))]
    (loop []
      (if-let [value (pred)]
        value
        (if (< (System/nanoTime) deadline)
          (do (Thread/sleep 20) (recur))
          (do (is false (str "Timed out awaiting " label)) nil))))))