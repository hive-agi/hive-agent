(ns hive-agent.sixth-sense.fold-after-drain-test
  "A lifecycle exit folded into a completion a consumer ALREADY drained: a
   fold that changes the completion's :suspect must reach that consumer as
   an amending sense (fresh sequence number, detail :amends n); a fold that
   only adds turns and tool-calls appends nothing."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.state :as state]))

(defn- sensorium []
  (state/->sensorium {:clock (constantly 777) :project-fn (constantly nil)}))

(defn- completion [agent]
  {:agent-id agent :event-type :completed :project-id "hive-agent" :parent-id "coord"
   :shout-id (str agent "-done") :message "done, PR opened"})

(defn- exit
  ([agent] (exit agent nil))
  ([agent data]
   (cond-> {:agent-id agent :event-type :completed :project-id "global"
            :message "bb-ling exit — completed variant=completed turns=9 run=r"}
     data (assoc :data data))))

(defn- drain [s] (:senses (state/drain-for! s "c" nil nil nil)))

(defn- prime!
  "A consumer with NO stored cursor starts at the head, so a test that means
   to read the senses it is about to feed primes the cursor at 0 first
   (`ss drain from=oldest`), while the log is still empty."
  [s]
  (state/drain-for! s "c" 0 nil nil))

(deftest a-suspect-fold-after-drain-is-re-delivered
  (let [s (sensorium)]
    (prime! s)
    (is (some? (state/sense! s (completion "x"))))
    (let [[first-sense :as first-batch] (drain s)]
      (is (= 1 (count first-batch)))
      (is (nil? (get-in first-sense [:sense/detail :suspect]))))
    (testing "the exit folds into the drained completion and is announced"
      (let [amend (state/sense! s (exit "x" {:suspect :no-deliverable}))]
        (is (some? amend) "the amendment is stored and returned (listeners hear it)")
        (is (= 1 (get-in amend [:sense/detail :amends])))))
    (let [[sense :as batch] (drain s)]
      (is (= 1 (count batch)) "the next drain re-delivers what the fold added")
      (is (= :sense/completed (:sense/class sense)))
      (is (= :no-deliverable (get-in sense [:sense/detail :suspect])))
      (is (= 1 (get-in sense [:sense/detail :amends])))
      (is (= "r" (get-in sense [:sense/detail :run-id])))
      (is (= 9 (get-in sense [:sense/detail :turns])))
      (is (schema/valid-sense? sense)))
    (testing "the original keeps its sequence number and carries the fold too"
      (let [[[n orig] [m amend]] (:entries @(:log* s))]
        (is (= [1 2] [n m]))
        (is (= :no-deliverable (get-in orig [:sense/detail :suspect])))
        (is (not= (:sense/id orig) (:sense/id amend)))
        (is (not= (slog/run-key orig) (slog/run-key amend))
            "run-key tells the amendment apart from the original")))
    (is (= [] (drain s)) "delivered once")))

(deftest a-fold-of-turns-only-appends-nothing
  (let [s (sensorium)]
    (prime! s)
    (state/sense! s (completion "y"))
    (is (= 1 (count (drain s))))
    (is (nil? (state/sense! s (exit "y"))) "folded, nothing appended")
    (is (= [] (drain s)))
    (is (= 1 (count (:entries @(:log* s)))))
    (is (= 9 (get-in (second (first (:entries @(:log* s)))) [:sense/detail :turns])))))

(deftest a-second-emit-of-the-same-suspect-does-not-amend-twice
  (let [s (sensorium)]
    (prime! s)
    (state/sense! s (completion "z"))
    (drain s)
    (state/sense! s (exit "z" {:suspect :no-deliverable}))
    (state/sense! s (-> (exit "z" {:suspect :no-deliverable :turns 9})
                        (assoc :message "Completed turns=9 tool-calls=3")))
    (is (= 1 (count (drain s))))))
