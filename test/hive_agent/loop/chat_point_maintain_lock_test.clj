(ns hive-agent.loop.chat-point-maintain-lock-test
  "A maintenance pass over a store with many prunable runs and a slow disk
   must not hold the store lock across the pass. 2026-12-14: the pass held it
   inside retract-runs! while a datahike transact sat in fsync, and 14 lings
   parked in append-messages! until the LLM-call deadline fired.

   The slow disk is injected through the store's :transact-fn and :stats-fn
   opts; raw writes go through the test-support store stub."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.datahike :as cpd]
            [hive-agent.test-support.mem-store :as ms])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private day (* 24 60 60 1000))

(defn- tmp-dir []
  (str (Files/createTempDirectory "cp-maintain-lock" (into-array FileAttribute []))))

(defn- run-id [i] (format "r%03d" i))

(defn- seed-old-runs!
  "N runs idle for 30 days, each with one message."
  [store n]
  (dotimes [i n]
    (cp/put-run! store {:run/id (run-id i)})
    (cp/append-messages! store (run-id i) (cp/stamp 0 1 [{:role "user" :content "x"}]))
    (ms/transact! (:conn store)
                  [{:chat.run/id (run-id i)
                    :chat.run/updated-at (- (System/currentTimeMillis) (* 30 day))}])))

(defn- slow-transact
  "A transact-fn that takes SLEEP-MS per call, counting calls and
   delivering FIRST on the first."
  [sleep-ms calls first]
  (fn [conn tx]
    (when (= 1 (swap! calls inc)) (deliver first true))
    (Thread/sleep (long sleep-ms))
    (ms/transact! conn tx)))

(deftest an-append-completes-within-budget-during-a-slow-prune
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir    (tmp-dir)
          store  (cpd/open-store {:dir dir :retention-days 14})
          _      (seed-old-runs! store 60)
          _      (cp/put-run! store {:run/id "live"})
          calls  (atom 0)
          first* (promise)
          opts   {:transact-fn (slow-transact 300 calls first*)
                  :stats-fn    (fn [_] (Thread/sleep 300) {:gb 0.001 :files 1})
                  :tx-batch 5 :gc-enabled? false :gc-min-age-ms 0 :blob-min-age-ms 0}
          t0     (System/nanoTime)
          pass   (future (cpd/maintain! store opts))]
      @first*
      (testing "the pass is mid-flight, and an append runs through it within the budget"
        (let [a0 (System/nanoTime)]
          (cp/append-messages! store "live" (cp/stamp 0 1 [{:role "user" :content "hi"}]))
          (let [append-ms (quot (- (System/nanoTime) a0) 1000000)]
            (is (< append-ms 1000) (str "append waited " append-ms " ms behind the pass"))
            (is (not (realized? pass)) "the pass was still running when the append finished"))))
      (let [r        @pass
            pass-ms  (quot (- (System/nanoTime) t0) 1000000)]
        (is (= 60 (:pruned-runs r)))
        (is (= 60 (:pruned-messages r)))
        (is (> pass-ms 3000) "the pass itself is long: many batches of slow transacts")
        (is (>= @calls 24) "runs and messages retracted in batches of 5, not one transaction"))
      (is (= ["live"] (map :run/id (cp/list-runs store)))))))

(deftest a-run-appended-to-mid-pass-is-not-pruned
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir    (tmp-dir)
          store  (cpd/open-store {:dir dir :retention-days 14})
          _      (seed-old-runs! store 30)
          calls  (atom 0)
          first* (promise)
          opts   {:transact-fn (slow-transact 100 calls first*)
                  :tx-batch 5 :gc-enabled? false :gc-min-age-ms 0 :blob-min-age-ms 0}
          pass   (future (cpd/maintain! store opts))]
      @first*
      ;; r029 is in the last prune batch: it was a candidate when the pass
      ;; read its snapshot, and is active again before its batch runs.
      (cp/append-messages! store (run-id 29) (cp/stamp 1 2 [{:role "user" :content "back"}]))
      (let [r @pass]
        (is (= 29 (:pruned-runs r)) "the run that came back is kept"))
      (is (= [(run-id 29)] (map :run/id (cp/list-runs store))))
      (is (= ["x" "back"] (map :content (cp/history store (run-id 29))))
          "and so are its messages"))))

(deftest a-parent-outlives-its-pruned-children-in-every-batch
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :retention-days 14})
          old   (- (System/currentTimeMillis) (* 30 day))]
      (cp/put-run! store {:run/id "a-root"})
      (cp/put-run! store {:run/id "b-kid" :run/parent {:run-id "a-root" :seq 0}})
      (cp/put-run! store {:run/id "c-grandkid" :run/parent {:run-id "b-kid" :seq 0}})
      (doseq [id ["a-root" "b-kid" "c-grandkid"]]
        (ms/transact! (:conn store) [{:chat.run/id id :chat.run/updated-at old}]))
      (testing "the order a pass retracts in: descendants before their ancestors"
        (is (= ["c-grandkid" "b-kid" "a-root"]
               (#'cpd/children-first (#'cpd/lineage ((requiring-resolve 'datahike.api/db) (:conn store)))
                                     ["a-root" "b-kid" "c-grandkid"]))))
      (let [r (cpd/maintain! store {:tx-batch 1 :gc-enabled? false :gc-min-age-ms 0})]
        (is (= 3 (:pruned-runs r))))
      (is (empty? (cp/list-runs store))))))
