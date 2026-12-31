(ns hive-agent.loop.transcript.migrate.service-test
  "Migration service against an injected gateway stub.

   No backend is named here: the service depends on IMigrationGateway, so the
   whole decision + railway surface is exercised without a store on disk."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [hive-agent.loop.transcript.migrate :as mig]
            [hive-agent.loop.transcript.migrate.gateway :as gw]
            [hive-agent.loop.transcript.migrate.plan :as plan]))

;; =============================================================================
;; Stub gateway — records every call so writes can be asserted ABSENT
;; =============================================================================

(defrecord StubGateway [legacy target journal fail-read]
  gw/IMigrationGateway

  (agent-ids [_]
    (r/ok (vec (sort (keys legacy)))))

  (read-legacy [_ agent-id]
    (swap! journal conj [:read agent-id])
    (if (contains? (set fail-read) agent-id)
      (r/err :migrate/legacy-open-failed {:agent-id agent-id})
      (r/ok (vec (get legacy agent-id [])))))

  (count-target [_ agent-id]
    (swap! journal conj [:count agent-id])
    (r/ok (count (get @target agent-id []))))

  (copy-to-target! [_ agent-id txs]
    (swap! journal conj [:write agent-id])
    (swap! target update agent-id (fnil into []) txs)
    (r/ok {:written (count txs) :failed 0})))

(defn stub
  ([legacy] (stub legacy {} #{}))
  ([legacy target fail-read]
   (->StubGateway legacy (atom target) (atom []) fail-read)))

(defn- writes [gwy] (filterv #(= :write (first %)) @(:journal gwy)))

(defn- entry [agent-id turn]
  {:db/id (+ 100 turn)
   :transcript/agent-id agent-id
   :transcript/turn turn
   :transcript/role :user
   :transcript/content (str "body-" turn)})

(defn- entries [agent-id n] (mapv #(entry agent-id %) (range n)))

;; =============================================================================
;; Per-agent
;; =============================================================================

(deftest migrate-agent-copies-test
  (testing "a short target is filled and the verdict settles to migrated"
    (let [g   (stub {"a1" (entries "a1" 3)})
          res (mig/migrate-agent! g {:agent-id "a1"})]
      (is (r/ok? res))
      (is (= :outcome/migrated (:adt/variant (:ok res))))
      (is (= 3 (:migrated (:ok res))))
      (is (= 3 (count (get @(:target g) "a1"))))
      (testing "entity-local keys never reach the target"
        (is (not-any? #(contains? % :db/id) (get @(:target g) "a1")))))))

(deftest migrate-agent-idempotent-test
  (testing "a second run writes nothing and reports skipped"
    (let [g (stub {"a1" (entries "a1" 3)})]
      (mig/migrate-agent! g {:agent-id "a1"})
      (let [before (count (writes g))
            res    (mig/migrate-agent! g {:agent-id "a1"})]
        (is (= :outcome/skipped (:adt/variant (:ok res))))
        (is (= before (count (writes g))))
        (is (= 3 (count (get @(:target g) "a1"))))))))

(deftest migrate-agent-empty-test
  (testing "an empty legacy store is reported without consulting the target"
    (let [g   (stub {"a1" []})
          res (mig/migrate-agent! g {:agent-id "a1"})]
      (is (= :outcome/empty (:adt/variant (:ok res))))
      (is (empty? (writes g)))
      (is (empty? (filterv #(= :count (first %)) @(:journal g)))))))

(deftest migrate-agent-propagates-read-failure-test
  (testing "an unreachable legacy store short-circuits the railway"
    (let [g   (stub {"a1" (entries "a1" 2)} {} #{"a1"})
          res (mig/migrate-agent! g {:agent-id "a1"})]
      (is (r/err? res))
      (is (= :migrate/legacy-open-failed (:error res)))
      (is (empty? (writes g))))))

;; =============================================================================
;; The dry-run contract
;; =============================================================================

(deftest dry-run-writes-nothing-test
  (testing "dry run reports counts and performs no write"
    (let [g   (stub {"a1" (entries "a1" 4)})
          res (mig/migrate-agent! g {:agent-id "a1" :dry-run? true})]
      (is (= :outcome/dry-run (:adt/variant (:ok res))))
      (is (= 4 (:legacy-count (:ok res))))
      (is (= 0 (:target-count (:ok res))))
      (is (empty? (writes g)))
      (is (empty? @(:target g))))))

(tc/defspec dry-run-never-writes 200
  (prop/for-all [sizes (gen/vector (gen/choose 0 6) 1 6)]
    (let [legacy (into {} (map-indexed (fn [i n] [(str "a" i) (entries (str "a" i) n)]) sizes))
          g      (stub legacy)
          res    (mig/migrate-all! g {:dry-run? true})]
      (and (r/ok? res)
           (empty? (writes g))
           (empty? @(:target g))
           (every? #{:outcome/dry-run :outcome/empty}
                   (map :adt/variant (:results (:ok res))))))))

(tc/defspec wet-run-copies-everything 100
  (prop/for-all [sizes (gen/vector (gen/choose 0 6) 1 6)]
    (let [legacy (into {} (map-indexed (fn [i n] [(str "a" i) (entries (str "a" i) n)]) sizes))
          g      (stub legacy)
          res    (mig/migrate-all! g {})]
      (and (r/ok? res)
           (= (reduce + 0 sizes) (:migrated-entries (:ok res)))
           (every? (fn [[aid es]] (= (count es) (count (get @(:target g) aid []))))
                   legacy)))))

;; =============================================================================
;; Batch
;; =============================================================================

(deftest migrate-all-absorbs-one-bad-agent-test
  (testing "one unreachable store becomes :outcome/failed and the batch continues"
    (let [g   (stub {"a1" (entries "a1" 2)
                     "a2" (entries "a2" 3)
                     "a3" (entries "a3" 1)}
                    {} #{"a2"})
          res (mig/migrate-all! g {})
          rep (:ok res)]
      (is (r/ok? res))
      (is (= 3 (:agents rep)))
      (is (= 3 (:migrated-entries rep)))
      (is (= {:outcome/migrated 2 :outcome/failed 1} (:by-status rep)))
      (is (= :migrate/legacy-open-failed
             (:reason (first (filter #(= :outcome/failed (:adt/variant %)) (:results rep)))))))))

(deftest migrate-all-limit-and-callback-test
  (testing ":limit caps the run and :on-result sees every outcome"
    (let [seen (atom [])
          g    (stub {"a1" (entries "a1" 1) "a2" (entries "a2" 1) "a3" (entries "a3" 1)})
          res  (mig/migrate-all! g {:limit 2 :on-result #(swap! seen conj (:agent-id %))})]
      (is (= 2 (:agents (:ok res))))
      (is (= ["a1" "a2"] @seen)))))

(deftest run-migration-requires-root-test
  (testing "a missing root is refused before any store is touched"
    (let [res (mig/run-migration! {:project-id "p"})]
      (is (r/err? res))
      (is (= :migrate/missing-root (:error res))))))

;; =============================================================================
;; Gateway contract: measuring a target must not create one
;; =============================================================================

(deftest count-target-does-not-create-test
  (testing "count-target on an absent target returns 0 and leaves the disk alone"
    (let [root (str (System/getProperty "java.io.tmpdir")
                    "/hive-agent-migrate-test-" (System/nanoTime))
          g    (gw/store-gateway {:root root :project-id "p"})
          dir  (io/file root "p" "ghost")
          res  (gw/count-target g "ghost")]
      (is (r/ok? res))
      (is (= 0 (:ok res)))
      (is (not (.exists dir)) "measuring the target must not bring it into existence"))))
