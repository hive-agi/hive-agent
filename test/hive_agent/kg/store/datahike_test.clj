(ns hive-agent.kg.store.datahike-test
  "hive-agent.kg.store.datahike/create-store: a golden over the observable
   behaviour of an in-memory Datahike conversational KG (no :db-path), through
   the IConversationalKGStore port. Ids carry a random suffix, so the golden
   projects them away."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.kg.protocols :as proto]
            [hive-agent.kg.store.datahike :as datahike]
            [hive-test.golden :refer [deftest-golden]]))

(defn- exercise []
  (let [s  (datahike/create-store {})
        a  (proto/add-node! s :file-state "old" 1 {:path "a.clj"})
        b  (proto/add-node! s :file-state "new" 2 {:path "a.clj"})
        _  (proto/add-node! s :reasoning "found it" 2)
        _  (proto/add-edge! s b a :supersedes)
        _  (proto/mark-turn-compressed! s)
        before (proto/store-stats s)
        removed (proto/gc-superseded! s)
        after  (proto/store-stats s)
        nodes  (->> (proto/get-all-nodes s) (map #(dissoc % :id :timestamp)) (sort-by (juxt :turn :content)) vec)]
    (proto/close! s)
    {:stats-before  (dissoc before :node-type-counts)
     :removed       removed
     :stats-after   (dissoc after :node-type-counts)
     :nodes         nodes
     :closed-stats  (proto/store-stats s)}))

(deftest-golden in-memory-store-behaviour
  "test/golden/kg/store/datahike.edn"
  (exercise))

(deftest two-stores-without-a-path-are-isolated
  (let [a (datahike/create-store {})
        b (datahike/create-store {})]
    (try
      (proto/add-node! a :reasoning "only in a" 1)
      (is (= 1 (count (proto/get-all-nodes a))))
      (is (empty? (proto/get-all-nodes b)))
      (finally (proto/close! a) (proto/close! b)))))
