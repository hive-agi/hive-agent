(ns hive-agent.kg.store.datalevin.contract-test
  "hive-agent.kg.store.datalevin/create-store: a golden over a store opened in
   a temp directory (close! deletes /tmp/ paths), through the
   IConversationalKGStore port. Ids carry a random suffix and are projected away."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.kg.protocols :as proto]
            [hive-agent.kg.store.datalevin :as datalevin]
            [hive-test.golden :refer [deftest-golden]]))

(defn- tmp-path []
  (str "/tmp/hive-agent-dtlv-contract-" (random-uuid)))

(deftest-golden temp-store-behaviour
  "test/golden/kg/store/datalevin.edn"
  (let [s (datalevin/create-store {:db-path (tmp-path)})
        a (proto/add-node! s :file-state "old" 1 {:path "a.clj"})
        b (proto/add-node! s :file-state "new" 2 {:path "a.clj"})
        _ (proto/add-edge! s b a :supersedes)
        before  (dissoc (proto/store-stats s) :node-type-counts)
        removed (proto/gc-superseded! s)
        nodes   (->> (proto/get-all-nodes s) (map #(dissoc % :id :timestamp)) vec)]
    (proto/close! s)
    {:stats-before before :removed removed :nodes nodes
     :closed (proto/store-stats s)}))

(deftest a-blank-path-is-refused
  (is (thrown? clojure.lang.ExceptionInfo (datalevin/create-store {:db-path ""}))))
