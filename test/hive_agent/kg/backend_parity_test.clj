(ns hive-agent.kg.backend-parity-test
  "Run identical conversational KG behavior against both persistent backends."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.kg.store :as store]
            [hive-agent.kg.protocols :as proto]
            [hive-agent.loop.init :as init])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-store [backend f]
  (let [parent (Files/createTempDirectory "conv-kg-parity-" (into-array FileAttribute []))
        path (str (.resolve parent "db"))]
    (try
      (let [s (store/create-store {:backend backend :db-path path})]
        (try (f s) (finally (proto/close! s))))
      (finally
        (doseq [file (reverse (file-seq (.toFile parent)))]
          (Files/deleteIfExists (.toPath file)))))))

(deftest persistent-backend-parity
  (doseq [backend [:datalevin :datahike]]
    (testing (name backend)
      (with-store backend
        (fn [s]
          (is (satisfies? proto/IConversationalKGStore s))
          (let [old (store/add-node! s :file-state "old" 1 {:path "/tmp/a"})
                new (store/add-node! s :file-state "new" 2 {:path "/tmp/a"})]
            (is (= "old" (:content (store/get-node s old))))
            (is (= {:path "/tmp/a"} (:meta (store/get-node s old))))
            (is (= [2 1] (mapv :turn (store/get-nodes-by-type s :file-state))))
            (is (= 1 (count (store/get-nodes-since-turn s 2))))
            (is (= 2 (:turn (get (store/get-latest-file-states s) "/tmp/a"))))
            (store/add-edge! s new old :supersedes)
            (is (= [{:from new :to old :relation :supersedes}]
                   (vec (store/get-edges-from s new))))
            (is (= 1 (count (store/get-edges-to s old))))
            (is (= #{old} (store/get-superseded-nodes s)))
            (store/mark-turn-compressed! s)
            (is (= 1 (:turns-compressed (store/store-stats s))))
            (is (= 1 (store/gc-superseded! s)))
            (is (nil? (store/get-node s old)))
            (is (= 1 (:total-nodes (store/store-stats s))))
            (let [fresh (store/add-node! s :reasoning "fresh" 3)]
              (is (not= new fresh))
              (is (= #{new fresh} (set (map :id (store/get-all-nodes s))))))))))))

(deftest backend-selection
  (is (= :datalevin (config/resolve-kg-backend {:config-value nil :env-value nil})))
  (is (= :datahike (config/resolve-kg-backend {:env-value "datahike"})))
  (is (= :datalevin (config/resolve-kg-backend {:config-value :datalevin
                                                 :env-value "datahike"})))
  (is (= :datahike (config/resolve-kg-backend {:config-value :datahike
                                                :env-value "datalevin"})))
  (with-redefs [config/resolve-kg-backend (constantly :datahike)]
    (let [parent (Files/createTempDirectory "conv-kg-selection-" (into-array FileAttribute []))]
      (try
        (let [s (init/create-kg-store true (str parent))]
          (try
            (is (= "hive_agent.kg.store.datahike.DatahikeConvStore"
                   (.getName (class s))))
            (finally (proto/close! s))))
        (finally
          (doseq [file (reverse (file-seq (.toFile parent)))]
            (Files/deleteIfExists (.toPath file))))))))
