(ns hive-agent.kg.store.datalevin-test
  "Datalevin-specific tests: persistence, concurrent writes, path isolation, meta EDN."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.kg.store :as store]
            [hive-agent.kg.store.datalevin :as dtlv-store]
            [hive-agent.kg.protocols :as proto]))

;; =============================================================================
;; Persistence Round-Trip
;; =============================================================================

(deftest persistence-round-trip-test
  (testing "Data survives close and reopen"
    (let [db-path (str "/tmp/test-persist-" (System/currentTimeMillis) "-" (rand-int 100000))]
      ;; Phase 1: create, populate, close (without cleanup)
      (let [s (dtlv-store/create-store {:db-path db-path})]
        (store/add-node! s :file-state "File A" 1 {:path "/a.clj"})
        (store/add-node! s :reasoning "Found bug" 2 {:source :assistant})
        (store/mark-turn-compressed! s)
        ;; Close without temp cleanup
        (datalevin.core/close @(:conn-atom s))
        (reset! (:conn-atom s) nil))
      ;; Phase 2: reopen, verify
      (let [s (dtlv-store/create-store {:db-path db-path})]
        (try
          (let [all (store/get-all-nodes s)
                stats (store/store-stats s)]
            (is (= 2 (count all)))
            (is (= 2 (:total-nodes stats)))
            (is (= 1 (:turns-compressed stats))))
          (finally
            (store/close! s)))))))

;; =============================================================================
;; Path Isolation
;; =============================================================================

(deftest path-isolation-test
  (testing "Different db-paths are fully isolated"
    (let [s1 (store/create-store {:backend :datalevin
                                  :db-path (str "/tmp/test-iso1-" (System/currentTimeMillis))})
          s2 (store/create-store {:backend :datalevin
                                  :db-path (str "/tmp/test-iso2-" (System/currentTimeMillis))})]
      (try
        (store/add-node! s1 :file-state "Only in s1" 1)
        (store/add-node! s2 :reasoning "Only in s2" 1)
        (store/add-node! s2 :reasoning "Also in s2" 2)
        (is (= 1 (count (store/get-all-nodes s1))))
        (is (= 2 (count (store/get-all-nodes s2))))
        (finally
          (store/close! s1)
          (store/close! s2))))))

;; =============================================================================
;; Meta EDN Round-Trip
;; =============================================================================

(deftest meta-edn-round-trip-test
  (testing "Complex metadata survives EDN serialization"
    (let [s (store/create-store {:backend :datalevin
                                 :db-path (str "/tmp/test-meta-" (System/currentTimeMillis))})]
      (try
        (let [meta-data {:path "/complex/path.clj"
                         :lines 42
                         :nested {:deep true :items [1 2 3]}
                         :tool "read_file"}
              id (store/add-node! s :file-state "content" 1 meta-data)
              node (store/get-node s id)]
          (is (= meta-data (:meta node))))
        (finally
          (store/close! s))))))

;; =============================================================================
;; Concurrent Writes
;; =============================================================================

(deftest concurrent-writes-test
  (testing "Multiple threads can write concurrently without data loss"
    (let [s (store/create-store {:backend :datalevin
                                 :db-path (str "/tmp/test-conc-" (System/currentTimeMillis))})]
      (try
        (let [n-threads 5
              n-per-thread 10
              futures (mapv (fn [t]
                              (future
                                (dotimes [i n-per-thread]
                                  (store/add-node! s :file-state
                                                   (str "thread-" t "-item-" i)
                                                   (+ (* t 100) i)))))
                            (range n-threads))]
          ;; Wait for all threads
          (doseq [f futures] @f)
          ;; All nodes should be present
          (let [all (store/get-all-nodes s)]
            (is (= (* n-threads n-per-thread) (count all)))))
        (finally
          (store/close! s))))))

;; =============================================================================
;; Factory via create-store
;; =============================================================================

(deftest factory-test
  (testing "create-store with :datalevin backend"
    (let [s (store/create-store {:backend :datalevin
                                 :db-path (str "/tmp/test-factory-" (System/currentTimeMillis))})]
      (try
        (is (satisfies? proto/IConversationalKGStore s))
        (is (instance? hive_agent.kg.store.datalevin.DatalevinConvStore s))
        (finally
          (store/close! s))))))

(deftest cleanup-on-close-test
  (testing "close! cleans up /tmp directory"
    (let [db-path (str "/tmp/test-cleanup-" (System/currentTimeMillis))
          s (store/create-store {:backend :datalevin :db-path db-path})]
      (store/add-node! s :file-state "test" 1)
      (is (.exists (java.io.File. db-path)))
      (store/close! s)
      (is (not (.exists (java.io.File. db-path)))))))

;; =============================================================================
;; Post-Close Read Defense (regression: closed-conn AssertionError)
;; =============================================================================

(deftest post-close-reads-return-sentinels-test
  (testing "After close!, conn-reading methods return sentinels (not AssertionError)"
    ;; Use a non-/tmp path to avoid cleanup deletion, or use a custom path.
    ;; close! also deletes /tmp dirs — we need the store object itself to still be callable.
    (let [db-path (str "/tmp/test-post-close-" (System/currentTimeMillis) "-" (rand-int 100000))
          s (store/create-store {:backend :datalevin :db-path db-path})]
      (store/add-node! s :file-state "Node A" 1)
      (store/add-node! s :reasoning "Reason B" 2)
      ;; Close the store — conn-atom becomes nil
      (store/close! s)
      (testing "store-stats returns {:closed? true} sentinel, not AssertionError"
        (is (= {:closed? true} (store/store-stats s))))
      (testing "get-all-nodes returns empty seq on closed store"
        (is (empty? (store/get-all-nodes s))))
      (testing "get-node returns nil on closed store"
        (is (nil? (store/get-node s "file-state-t1-0"))))
      (testing "get-superseded-nodes returns empty set on closed store"
        (is (= #{} (store/get-superseded-nodes s)))))))
