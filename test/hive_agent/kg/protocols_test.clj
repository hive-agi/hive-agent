(ns hive-agent.kg.protocols-test
  "Protocol satisfaction tests for both AtomStore and DatalevinConvStore.
   Verifies identical behavior across backends."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-agent.kg.protocols :as proto]
            [hive-agent.kg.store :as store]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- make-atom-store []
  (store/create-store))

(defn- make-datalevin-store []
  (store/create-store {:backend :datalevin
                       :db-path (str "/tmp/test-proto-" (System/currentTimeMillis)
                                     "-" (rand-int 100000))}))

(defn- run-protocol-tests
  "Run identical tests against any IConversationalKGStore implementation."
  [store-fn label]
  (testing (str label ": satisfies IConversationalKGStore")
    (let [s (store-fn)]
      (try
        (is (satisfies? proto/IConversationalKGStore s))
        (finally (store/close! s)))))

  (testing (str label ": add-node! and get-node round-trip")
    (let [s (store-fn)]
      (try
        (let [id (store/add-node! s :file-state "content" 1 {:path "/a.clj"})]
          (is (string? id))
          (let [node (store/get-node s id)]
            (is (= :file-state (:type node)))
            (is (= "content" (:content node)))
            (is (= 1 (:turn node)))
            (is (= {:path "/a.clj"} (:meta node)))
            (is (pos? (:timestamp node)))))
        (finally (store/close! s)))))

  (testing (str label ": get-all-nodes")
    (let [s (store-fn)]
      (try
        (store/add-node! s :file-state "A" 1)
        (store/add-node! s :reasoning "B" 2)
        (is (= 2 (count (store/get-all-nodes s))))
        (finally (store/close! s)))))

  (testing (str label ": get-nodes-by-type sorted by turn desc")
    (let [s (store-fn)]
      (try
        (store/add-node! s :file-state "A" 1)
        (store/add-node! s :reasoning "B" 2)
        (store/add-node! s :file-state "C" 3)
        (let [files (store/get-nodes-by-type s :file-state)]
          (is (= 2 (count files)))
          (is (= 3 (:turn (first files))))
          (is (= 1 (:turn (second files)))))
        (finally (store/close! s)))))

  (testing (str label ": edges and superseded nodes")
    (let [s (store-fn)]
      (try
        (let [id1 (store/add-node! s :file-state "old" 1 {:path "/a.clj"})
              id2 (store/add-node! s :file-state "new" 2 {:path "/a.clj"})]
          (store/add-edge! s id2 id1 :supersedes)
          (is (= 1 (count (store/get-edges-from s id2))))
          (is (= 1 (count (store/get-edges-to s id1))))
          (is (contains? (store/get-superseded-nodes s) id1))
          (is (not (contains? (store/get-superseded-nodes s) id2))))
        (finally (store/close! s)))))

  (testing (str label ": gc-superseded! removes old nodes")
    (let [s (store-fn)]
      (try
        (let [id1 (store/add-node! s :file-state "old" 1)
              id2 (store/add-node! s :file-state "new" 2)]
          (store/add-edge! s id2 id1 :supersedes)
          (is (= 1 (store/gc-superseded! s)))
          (is (nil? (store/get-node s id1)))
          (is (some? (store/get-node s id2))))
        (finally (store/close! s)))))

  (testing (str label ": store-stats")
    (let [s (store-fn)]
      (try
        (store/add-node! s :file-state "A" 1)
        (store/add-node! s :reasoning "B" 2)
        (store/mark-turn-compressed! s)
        (let [stats (store/store-stats s)]
          (is (= 2 (:total-nodes stats)))
          (is (= 1 (:turns-compressed stats)))
          (is (= 2 (:unique-turns stats))))
        (finally (store/close! s)))))

  (testing (str label ": get-latest-file-states")
    (let [s (store-fn)]
      (try
        (store/add-node! s :file-state "v1" 1 {:path "/a.clj"})
        (store/add-node! s :file-state "v2" 3 {:path "/a.clj"})
        (store/add-node! s :file-state "b" 2 {:path "/b.clj"})
        (let [latest (store/get-latest-file-states s)]
          (is (= 2 (count latest)))
          (is (= 3 (:turn (get latest "/a.clj"))))
          (is (= 2 (:turn (get latest "/b.clj")))))
        (finally (store/close! s)))))

  (testing (str label ": get-nodes-since-turn")
    (let [s (store-fn)]
      (try
        (store/add-node! s :file-state "A" 1)
        (store/add-node! s :reasoning "B" 2)
        (store/add-node! s :file-state "C" 3)
        (let [since (store/get-nodes-since-turn s 2)]
          (is (= 2 (count since)))
          (is (= 2 (:turn (first since)))))
        (finally (store/close! s))))))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest atom-store-protocol-test
  (run-protocol-tests make-atom-store "AtomStore"))

(deftest datalevin-store-protocol-test
  (run-protocol-tests make-datalevin-store "DatalevinConvStore"))
