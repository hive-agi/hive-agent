(ns hive-agent.kg.store-test
  "Tests for per-agent KG store."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.kg.store :as store]
            [hive-agent.kg.protocols :as proto]))

;; =============================================================================
;; Store Creation
;; =============================================================================

(deftest create-store-test
  (testing "Creates a store implementing IConversationalKGStore"
    (let [s (store/create-store)]
      (is (satisfies? proto/IConversationalKGStore s))
      (let [stats (store/store-stats s)]
        (is (= 0 (:total-nodes stats)))
        (is (= 0 (:total-edges stats)))))))

;; =============================================================================
;; Node Operations
;; =============================================================================

(deftest add-node-test
  (testing "Adds node with auto-generated ID"
    (let [s  (store/create-store)
          id (store/add-node! s :file-state "File: /tmp/test.txt (10 lines)" 1)]
      (is (string? id))
      (is (clojure.string/starts-with? id "file-state-t1-"))
      (is (= 1 (:total-nodes (store/store-stats s))))))

  (testing "Node contains expected fields"
    (let [s    (store/create-store)
          id   (store/add-node! s :reasoning "Found a bug" 3 {:source :assistant})
          node (store/get-node s id)]
      (is (= :reasoning (:type node)))
      (is (= "Found a bug" (:content node)))
      (is (= 3 (:turn node)))
      (is (pos? (:timestamp node)))
      (is (= {:source :assistant} (:meta node)))))

  (testing "Multiple nodes get unique IDs"
    (let [s   (store/create-store)
          id1 (store/add-node! s :file-state "File A" 1)
          id2 (store/add-node! s :file-state "File B" 1)
          id3 (store/add-node! s :reasoning "Analysis" 2)]
      (is (not= id1 id2))
      (is (not= id2 id3))
      (is (= 3 (:total-nodes (store/store-stats s)))))))

;; =============================================================================
;; Edge Operations
;; =============================================================================

(deftest add-edge-test
  (testing "Adds directed edge between nodes"
    (let [s  (store/create-store)
          a  (store/add-node! s :file-state "v1" 1)
          b  (store/add-node! s :file-state "v2" 2)]
      (store/add-edge! s b a :supersedes)
      (is (= 1 (:total-edges (store/store-stats s))))
      (let [edges (store/get-edges-from s b)]
        (is (= 1 (count edges)))
        (is (= a (:to (first edges))))
        (is (= :supersedes (:relation (first edges))))))))

;; =============================================================================
;; Query Operations
;; =============================================================================

(deftest get-nodes-by-type-test
  (testing "Returns nodes filtered by type, sorted by turn desc"
    (let [s (store/create-store)]
      (store/add-node! s :file-state "A" 1)
      (store/add-node! s :reasoning "B" 2)
      (store/add-node! s :file-state "C" 3)
      (let [files (store/get-nodes-by-type s :file-state)]
        (is (= 2 (count files)))
        ;; Most recent first
        (is (= 3 (:turn (first files))))
        (is (= 1 (:turn (second files))))))))

(deftest get-nodes-since-turn-test
  (testing "Returns nodes from specified turn onwards"
    (let [s (store/create-store)]
      (store/add-node! s :file-state "A" 1)
      (store/add-node! s :reasoning "B" 2)
      (store/add-node! s :file-state "C" 3)
      (let [recent (store/get-nodes-since-turn s 2)]
        (is (= 2 (count recent)))
        (is (= 2 (:turn (first recent))))))))

(deftest get-latest-file-states-test
  (testing "Returns most recent file-state per unique path"
    (let [s (store/create-store)]
      (store/add-node! s :file-state "v1 of foo" 1 {:path "/tmp/foo.clj"})
      (store/add-node! s :file-state "v2 of foo" 3 {:path "/tmp/foo.clj"})
      (store/add-node! s :file-state "v1 of bar" 2 {:path "/tmp/bar.clj"})
      (let [latest (store/get-latest-file-states s)]
        (is (= 2 (count latest)))
        ;; foo should be the v2 (turn 3)
        (is (= 3 (:turn (get latest "/tmp/foo.clj"))))
        ;; bar should be the only version
        (is (= 2 (:turn (get latest "/tmp/bar.clj"))))))))

(deftest get-superseded-nodes-test
  (testing "Returns IDs of superseded nodes"
    (let [s (store/create-store)
          a (store/add-node! s :file-state "old" 1)
          b (store/add-node! s :file-state "new" 2)]
      (store/add-edge! s b a :supersedes)
      (is (contains? (store/get-superseded-nodes s) a))
      (is (not (contains? (store/get-superseded-nodes s) b))))))

(deftest get-recent-nodes-test
  (testing "Returns N most recent nodes"
    (let [s (store/create-store)]
      (store/add-node! s :file-state "A" 1)
      (Thread/sleep 10) ; Ensure different timestamps
      (store/add-node! s :reasoning "B" 2)
      (Thread/sleep 10)
      (store/add-node! s :decision "C" 3)
      (let [recent (store/get-recent-nodes s 2)]
        (is (= 2 (count recent)))
        ;; Should be most recent first
        (is (= "C" (:content (first recent))))))))

;; =============================================================================
;; Store Stats
;; =============================================================================

(deftest store-stats-test
  (testing "Returns comprehensive stats"
    (let [s (store/create-store)]
      (store/add-node! s :file-state "A" 1)
      (store/add-node! s :file-state "B" 2)
      (store/add-node! s :reasoning "C" 2)
      (store/mark-turn-compressed! s)
      (let [stats (store/store-stats s)]
        (is (= 3 (:total-nodes stats)))
        (is (= 1 (:turns-compressed stats)))
        (is (= {:file-state 2 :reasoning 1} (:node-type-counts stats)))
        (is (= 2 (:unique-turns stats)))))))

;; =============================================================================
;; Garbage Collection
;; =============================================================================

(deftest gc-superseded-test
  (testing "Removes superseded nodes"
    (let [s (store/create-store)
          a (store/add-node! s :file-state "old" 1)
          b (store/add-node! s :file-state "new" 2)]
      (store/add-edge! s b a :supersedes)
      (is (= 2 (count (store/get-all-nodes s))))
      (let [removed (store/gc-superseded! s)]
        (is (= 1 removed))
        (is (= 1 (count (store/get-all-nodes s))))
        (is (nil? (store/get-node s a)))
        (is (some? (store/get-node s b)))))))

(deftest gc-superseded-stats-consistency-test
  (testing "store-stats :total-nodes stays consistent after gc-superseded!"
    (let [s (store/create-store)
          a (store/add-node! s :file-state "v1" 1)
          b (store/add-node! s :file-state "v2" 2)
          c (store/add-node! s :reasoning "analysis" 2)]
      (store/add-edge! s b a :supersedes)
      (is (= 3 (:total-nodes (store/store-stats s))))
      (let [removed (store/gc-superseded! s)]
        (is (= 1 removed))
        ;; Key assertion: :total-nodes in stats must match actual node count
        (let [stats (store/store-stats s)]
          (is (= 2 (:total-nodes stats))
              ":total-nodes must decrement after gc-superseded!")
          (is (= 2 (count (store/get-all-nodes s))))
          (is (= (:total-nodes stats) (count (store/get-all-nodes s)))
              ":total-nodes must equal actual node count")))))

  (testing "Multiple gc rounds keep stats consistent"
    (let [s  (store/create-store)
          a  (store/add-node! s :file-state "v1" 1)
          b  (store/add-node! s :file-state "v2" 2)
          c  (store/add-node! s :file-state "v3" 3)]
      (store/add-edge! s b a :supersedes)
      (store/add-edge! s c b :supersedes)
      (is (= 3 (:total-nodes (store/store-stats s))))
      ;; First gc: removes a and b (both superseded)
      (store/gc-superseded! s)
      (let [stats (store/store-stats s)]
        (is (= 1 (:total-nodes stats)))
        (is (= 1 (count (store/get-all-nodes s))))))))

(deftest gc-followed-by-insert-preserves-nodes-and-edges-test
  (doseq [make-store [(fn [] (store/create-store))
                      (fn [] (atom {:nodes {} :edges []
                                    :stats {:total-nodes 0 :total-edges 0 :turns-compressed 0}}))]]
    (let [s (make-store)
          old (store/add-node! s :file-state "old" 1)
          live (store/add-node! s :file-state "live" 1)]
      (store/add-edge! s live old :supersedes)
      (is (= 1 (store/gc-superseded! s)))
      (let [fresh (store/add-node! s :file-state "fresh" 1)]
        (is (not= fresh live))
        (is (= "live" (:content (store/get-node s live))))
        (is (= "fresh" (:content (store/get-node s fresh))))
        (is (= 2 (count (store/get-all-nodes s))))
        (is (= [{:from live :to old :relation :supersedes}]
               (vec (store/get-edges-from s live))))))))

(deftest concurrent-adds-get-distinct-ids-test
  (doseq [make-store [(fn [] (store/create-store))
                      (fn [] (atom {:nodes {} :edges []
                                    :stats {:total-nodes 0 :total-edges 0 :turns-compressed 0}}))]]
    (let [s (make-store)
          n 64
          ids (mapv deref (doall (repeatedly n #(future (store/add-node! s :reasoning "concurrent" 1)))))]
      (is (= n (count (set ids))))
      (is (= n (count (store/get-all-nodes s))))
      (is (= (set ids) (set (map :id (store/get-all-nodes s))))))))

(deftest snapshot-seeds-counter-from-node-data-test
  (let [id "opaque-id"
        snapshot {:nodes {id {:id id :index 47 :type :file-state :content "old" :turn 1}}
                  :edges [] :stats {:total-nodes 1 :total-edges 0 :turns-compressed 0}}]
    (doseq [s [(store/->AtomStore (atom snapshot)) (atom snapshot)]]
      (let [fresh (store/add-node! s :file-state "fresh" 2)]
        (is (= 48 (:index (store/get-node s fresh))))
        (is (= 49 (:next-node-id @(if (instance? hive_agent.kg.store.AtomStore s) (:state s) s))))))))

(deftest old-snapshot-seeds-counter-above-maximum-test
  (let [old-id "file-state-t1-41"
        newer-id "file-state-t1-99-abcdef12"
        snapshot {:nodes {old-id {:id old-id :type :file-state :content "old" :turn 1}
                          newer-id {:id newer-id :type :file-state :content "newer" :turn 1}}
                  :edges [{:from newer-id :to old-id :relation :derived-from}]
                  :stats {:total-nodes 2 :total-edges 1 :turns-compressed 0}}]
    (doseq [s [(store/->AtomStore (atom snapshot)) (atom snapshot)]]
      (let [id (store/add-node! s :file-state "fresh" 1)]
        (is (= 100 (:index (store/get-node s id))))
        (is (= 101 (:next-node-id @(if (instance? hive_agent.kg.store.AtomStore s) (:state s) s))))
        (is (= "newer" (:content (store/get-node s newer-id))))
        (is (= 1 (count (store/get-edges-from s newer-id))))))))

(defspec node-ids-remain-unique-through-gc-property 80
  (prop/for-all [operations (gen/vector (gen/elements [:add :gc]) 1 60)]
    (let [s (store/create-store)]
      (loop [remaining operations ids []]
        (if-let [operation (first remaining)]
          (if (= operation :add)
            (let [id (store/add-node! s :file-state "value" 1)]
              (when-let [previous (last ids)]
                (store/add-edge! s id previous :supersedes))
              (recur (rest remaining) (conj ids id)))
            (do (store/gc-superseded! s)
                (recur (rest remaining) ids)))
          (and (= (count ids) (count (set ids)))
               (= (set (map :id (store/get-all-nodes s)))
                  (set (keys (:nodes @(:state s)))))
               (every? #(= % (:id (store/get-node s %)))
                       (map :id (store/get-all-nodes s)))))))))
