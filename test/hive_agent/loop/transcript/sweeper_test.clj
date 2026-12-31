;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.transcript.sweeper-test
  "Unit suite for hive-agent.loop.transcript.sweeper.

   Exercises the DIP seams (`:list-stores` `:dispatch-fn` `:pending-fn`)
   so the sweeper can be tested without hive-events, hive-mcp, or a
   live Datalevin dir."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.transcript.sweeper :as sweeper]))

(defrecord StubSplitStore [structural index])

(defn- mk-stub
  ([] (->StubSplitStore {:fake :structural} {:fake :index}))
  ([structural index] (->StubSplitStore structural index)))

(defn- mk-pending-entry [{:keys [agent-id turn vec-storage-id role content project-id]
                          :or   {turn 0
                                 role :assistant
                                 content "hello"
                                 project-id "proj-x"}}]
  {:transcript/agent-id           agent-id
   :transcript/project-id         project-id
   :transcript/turn               turn
   :transcript/role               role
   :transcript/content            content
   :transcript/vec-storage-id     vec-storage-id
   :transcript/embedding-status   :pending
   :transcript/embedding-attempts 0
   :transcript/timestamp          (- (System/currentTimeMillis) 60000)})

(deftest entry->event-shape
  (testing "projects pending entry into :transcript/embed-pending event"
    (let [entry (mk-pending-entry {:agent-id "a-1" :vec-storage-id "q-1" :turn 7})
          [ev-id payload] (sweeper/entry->embed-pending-event entry)]
      (is (= :transcript/embed-pending ev-id))
      (is (= "a-1"   (:agent-id       payload)))
      (is (= "proj-x" (:project-id    payload)))
      (is (= 7       (:turn           payload)))
      (is (= "q-1"   (:vec-storage-id payload)))
      (is (= "assistant" (:role       payload)))
      (is (= "hello" (:content        payload))))))

(deftest sweep-once!-empty-registry
  (testing "no stores → every counter zero"
    ;; Asserts the COUNTERS rather than exact map equality. The previous
    ;; version pinned the whole map, so adding an :overflowed counter to the
    ;; summary failed a test that had no opinion about overflow.
    (let [summary (sweeper/sweep-once! {:list-stores (constantly [])
                                        :dispatch-fn identity})]
      (is (every? zero? (vals summary))
          (str "non-zero counter with no stores: " summary))
      (doseq [k [:scanned :re-emitted :skipped :stores]]
        (is (contains? summary k) (str "summary lost its " k " counter"))))))

(deftest sweep-once!-skips-non-split-stores
  (testing "non-split records are not counted as :stores"
    (let [non-split {:not-a-record true}
          dispatched (atom [])
          summary (sweeper/sweep-once!
                   {:list-stores (constantly [["a-1" non-split]])
                    :dispatch-fn #(swap! dispatched conj %)
                    :pending-fn  (constantly [(mk-pending-entry {:agent-id "a-1"
                                                                 :vec-storage-id "q-1"})])})]
      (is (zero? (:stores  summary)))
      (is (zero? (:scanned summary)))
      (is (empty? @dispatched)))))

(deftest sweep-once!-counts-stores-and-redispatches
  (testing "happy path: every pending entry is dispatched"
    (let [stub (mk-stub)
          entries [(mk-pending-entry {:agent-id "a-1" :vec-storage-id "q-1" :turn 1})
                   (mk-pending-entry {:agent-id "a-1" :vec-storage-id "q-2" :turn 2})
                   (mk-pending-entry {:agent-id "a-1" :vec-storage-id "q-3" :turn 3})]
          dispatched (atom [])
          summary (sweeper/sweep-once!
                   {:list-stores (constantly [["a-1" stub]])
                    :dispatch-fn #(swap! dispatched conj %)
                    :pending-fn  (constantly entries)})]
      (is (= 1 (:stores summary)))
      (is (= 3 (:scanned summary)))
      (is (= 3 (:re-emitted summary)))
      (is (zero? (:skipped summary)))
      (is (= 3 (count @dispatched)))
      (is (every? #(= :transcript/embed-pending (first %)) @dispatched))
      (is (= ["q-1" "q-2" "q-3"]
             (mapv #(:vec-storage-id (second %)) @dispatched))))))

(deftest sweep-once!-counts-dispatch-failures-as-skipped
  (testing "dispatch throws → entry counted as :skipped, not :re-emitted"
    (let [stub (mk-stub)
          entry (mk-pending-entry {:agent-id "a-1" :vec-storage-id "q-1"})
          summary (sweeper/sweep-once!
                   {:list-stores (constantly [["a-1" stub]])
                    :dispatch-fn (fn [_] (throw (ex-info "boom" {})))
                    :pending-fn  (constantly [entry])})]
      (is (= 1 (:stores summary)))
      (is (= 1 (:scanned summary)))
      (is (zero? (:re-emitted summary)))
      (is (= 1 (:skipped summary))))))

(deftest sweep-once!-no-dispatch-fn-still-scans
  (testing "absent dispatcher (hive.events not loaded) → entries skipped, never re-emitted"
    (with-redefs [sweeper/default-dispatch-fn (constantly nil)]
      (let [stub (mk-stub)
            entry (mk-pending-entry {:agent-id "a-1" :vec-storage-id "q-1"})
            summary (sweeper/sweep-once!
                     {:list-stores (constantly [["a-1" stub]])
                      :pending-fn  (constantly [entry])})]
        (is (= 1 (:stores summary)))
        (is (= 1 (:scanned summary)))
        (is (zero? (:re-emitted summary)))
        (is (= 1 (:skipped summary)))))))

(deftest sweep-once!-tolerates-pending-fn-error
  (testing "pending-fn returning [] (e.g. on type-cast failure) → no scans"
    (let [stub (mk-stub)
          summary (sweeper/sweep-once!
                   {:list-stores (constantly [["a-1" stub]])
                    :dispatch-fn identity
                    :pending-fn  (constantly [])})]
      (is (= 1 (:stores summary)))
      (is (zero? (:scanned summary))))))

(deftest sweep-once!-multiple-stores
  (testing "scans each split-store independently"
    (let [stub-a (mk-stub) stub-b (mk-stub)
          dispatched (atom [])
          pending-by-store (fn [s _opts]
                              (cond
                                (identical? s stub-a) [(mk-pending-entry {:agent-id "a-1" :vec-storage-id "qa-1"})]
                                (identical? s stub-b) [(mk-pending-entry {:agent-id "a-2" :vec-storage-id "qb-1"})
                                                       (mk-pending-entry {:agent-id "a-2" :vec-storage-id "qb-2"})]
                                :else []))
          summary (sweeper/sweep-once!
                   {:list-stores (constantly [["a-1" stub-a] ["a-2" stub-b]])
                    :dispatch-fn #(swap! dispatched conj %)
                    :pending-fn  pending-by-store})]
      (is (= 2 (:stores summary)))
      (is (= 3 (:scanned summary)))
      (is (= 3 (:re-emitted summary)))
      (is (= #{"qa-1" "qb-1" "qb-2"}
             (set (map #(:vec-storage-id (second %)) @dispatched)))))))
