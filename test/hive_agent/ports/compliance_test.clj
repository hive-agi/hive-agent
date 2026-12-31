(ns hive-agent.ports.compliance-test
  "Parameterized contract tests for the T6 port set.

   For each port we:
   1. Construct a dummy impl that returns fixed Results.
   2. Assert the impl satisfies? the protocol.
   3. Invoke every protocol method and assert the return is a Result."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-dsl.result :as r]
            [hive-agent.ports :as p]
            [hive-agent.ports.executor :as executor]
            [hive-agent.ports.spawner  :as spawner]
            [hive-agent.ports.reporter :as reporter]
            [hive-agent.ports.merger   :as merger]
            [hive-agent.ports.broker   :as broker]
            [hive-agent.ports.claimer  :as claimer]
            [hive-agent.ports.judge    :as judge]
            [hive-agent.ports.schema   :as ports.schema]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- result?
  "True iff x is a hive-dsl.result ok or err."
  [x]
  (or (r/ok? x) (r/err? x)))

;; =============================================================================
;; Dummy implementations
;; =============================================================================

(defrecord DummyExecutor []
  executor/Executor
  (run-turn [_ state _event]
    (r/ok [state []])))

(defrecord DummySpawner []
  spawner/Spawner
  (fork-child [_ _parent _overrides]
    (r/ok {:persona/id :dummy-child
           :persona/ports #{}})))

(defrecord DummyReporter []
  reporter/Reporter
  (emit-finding [_ _finding] (r/ok {:ack/id 1}))
  (flush-pending [_] (r/ok 0)))

(defrecord DummyMerger []
  merger/Merger
  (consume-child-result [_ _child-id _result] (r/ok {})))

(defrecord DummyBroker []
  broker/Broker
  (publish     [_ _topic _msg] (r/ok {:ack/id 1}))
  (subscribe   [_ _topic _handler] (r/ok :sub-1))
  (unsubscribe [_ _sub-id] (r/ok nil)))

(defrecord DummyClaimer []
  claimer/Claimer
  (claim   [_ task-id] (r/ok {:claim/id :c1 :claim/task-id task-id}))
  (release [_ _claim-id _reason] (r/ok nil)))

(defrecord DummyJudge []
  judge/Judge
  (evaluate [_ _artifact]
    (r/ok {:verdict :pass :evidence []})))

;; =============================================================================
;; Contract tests — satisfies? + Result-return
;; =============================================================================

(deftest executor-contract
  (let [impl (->DummyExecutor)]
    (testing "satisfies Executor"
      (is (satisfies? executor/Executor impl))
      (is (satisfies? p/Executor impl)))
    (testing "run-turn returns Result"
      (is (result? (executor/run-turn impl {} {:event/type :noop}))))))

(deftest spawner-contract
  (let [impl (->DummySpawner)]
    (testing "satisfies Spawner"
      (is (satisfies? spawner/Spawner impl))
      (is (satisfies? p/Spawner impl)))
    (testing "fork-child returns Result"
      (is (result? (spawner/fork-child impl
                                       {:persona/id :parent
                                        :persona/ports #{}}
                                       {}))))))

(deftest reporter-contract
  (let [impl (->DummyReporter)]
    (testing "satisfies Reporter"
      (is (satisfies? reporter/Reporter impl))
      (is (satisfies? p/Reporter impl)))
    (testing "emit-finding returns Result"
      (is (result? (reporter/emit-finding impl
                                          {:finding/type :foo
                                           :finding/payload {}}))))
    (testing "flush-pending returns Result"
      (is (result? (reporter/flush-pending impl))))))

(deftest merger-contract
  (let [impl (->DummyMerger)]
    (testing "satisfies Merger"
      (is (satisfies? merger/Merger impl))
      (is (satisfies? p/Merger impl)))
    (testing "consume-child-result returns Result"
      (is (result? (merger/consume-child-result impl :child-1 {:foo :bar}))))))

(deftest broker-contract
  (let [impl (->DummyBroker)]
    (testing "satisfies Broker"
      (is (satisfies? broker/Broker impl))
      (is (satisfies? p/Broker impl)))
    (testing "publish returns Result"
      (is (result? (broker/publish impl :topic {}))))
    (testing "subscribe returns Result"
      (is (result? (broker/subscribe impl :topic (fn [_])))))
    (testing "unsubscribe returns Result"
      (is (result? (broker/unsubscribe impl :sub-1))))))

(deftest claimer-contract
  (let [impl (->DummyClaimer)]
    (testing "satisfies Claimer"
      (is (satisfies? claimer/Claimer impl))
      (is (satisfies? p/Claimer impl)))
    (testing "claim returns Result"
      (is (result? (claimer/claim impl :task-1))))
    (testing "release returns Result"
      (is (result? (claimer/release impl :c1 :done))))))

(deftest judge-contract
  (let [impl (->DummyJudge)]
    (testing "satisfies Judge"
      (is (satisfies? judge/Judge impl))
      (is (satisfies? p/Judge impl)))
    (testing "evaluate returns Result with judgment shape"
      (let [out (judge/evaluate impl {:artifact :anything})]
        (is (result? out))
        (is (r/ok? out))
        (let [j (:ok out)]
          (is (contains? j :verdict))
          (is (contains? j :evidence))
          (is (vector? (:evidence j))))))))

;; =============================================================================
;; Bundle ns sanity
;; =============================================================================

(deftest bundle-ns-reexports
  (testing "every port var is re-exported from hive-agent.ports"
    (is (= executor/Executor p/Executor))
    (is (= spawner/Spawner   p/Spawner))
    (is (= reporter/Reporter p/Reporter))
    (is (= merger/Merger     p/Merger))
    (is (= broker/Broker     p/Broker))
    (is (= claimer/Claimer   p/Claimer))
    (is (= judge/Judge       p/Judge)))
  (testing "port-key->protocol registry is complete"
    (is (= #{:executor :spawner :reporter :merger :broker :claimer :judge}
           p/port-keys))
    (is (every? some? (vals p/port-key->protocol)))))

;; =============================================================================
;; Persona manifest schema
;; =============================================================================

(deftest persona-ports-schema-validates
  (testing "well-formed manifest validates"
    (is (nil? (ports.schema/validate-persona-ports
               {:scout   #{:executor :reporter}
                :critic  #{:executor :judge :reporter}
                :worker  #{:executor :claimer}}))))
  (testing "unknown port key fails"
    (is (some? (ports.schema/validate-persona-ports
                {:broken #{:executor :bogus-port}})))))
