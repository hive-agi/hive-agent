(ns hive-agent.persona.fork-test
  "Unit tests for hive-agent.persona.fork — the pure half of T11.

   Coverage:
     - Happy path: root parent forks cleanly; result has child + tx-data.
     - Terminal parent: fork is rejected with the same err category that
       `persona/spawn` uses (:persona/spawn-denied, :reason :terminal).
     - Round-trip with persona/spawn: child in fork's ok-result equals
       the child that `persona/spawn` would have produced from the same
       inputs (fork adds tx-data but never diverges from spawn's semantic).
     - tx-data shape: vector of maps with the expected Datahike fields."
  (:require [clojure.test             :refer [deftest testing is]]
            [hive-agent.persona       :as p]
            [hive-agent.persona.fork  :as fork]
            [hive-agent.state         :as s]
            [hive-dsl.result          :as r])
  (:import  [java.util Date]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- mk-root []
  (p/root :p/root {:seed :ok}))

(defn- mk-cfg []
  (p/persona-config :config/default
                    {:budget {:turns 10} :strategy :default}))

;; =============================================================================
;; Happy path
;; =============================================================================

(deftest fork-happy-path
  (testing "fork of a root persona returns :ok with child + tx-data"
    (let [parent (mk-root)
          cfg    (mk-cfg)
          res    (fork/fork parent cfg :p/c1)]
      (is (r/ok? res))
      (let [{:keys [child tx-data]} (:ok res)]
        (is (p/child? child))
        (is (= :p/c1  (:id child)))
        (is (= :p/root (:parent child)))
        (is (= {:turns 10} (:budget child)))
        (is (vector? tx-data))
        (is (= 1 (count tx-data)))
        (let [tx (first tx-data)]
          (is (map? tx))
          (is (string? (:entry/id tx)))
          (is (= "p/c1" (:entry/id tx)))
          (is (= fork/child-entry-type (:entry/type tx)))
          (is (= :persona/child (:entry/type tx)))
          (is (= "p/root" (get tx fork/parent-ref-attr)))
          (is (instance? Date (:entry/created-at tx))
              ":entry/created-at is a java.util.Date")
          (is (instance? Date (:entry/updated-at tx)))
          (is (string? (:entry/content tx))
              ":entry/content holds the serialized child persona")
          (is (string? (:entry/source tx))
              ":entry/source holds the serialized PersonaConfig"))))))

;; =============================================================================
;; Terminal parent — delegated rejection
;; =============================================================================

(deftest fork-rejects-terminal-parent
  (testing "parent carrying a :done AgentState cannot fork"
    (let [parent (p/root :p/root
                         (s/agent-state :done {:exit-code :completed
                                               :result    nil}))
          cfg    (mk-cfg)
          res    (fork/fork parent cfg :p/c1)]
      (is (r/err? res))
      (is (= :persona/spawn-denied (:error res)))
      (is (= :terminal (:reason res)))))

  (testing "parent carrying an :error AgentState cannot fork"
    (let [parent (p/root :p/root
                         (s/agent-state :error {:err {:why :boom}}))
          cfg    (mk-cfg)
          res    (fork/fork parent cfg :p/c1)]
      (is (r/err? res))
      (is (= :persona/spawn-denied (:error res))))))

(deftest fork-rejects-invalid-parent-or-cfg
  (testing "invalid parent -> err (delegates to spawn)"
    (let [res (fork/fork {:not :a-persona} (mk-cfg) :p/c1)]
      (is (r/err? res))
      (is (= :persona/spawn-denied (:error res)))))
  (testing "invalid cfg -> err (delegates to spawn)"
    (let [res (fork/fork (mk-root) {:not :a-cfg} :p/c1)]
      (is (r/err? res))
      (is (= :persona/spawn-denied (:error res))))))

;; =============================================================================
;; Round-trip with persona/spawn
;; =============================================================================

(deftest fork-child-matches-spawn-child
  (testing "fork's :child equals persona/spawn's :ok for the same inputs"
    (let [parent  (mk-root)
          cfg     (mk-cfg)
          cid     :p/c1
          spawned (p/spawn parent cfg cid)
          forked  (fork/fork parent cfg cid)]
      (is (r/ok? spawned))
      (is (r/ok? forked))
      (is (= (:ok spawned) (:child (:ok forked)))
          "fork adds tx-data but does not diverge from spawn semantics"))))

;; =============================================================================
;; tx-data-for-fork helper
;; =============================================================================

(deftest tx-data-for-fork-shape
  (testing "tx-data-for-fork produces a one-element vector of Datahike maps"
    (let [parent (mk-root)
          cfg    (mk-cfg)
          child  (:ok (p/spawn parent cfg :p/c1))
          ts     (Date. 1700000000000)
          tx     (fork/tx-data-for-fork {:parent-id :p/root
                                         :child-id  :p/c1
                                         :child     child
                                         :config    cfg
                                         :ts        ts})]
      (is (vector? tx))
      (is (= 1 (count tx)))
      (let [e (first tx)]
        (is (map? e))
        (is (= "p/c1" (:entry/id e)))
        (is (= :persona/child (:entry/type e)))
        (is (= "p/root" (get e fork/parent-ref-attr)))
        (is (= ts (:entry/created-at e)))
        (is (= ts (:entry/updated-at e)))
        (is (false? (:entry/deleted? e)))))))

(deftest tx-data-for-fork-defaults-timestamp
  (testing "ts defaults to now when not supplied"
    (let [parent (mk-root)
          cfg    (mk-cfg)
          child  (:ok (p/spawn parent cfg :p/c1))
          before (Date.)
          tx     (fork/tx-data-for-fork {:parent-id :p/root
                                         :child-id  :p/c1
                                         :child     child
                                         :config    cfg})
          after  (Date.)
          e      (first tx)]
      (is (instance? Date (:entry/created-at e)))
      (is (not (.before ^Date (:entry/created-at e) before)))
      (is (not (.after  ^Date (:entry/created-at e) after))))))

(deftest fork-accepts-string-and-keyword-ids
  (testing "keyword id is coerced to string"
    (let [res (fork/fork (mk-root) (mk-cfg) :p/c1)]
      (is (r/ok? res))
      (is (= "p/c1" (:entry/id (first (:tx-data (:ok res))))))))
  (testing "string id is passed through"
    (let [res (fork/fork (mk-root) (mk-cfg) "child-uuid")]
      (is (r/ok? res))
      (is (= "child-uuid" (:entry/id (first (:tx-data (:ok res)))))))))
