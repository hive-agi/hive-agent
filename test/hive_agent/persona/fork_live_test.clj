(ns hive-agent.persona.fork-live-test
  "Integration tests for `hive-agent.persona.fork-live`.

   Spins up a fresh in-memory store per test (through the test-support
   stub, NO-VENDOR-IN-TESTS), installs the fork schema, and drives the
   live fork pipeline end-to-end.

   Coverage:
     - `fork-and-persist!` round-trip: forked child shows up via
       `query-child-entry` with the expected fields.
     - `execute-fork!` called directly with the `:ok` of a pure fork
       produces a committed entry with a tx-report.
     - Terminal-parent fork is rejected at the pure stage; no write.
     - A store error is wrapped as `:persona.fork/transact-failed`.

   Never leaves DBs behind — the fixture releases + deletes on teardown."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-agent.persona :as persona]
            [hive-agent.persona.fork :as fork]
            [hive-agent.persona.fork-live :as fl]
            [hive-agent.state :as state]
            [hive-agent.test-support.mem-store :as ms]))

;; =============================================================================
;; Fixture — fresh in-memory Datahike conn per test
;; =============================================================================

(def ^:dynamic *conn* nil)

(defn- fresh-cfg []
  (ms/mem-config {:keep-history? true}))

(defn- with-fresh-db [f]
  (let [conn (ms/open! (fresh-cfg))]
    (try
      (fl/ensure-fork-schema! conn)
      (binding [*conn* conn]
        (f))
      (finally
        (ms/destroy! conn)))))

(use-fixtures :each with-fresh-db)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- root-parent
  ([] (root-parent "parent-p1"))
  ([id]
   (persona/persona :persona/root
                    {:id id :parent nil :state {:role :coordinator}})))

(defn- default-cfg []
  (persona/persona-config :config/default
                          {:budget {:tokens 100} :strategy :default}))

;; =============================================================================
;; Schema install is idempotent
;; =============================================================================

(deftest ensure-fork-schema-idempotent
  (testing "calling ensure-fork-schema! twice is a no-op on the second run"
    (let [same (fl/ensure-fork-schema! *conn*)]
      (is (= *conn* same))
      (let [same2 (fl/ensure-fork-schema! *conn*)]
        (is (= *conn* same2))))))

;; =============================================================================
;; fork-and-persist! round-trip
;; =============================================================================

(deftest fork-and-persist-round-trip
  (let [parent (root-parent)
        cfg    (default-cfg)
        res    (fl/fork-and-persist! *conn* parent cfg "child-c1")]
    (is (r/ok? res) (str "expected ok, got " (pr-str res)))
    (let [{:keys [child tx-report]} (:ok res)]
      (is (persona/persona? child))
      (is (= :persona/child (:adt/variant child)))
      (is (some? tx-report)))
    (let [entry (fl/query-child-entry *conn* "child-c1")]
      (is (some? entry) "child entry should be queryable by id")
      (is (= "child-c1"          (:entry/id entry)))
      (is (= :persona/child      (:entry/type entry)))
      (is (= "parent-p1"         (get entry fork/parent-ref-attr)))
      (is (string? (:entry/content entry)) "child persona is serialized via pr-str")
      (is (inst?   (:entry/created-at entry)))
      (is (inst?   (:entry/updated-at entry)))
      (is (false?  (:entry/deleted? entry))))))

;; =============================================================================
;; execute-fork! called directly on a pure :ok
;; =============================================================================

(deftest execute-fork-transacts-pure-result
  (let [parent (root-parent "parent-p2")
        cfg    (default-cfg)
        pure   (fork/fork parent cfg "child-c2")]
    (is (r/ok? pure))
    (let [res (fl/execute-fork! *conn* (:ok pure))]
      (is (r/ok? res))
      (let [{:keys [child tx-data tx-report]} (:ok res)]
        (is (= (:child (:ok pure)) child) "child passes through unchanged")
        (is (= (:tx-data (:ok pure)) tx-data) "tx-data passes through unchanged")
        (is (some? tx-report))
        (is (some? (fl/query-child-entry *conn* "child-c2")))))))

;; =============================================================================
;; Terminal-parent fork short-circuits (no transaction attempted)
;; =============================================================================

(deftest fork-terminal-parent-rejected-no-tx
  (let [term-state  (state/agent-state :done
                                       {:exit-code :completed :result nil})
        term-parent (persona/persona :persona/root
                                     {:id "parent-term"
                                      :parent nil
                                      :state  term-state})
        cfg         (default-cfg)
        res         (fl/fork-and-persist! *conn* term-parent cfg "child-never")]
    (is (r/err? res) (str "expected err, got " (pr-str res)))
    (is (nil? (fl/query-child-entry *conn* "child-never"))
        "no entry should have been transacted")))

;; =============================================================================
;; Datahike errors are wrapped as err Results
;; =============================================================================

(deftest execute-fork-wraps-datahike-error
  (testing "malformed tx-data (non-map element) raises and is wrapped"
    (let [bad-ok {:child   :doesnt-matter
                  :tx-data ["not-a-map"]}   ; datahike requires maps / vectors
          res    (fl/execute-fork! *conn* bad-ok)]
      (is (r/err? res))
      (is (= :persona.fork/transact-failed (:error res)))
      (is (contains? res :message))
      (is (contains? res :ex-class)))))

;; =============================================================================
;; Query returns nil for tombstoned entry
;; =============================================================================

(deftest query-nil-for-tombstoned-entry
  (let [parent (root-parent "parent-p3")
        cfg    (default-cfg)
        _      (fl/fork-and-persist! *conn* parent cfg "child-c3")]
    (is (some? (fl/query-child-entry *conn* "child-c3")))
    (ms/transact! *conn* {:tx-data [{:entry/id "child-c3"
                                     :entry/deleted? true}]})
    (is (nil? (fl/query-child-entry *conn* "child-c3"))
        "tombstoned entries should be filtered")))
