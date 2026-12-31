(ns hive-agent.swarm.owner-liveness-test
  "hive-agent's IOwnerLiveness (hive-spi.worktree) over the swarm registry and
   the park lineage. A parked ling is never
   :dead: a ling whose own row is terminated answers :parked while an awaiter
   it owns is pending, and :live once a successor (<id>-w-<await>-<n>,
   <id>-r<n>) runs. Before this adapter the slot held only the Noop (or
   hive-mcp's coordinator adapter), so every ling read :unknown."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.swarm.owner-liveness :as ol]
            [hive-spi.worktree :as wt]
            [hive-spi.worktree.registry :as wreg]))

(defn- restore-slot [f]
  (let [had? (wreg/liveness-set?)
        old  (wreg/get-liveness)]
    (try (f)
         (finally (if had? (wreg/set-liveness! old) (wreg/clear-liveness!))))))

(use-fixtures :each restore-slot)

(def ^:private rows
  [{:slave/id "ling-live"  :slave/status :working}
   {:slave/id "ling-idle"  :slave/status :idle}
   {:slave/id "ling-dead"  :slave/status :terminated}
   {:slave/id "ling-park"  :slave/status :terminated}
   {:slave/id "ling-res"   :slave/status :terminated}
   {:slave/id "ling-res-w-abcd1234-1" :slave/status :working}
   {:slave/id "ling-chain" :slave/status :terminated}
   {:slave/id "ling-chain-w-aaaa0000-1" :slave/status :terminated}
   {:slave/id "ling-chain-w-aaaa0000-1-r1" :slave/status "idle"}
   {:slave/id "ling-gone"  :slave/status :killed}
   {:slave/id "ling-gone-w-bbbb1111-1" :slave/status :zombie}])

(def ^:private awaiters
  [{:id "aw-1" :status :pending :owner {:ling-id "ling-park"}}
   {:id "aw-2" :status :fired   :owner {:ling-id "ling-dead"}}
   {:id "aw-3" :status :armed   :owner {:ling-id "ling-gone-w-bbbb1111-1"}}])

(def ^:private ports
  {:slaves    (constantly rows)
   :awaiters  (constantly awaiters)
   :live-run? #{"ling-idle"}})

(defn- prev-answering [m]
  (reify wt/IOwnerLiveness
    (owner-status [_ owner] (get m owner :unknown))))

(defn- status [owner]
  (wt/owner-status (ol/liveness ports wreg/noop-liveness) owner))

;; ---------------------------------------------------------------------------
;; Registry rows and the park lineage
;; ---------------------------------------------------------------------------

(deftest a-row-answers-its-own-status
  (is (= :live (status "ling-live")))
  (is (= :live (status "ling-idle")) "an idle row is a ling that is still registered")
  (is (= :dead (status "ling-dead")) "terminated, no awaiter, no successor")
  (is (= :unknown (status "ling-never-registered"))))

(deftest a-parked-ling-is-never-dead
  (testing "terminated row, a pending awaiter it owns, successor not yet spawned"
    (is (= :parked (status "ling-park"))))
  (testing "an awaiter of a successor also keeps the lineage parked"
    (is (= :parked (status "ling-gone"))
        "the successor parked again; its row says zombie, its awaiter is armed"))
  (testing "a fired awaiter is no park"
    (is (= :dead (status "ling-dead")))))

(deftest a-resumed-ling-is-live
  (is (= :live (status "ling-res"))
      "own row terminated, successor <id>-w-<await>-<n> running")
  (is (= :live (status "ling-chain"))
      "a chain of resumes: the newest link runs")
  (is (= :live (status "ling-res-w-abcd1234-1")) "the successor itself"))

(deftest a-registry-that-throws-is-unknown
  (let [impl (ol/liveness {:slaves #(throw (ex-info "ds down" {}))
                           :awaiters (constantly [])
                           :live-run? (constantly false)}
                          wreg/noop-liveness)]
    (is (= :unknown (wt/owner-status impl "ling-live")))
    (is (every? :ok? (wt/conformance impl)))))

(deftest awaiters-that-throw-do-not-make-a-ling-dead
  (let [impl (ol/liveness (assoc ports :awaiters #(throw (ex-info "x" {})))
                          wreg/noop-liveness)]
    (is (= :unknown (wt/owner-status impl "ling-park"))
        "cannot tell whether it parked, so not dead")
    (is (= :live (wt/owner-status impl "ling-live")))))

;; ---------------------------------------------------------------------------
;; The contract's cases, with the lineage fixtures
;; ---------------------------------------------------------------------------

(deftest the-adapter-conforms
  (let [impl    (ol/liveness ports wreg/noop-liveness)
        results (wt/conformance impl {:live "ling-live" :parked "ling-park" :dead "ling-dead"})]
    (is (every? :ok? results) (pr-str (remove :ok? results)))
    (is (= 7 (count results)))))

(deftest the-resumed-case-the-contract-cannot-see
  ;; Review nit N1 of 20261207135927-44c3fd0b: a lineage-blind adapter passes
  ;; every conformance case. The resumed owner, used as the :live fixture,
  ;; is what catches it.
  (let [results (wt/conformance (ol/liveness ports wreg/noop-liveness)
                                {:live "ling-res"})]
    (is (every? :ok? results) (pr-str (remove :ok? results)))))

;; ---------------------------------------------------------------------------
;; Composition with the adapter installed before it
;; ---------------------------------------------------------------------------

(deftest owners-it-cannot-answer-go-to-the-previous-adapter
  (let [prev (prev-answering {"coordinator:aaaa1111" :live "ling-elsewhere" :dead})
        impl (ol/liveness ports prev)]
    (is (= :live (wt/owner-status impl "coordinator:aaaa1111"))
        "a coordinator is hive-mcp's to answer")
    (is (= :dead (wt/owner-status impl "ling-elsewhere"))
        "a ling this registry never saw")
    (is (= :parked (wt/owner-status impl "ling-park")))
    (is (= :unknown (wt/owner-status (ol/liveness ports (prev-answering {"x" :gone})) "x"))
        "a foreign answer from the previous adapter is :unknown")))

(deftest install-composes-and-does-not-stack
  (wreg/set-liveness! (prev-answering {"coordinator:aaaa1111" :live}))
  (ol/install! ports)
  (ol/install! ports)
  (is (ol/adapter? (wreg/get-liveness)))
  (is (not (ol/adapter? (:prev (wreg/get-liveness)))))
  (is (= :parked (wreg/owner-status "ling-park")))
  (is (= :live (wreg/owner-status "coordinator:aaaa1111")))
  (testing "uninstall puts back what was there before"
    (ol/uninstall!)
    (is (not (ol/adapter? (wreg/get-liveness))))
    (is (= :live (wreg/owner-status "coordinator:aaaa1111")))
    (is (= :unknown (wreg/owner-status "ling-park")))))

;; ---------------------------------------------------------------------------
;; Composition with hive-mcp's coordinator adapter, in both install orders
;; (review of PR 320, findings F1 and F2)
;; ---------------------------------------------------------------------------

(defrecord CoordinatorStub [answers prev]
  wt/IOwnerLiveness
  (owner-status [_ owner]
    (let [own (get answers owner :unknown)]
      (if (= :unknown own)
        (if prev (wt/owner-status prev owner) :unknown)
        own))))

(defn- install-coordinator-stub! [answers]
  (wreg/set-liveness! (->CoordinatorStub answers (wreg/get-liveness))))

(def ^:private coordinator-answers
  {"coordinator:aaaa1111" :dead
   "coordinator:bbbb2222" :dead
   "coordinator:cccc3333" :live})

(def ^:private composed-rows
  (into rows
        [{:slave/id "coordinator:aaaa1111" :slave/status :idle}
         {:slave/id "coordinator:cccc3333" :slave/status :zombie}]))

(def ^:private composed-ports
  (assoc ports
         :slaves (constantly composed-rows)
         :awaiters (constantly (conj awaiters {:id "aw-c" :status :armed
                                               :owner {:ling-id "coordinator:bbbb2222"}}))))

(def ^:private owners
  ["coordinator:aaaa1111" "coordinator:bbbb2222" "coordinator:cccc3333"
   "ling-live" "ling-park" "ling-dead" "ling-res" "ling-never-registered"])

(def ^:private expected
  {"coordinator:aaaa1111" :dead
   "coordinator:bbbb2222" :dead
   "coordinator:cccc3333" :live
   "ling-live" :live
   "ling-park" :parked
   "ling-dead" :dead
   "ling-res" :live
   "ling-never-registered" :unknown})

(defn- answers [] (into {} (map (juxt identity wreg/owner-status)) owners))

(defn- chain [x] (take-while some? (iterate :prev x)))

(defn- ling-adapters [] (count (filter ol/adapter? (chain (wreg/get-liveness)))))

(deftest order-a-coordinators-are-asked-of-the-coordinator-adapter
  (testing "hive-mcp installed first, hive-agent outer (the design's order)"
    (wreg/clear-liveness!)
    (install-coordinator-stub! coordinator-answers)
    (ol/install! composed-ports)
    (is (= expected (answers))
        "a coordinator row or awaiter in the swarm registry never answers for a coordinator")))

(deftest order-b-gives-the-same-answers
  (testing "hive-agent installed first, hive-mcp outer"
    (wreg/clear-liveness!)
    (ol/install! composed-ports)
    (install-coordinator-stub! coordinator-answers)
    (is (= expected (answers)))))

(deftest a-re-install-under-another-adapter-does-not-stack
  (wreg/clear-liveness!)
  (ol/install! composed-ports)
  (install-coordinator-stub! coordinator-answers)
  (ol/install! composed-ports)
  (is (= 1 (ling-adapters)) (pr-str (map type (chain (wreg/get-liveness)))))
  (is (instance? CoordinatorStub (wreg/get-liveness)) "the outer adapter stays on top")
  (is (= expected (answers))))

(deftest uninstall-under-another-adapter-takes-it-out
  (wreg/clear-liveness!)
  (ol/install! composed-ports)
  (install-coordinator-stub! coordinator-answers)
  (ol/uninstall!)
  (is (zero? (ling-adapters)) (pr-str (map type (chain (wreg/get-liveness)))))
  (is (instance? CoordinatorStub (wreg/get-liveness)))
  (is (= :dead (wreg/owner-status "coordinator:aaaa1111")))
  (is (= :unknown (wreg/owner-status "ling-park"))))
