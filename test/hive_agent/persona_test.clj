(ns hive-agent.persona-test
  "Unit tests for hive-agent.persona — Persona/PersonaConfig/MergeResult ADTs
   and the pure spawn / merge-back functions.

   Coverage:
     - Construction smoke: every variant produces a valid ADT value.
     - spawn happy path: child carries :parent = (:id parent) and :id = child-id.
     - spawn edge: parent in a terminal AgentState -> err :persona/spawn-denied.
     - merge-back :merge/ok: payload keys end up in parent :state.
     - merge-back :merge/err: err Result with :persona/merge-failed."
  (:require [clojure.test     :refer [deftest testing is]]
            [hive-agent.persona :as p]
            [hive-agent.state   :as s]
            [hive-dsl.adt       :as adt]
            [hive-dsl.result    :as r]))

;; =============================================================================
;; Construction smoke
;; =============================================================================

(deftest persona-variants-construct
  (testing "Persona root / child"
    (let [rt (p/persona :persona/root
                        {:id :p/root :parent nil :state {:k :v}})
          ch (p/persona :persona/child
                        {:id :p/c1 :parent :p/root
                         :state {:k :v}
                         :budget {:turns 10}})]
      (is (p/persona? rt))
      (is (p/persona? ch))
      (is (= :Persona (:adt/type rt)))
      (is (= :Persona (:adt/type ch)))
      (is (p/root?  rt))
      (is (p/child? ch)))))

(deftest persona-config-variants-construct
  (testing "PersonaConfig default"
    (let [c (p/persona-config :config/default
                              {:budget {:turns 5} :strategy :default})]
      (is (p/persona-config? c))
      (is (= :PersonaConfig (:adt/type c))))))

(deftest merge-result-variants-construct
  (testing "MergeResult ok / err"
    (let [mok (p/merge-result :merge/ok  {:payload {:k :v}})
          mer (p/merge-result :merge/err {:reason :x :detail {}})]
      (is (p/merge-result? mok))
      (is (p/merge-result? mer)))))

;; =============================================================================
;; spawn happy path
;; =============================================================================

(deftest spawn-happy-path
  (let [parent (p/root :p/root {:k 1})
        cfg    (p/persona-config :config/default
                                 {:budget {:turns 10} :strategy :default})
        res    (p/spawn parent cfg :p/c1)]
    (is (r/ok? res))
    (let [child (:ok res)]
      (is (p/child? child))
      (is (= :p/c1  (:id child)))
      (is (= :p/root (:parent child)))
      (is (= {:turns 10} (:budget child)))
      (is (= {:k 1} (:state child)) "child inherits parent :state snapshot"))))

;; =============================================================================
;; spawn edge — terminal parent state is rejected
;; =============================================================================

(deftest spawn-rejects-terminal-parent
  (testing "parent carrying a :done AgentState cannot spawn"
    (let [parent (p/root :p/root
                         (s/agent-state :done {:exit-code :completed
                                               :result    nil}))
          cfg    (p/persona-config :config/default
                                   {:budget {} :strategy :default})
          res    (p/spawn parent cfg :p/c1)]
      (is (r/err? res))
      (is (= :persona/spawn-denied (:error res)))
      (is (= :terminal (:reason res)))))

  (testing "parent with nil id is accepted — spawn is agnostic to id shape"
    (let [parent (p/root nil {:seed :ok})
          cfg    (p/persona-config :config/default
                                   {:budget {} :strategy :default})
          res    (p/spawn parent cfg :p/c1)]
      (is (r/ok? res))
      (is (nil? (:parent (:ok res)))))))

;; =============================================================================
;; merge-back :merge/ok
;; =============================================================================

(deftest merge-back-ok-folds-payload
  (let [parent (p/root :p/root {:a 1})
        child  (:ok (p/spawn parent
                             (p/persona-config :config/default
                                               {:budget    {}
                                                :strategy :default})
                             :p/c1))
        ok-res (p/merge-result :merge/ok {:payload {:b 2}})
        res    (p/merge-back parent child ok-res)]
    (is (r/ok? res))
    (let [p' (:ok res)]
      (is (p/root? p'))
      (is (= {:a 1 :b 2} (:state p'))
          "payload keys are folded into parent :state via default map merge"))))

(deftest merge-back-ok-non-map-state-is-identity
  (testing "when parent :state is not a map, default merge-fn is identity"
    (let [parent (p/root :p/root :scalar-state)
          child  (:ok (p/spawn parent
                               (p/persona-config :config/default
                                                 {:budget {} :strategy :default})
                               :p/c1))
          res    (p/merge-back parent child
                               (p/merge-result :merge/ok {:payload {:b 2}}))]
      (is (r/ok? res))
      (is (= :scalar-state (:state (:ok res)))))))

(deftest merge-back-ok-custom-merge-fn
  (testing "caller-supplied merge-fn is honored"
    (let [parent (p/root :p/root 10)
          child  (:ok (p/spawn parent
                               (p/persona-config :config/default
                                                 {:budget {} :strategy :default})
                               :p/c1))
          res    (p/merge-back parent child
                               (p/merge-result :merge/ok {:payload 5})
                               +)]
      (is (r/ok? res))
      (is (= 15 (:state (:ok res)))))))

;; =============================================================================
;; merge-back :merge/err
;; =============================================================================

(deftest merge-back-err-propagates
  (let [parent (p/root :p/root {:a 1})
        child  (:ok (p/spawn parent
                             (p/persona-config :config/default
                                               {:budget {} :strategy :default})
                             :p/c1))
        mr     (p/merge-result :merge/err {:reason :budget-blown
                                           :detail {:over 100}})
        res    (p/merge-back parent child mr)]
    (is (r/err? res))
    (is (= :persona/merge-failed (:error res)))
    (is (= :p/c1 (:child-id res)))
    (is (= :budget-blown (:reason res)))
    (is (= {:over 100} (:detail res)))))

(deftest merge-back-invalid-args-return-err
  (testing "non-persona parent -> err"
    (let [res (p/merge-back {:not :a-persona}
                            (p/root :p/c1 {})
                            (p/merge-result :merge/ok {:payload {}}))]
      (is (r/err? res))
      (is (= :persona/merge-failed (:error res)))))
  (testing "non-MergeResult value -> err"
    (let [res (p/merge-back (p/root :p/root {})
                            (p/root :p/c1 {})
                            {:not :a-merge-result})]
      (is (r/err? res))
      (is (= :persona/merge-failed (:error res))))))
