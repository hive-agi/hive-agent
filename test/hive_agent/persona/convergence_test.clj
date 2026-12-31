(ns hive-agent.persona.convergence-test
  "Unit tests for hive-agent.persona.convergence — shape predicate,
   progress, converged?, any-failed?, and the pure `harvest` fold."
  (:require [clojure.test                  :refer [deftest testing is]]
            [hive-agent.persona            :as p]
            [hive-agent.persona.convergence :as c]
            [hive-dsl.result               :as r]))

;; =============================================================================
;; Fixture helpers — tiny builders that keep each test focused
;; =============================================================================

(defn- mk-parent
  ([] (mk-parent {:a 1}))
  ([state] (p/root :p/root state)))

(defn- mk-child
  "Spawn a child from parent via the public API so ids / :parent wiring
   match real usage."
  [parent child-id]
  (:ok (p/spawn parent
                (p/persona-config :config/default
                                  {:budget {} :strategy :default})
                child-id)))

(defn- ok-entry
  [parent child-id payload]
  {:child  (mk-child parent child-id)
   :result (p/merge-result :merge/ok {:payload payload})})

(defn- err-entry
  [parent child-id reason detail]
  {:child  (mk-child parent child-id)
   :result (p/merge-result :merge/err {:reason reason :detail detail})})

(defn- pending-entry
  [parent child-id]
  {:child  (mk-child parent child-id)
   :result nil})

;; =============================================================================
;; persona-tree?
;; =============================================================================

(deftest persona-tree?-accepts-valid
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry parent :p/c1 {:x 1})
                           (pending-entry parent :p/c2)]}]
    (is (c/persona-tree? tree))))

(deftest persona-tree?-accepts-empty-children
  (is (c/persona-tree? {:parent (mk-parent) :children []})))

(deftest persona-tree?-rejects-missing-keys
  (is (not (c/persona-tree? {:parent (mk-parent)})))
  (is (not (c/persona-tree? {:children []})))
  (is (not (c/persona-tree? nil)))
  (is (not (c/persona-tree? {}))))

(deftest persona-tree?-rejects-bad-parent
  (is (not (c/persona-tree? {:parent {:not :a-persona}
                             :children []}))))

(deftest persona-tree?-rejects-bad-child-entry
  (let [parent (mk-parent)]
    (testing "child entry missing :result key"
      (is (not (c/persona-tree? {:parent parent
                                 :children [{:child (mk-child parent :p/c1)}]}))))
    (testing "child entry with non-Persona :child"
      (is (not (c/persona-tree? {:parent parent
                                 :children [{:child {:not :a-persona}
                                             :result nil}]}))))
    (testing "child entry with :result that is neither nil nor MergeResult"
      (is (not (c/persona-tree? {:parent parent
                                 :children [{:child  (mk-child parent :p/c1)
                                             :result {:bogus 1}}]}))))
    (testing "child entry whose :child is a root, not a child variant"
      (is (not (c/persona-tree? {:parent parent
                                 :children [{:child  (p/root :p/c1 {})
                                             :result nil}]}))))))

;; =============================================================================
;; progress
;; =============================================================================

(deftest progress-mixed-counts
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry  parent :p/c1 {:a 1})
                           (ok-entry  parent :p/c2 {:b 2})
                           (err-entry parent :p/c3 :boom {:why :x})
                           (pending-entry parent :p/c4)
                           (pending-entry parent :p/c5)]}
        prog   (c/progress tree)]
    (is (= {:total 5 :ok 2 :err 1 :pending 2} prog))))

(deftest progress-empty-tree
  (is (= {:total 0 :ok 0 :err 0 :pending 0}
         (c/progress {:parent (mk-parent) :children []}))))

(deftest progress-malformed-returns-zeros
  (is (= {:total 0 :ok 0 :err 0 :pending 0} (c/progress nil)))
  (is (= {:total 0 :ok 0 :err 0 :pending 0} (c/progress {:bogus 1}))))

;; =============================================================================
;; converged?
;; =============================================================================

(deftest converged?-all-ok
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry parent :p/c1 {:a 1})
                           (ok-entry parent :p/c2 {:b 2})]}]
    (is (c/converged? tree))))

(deftest converged?-empty-children-is-vacuous-true
  (is (c/converged? {:parent (mk-parent) :children []})))

(deftest converged?-false-when-any-pending
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry parent :p/c1 {:a 1})
                           (pending-entry parent :p/c2)]}]
    (is (not (c/converged? tree)))))

(deftest converged?-false-when-any-err
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry  parent :p/c1 {:a 1})
                           (err-entry parent :p/c2 :boom {})]}]
    (is (not (c/converged? tree)))))

(deftest converged?-false-on-malformed
  (is (not (c/converged? nil)))
  (is (not (c/converged? {:bogus 1}))))

;; =============================================================================
;; any-failed?
;; =============================================================================

(deftest any-failed?-true-when-any-err
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry  parent :p/c1 {:a 1})
                           (err-entry parent :p/c2 :boom {})]}]
    (is (c/any-failed? tree))))

(deftest any-failed?-false-when-none
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry parent :p/c1 {:a 1})
                           (pending-entry parent :p/c2)]}]
    (is (not (c/any-failed? tree)))))

(deftest any-failed?-false-on-empty-or-malformed
  (is (not (c/any-failed? {:parent (mk-parent) :children []})))
  (is (not (c/any-failed? nil))))

;; =============================================================================
;; harvest — happy path
;; =============================================================================

(deftest harvest-happy-path-folds-every-payload
  (let [parent (mk-parent {:seed true})
        tree   {:parent   parent
                :children [(ok-entry parent :p/c1 {:a 1})
                           (ok-entry parent :p/c2 {:b 2})
                           (ok-entry parent :p/c3 {:c 3})]}
        res    (c/harvest tree)]
    (is (r/ok? res))
    (let [p' (:ok res)]
      (is (p/root? p'))
      (is (= {:seed true :a 1 :b 2 :c 3} (:state p'))
          "parent :state receives every child's payload keys"))))

(deftest harvest-empty-children-returns-parent-unchanged
  (let [parent (mk-parent)
        res    (c/harvest {:parent parent :children []})]
    (is (r/ok? res))
    (is (= parent (:ok res)))))

;; =============================================================================
;; harvest — not converged (pending / err) paths
;; =============================================================================

(deftest harvest-pending-returns-not-converged
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry parent :p/c1 {:a 1})
                           (pending-entry parent :p/c2)]}
        res    (c/harvest tree)]
    (is (r/err? res))
    (is (= :harvest/not-converged (:error res)))
    (is (= :pending (:reason res)))
    (is (= [:p/c2] (:pending res)))))

(deftest harvest-child-err-returns-not-converged
  (let [parent (mk-parent)
        tree   {:parent   parent
                :children [(ok-entry  parent :p/c1 {:a 1})
                           (err-entry parent :p/c2 :boom {:why :x})]}
        res    (c/harvest tree)]
    (is (r/err? res))
    (is (= :harvest/not-converged (:error res)))
    (is (= :child-failed (:reason res)))
    (is (= [:p/c2] (:failed res)))))

(deftest harvest-malformed-tree-returns-not-converged
  (let [res (c/harvest {:bogus 1})]
    (is (r/err? res))
    (is (= :harvest/not-converged (:error res)))
    (is (= :malformed-tree (:reason res)))))

;; =============================================================================
;; harvest — deterministic ordering (last child by sorted id wins)
;; =============================================================================

(deftest harvest-deterministic-last-id-wins
  (testing "two children with the same key in payload: larger-id child wins"
    (let [parent (mk-parent {})
          ;; :p/a < :p/z, so :p/z is visited last and overrides :k
          tree   {:parent   parent
                  :children [(ok-entry parent :p/z {:k :z-wins})
                             (ok-entry parent :p/a {:k :a-loses})]}
          res    (c/harvest tree)]
      (is (r/ok? res))
      (is (= :z-wins (:k (:state (:ok res))))))))

(deftest harvest-stable-regardless-of-input-order
  (testing "reversing the :children vector yields the same harvested state"
    (let [parent (mk-parent {})
          a      (ok-entry parent :p/a {:k :a :x 1})
          b      (ok-entry parent :p/b {:k :b :y 2})
          cc     (ok-entry parent :p/c {:k :c :z 3})
          res1   (c/harvest {:parent parent :children [a b cc]})
          res2   (c/harvest {:parent parent :children [cc b a]})]
      (is (r/ok? res1))
      (is (r/ok? res2))
      (is (= (:state (:ok res1)) (:state (:ok res2)))
          "sort-by-child-id makes ordering deterministic"))))

;; =============================================================================
;; harvest — custom merge-fn
;; =============================================================================

(deftest harvest-custom-merge-fn-sums-numerics
  (let [parent (mk-parent 10)
        tree   {:parent   parent
                :children [(ok-entry parent :p/c1 1)
                           (ok-entry parent :p/c2 2)
                           (ok-entry parent :p/c3 3)]}
        res    (c/harvest tree {:merge-fn +})]
    (is (r/ok? res))
    (is (= 16 (:state (:ok res)))
        "10 (seed) + 1 + 2 + 3 = 16 with + as the merge-fn")))

(deftest harvest-bad-combine-returns-bad-opts
  (let [parent (mk-parent)
        tree   {:parent parent :children []}
        res    (c/harvest tree {:combine :parallel})]
    (is (r/err? res))
    (is (= :harvest/bad-opts (:error res)))
    (is (= :unsupported-combine (:reason res)))))

(deftest harvest-never-throws-on-junk
  (testing "exotic inputs still yield Results"
    (is (r/err? (c/harvest nil)))
    (is (r/err? (c/harvest 42)))
    (is (r/err? (c/harvest "not-a-tree")))))
