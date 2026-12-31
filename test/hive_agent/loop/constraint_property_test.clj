;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.constraint-property-test
  "Property test suite for the ConstraintCheck ADT and check-constraints dispatch.

   Regression target: a silent constraint-bypass bug where
     (cond
       ...
       (when-let [reason (check-constraints ...)] reason)
       (let [reason (check-constraints ...)] ...))

   was used as a cond predicate/body pair. `when-let` returned a TRUTHY
   reason keyword which cond then interpreted as its predicate slot — so
   the *next* clause became the body, re-running check-constraints (double
   eval), and any state-dependent check could be silently bypassed.

   This suite asserts:
   1. check-constraints returns a valid ConstraintCheck ADT value
   2. Every variant is observable (exhaustiveness)
   3. No bypass: a tripped max-turns / budget constraint is ALWAYS reported,
      not silently discarded
   4. adt-case dispatch is idempotent under repeated invocation (no hidden
      state, pure function)"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.loop.core :as core]
            [hive-dsl.adt :as adt]))

;; -----------------------------------------------------------------------------
;; Access private check-constraints via the-var lookup
;; -----------------------------------------------------------------------------

(def check-constraints*
  (deref (resolve 'hive-agent.loop.core/check-constraints)))

;; -----------------------------------------------------------------------------
;; ConstraintCheck ADT shape
;; -----------------------------------------------------------------------------

(deftest adt-registered
  (testing "ConstraintCheck ADT is registered with the expected closed variant set"
    (is (adt/type-registered? :ConstraintCheck))
    (is (= #{:constraint/ok :constraint/max-turns :constraint/budget-exceeded}
           (adt/type-variants :ConstraintCheck)))))

(deftest nil-constraints-atom-ok
  (testing "nil constraints-atom is a no-op: returns :constraint/ok"
    (let [res (check-constraints* nil 1 nil)]
      (is (adt/adt? res))
      (is (= :ConstraintCheck (adt/adt-type res)))
      (is (= :constraint/ok (adt/adt-variant res))))))

(deftest empty-constraints-ok
  (testing "empty constraints-atom returns :constraint/ok regardless of turn/cost"
    (let [ca   (atom {})
          cost (atom {:total-cost-usd 9999.0})]
      (is (= :constraint/ok
             (adt/adt-variant (check-constraints* ca 10 cost)))))))

;; -----------------------------------------------------------------------------
;; Max-turns: no bypass, correct payload
;; -----------------------------------------------------------------------------

(deftest max-turns-trip
  (testing "max-turns constraint trips and reports payload"
    (let [ca  (atom {:max-turns 3})
          res (check-constraints* ca 4 nil)]
      (is (= :constraint/max-turns (adt/adt-variant res)))
      (is (= 4 (:turn res)))
      (is (= 3 (:limit res))))))

(deftest max-turns-under-limit
  (testing "turn equal to or below the limit is :constraint/ok"
    (let [ca (atom {:max-turns 3})]
      (is (= :constraint/ok (adt/adt-variant (check-constraints* ca 1 nil))))
      (is (= :constraint/ok (adt/adt-variant (check-constraints* ca 2 nil))))
      (is (= :constraint/ok (adt/adt-variant (check-constraints* ca 3 nil)))))))

;; -----------------------------------------------------------------------------
;; Budget: no bypass, correct payload
;; -----------------------------------------------------------------------------

(deftest budget-trip
  (testing "max-cost-usd constraint trips and reports payload"
    (let [ca   (atom {:max-cost-usd 0.10})
          cost (atom {:total-cost-usd 0.25})
          res  (check-constraints* ca 1 cost)]
      (is (= :constraint/budget-exceeded (adt/adt-variant res)))
      (is (= 0.25 (:cost-usd res)))
      (is (= 0.10 (:limit res))))))

(deftest budget-under-limit
  (testing "cost at or under the budget is :constraint/ok"
    (let [ca   (atom {:max-cost-usd 1.0})
          cost (atom {:total-cost-usd 0.5})]
      (is (= :constraint/ok (adt/adt-variant (check-constraints* ca 1 cost)))))))

;; -----------------------------------------------------------------------------
;; No silent bypass: tripped constraints never return :constraint/ok
;; -----------------------------------------------------------------------------

(deftest no-silent-bypass-property
  (testing "for any tripped constraint, the ADT never returns :constraint/ok"
    ;; Property sweep over a small parameter space; deterministic, fast.
    (doseq [max-turns (range 1 10)
            turn      (range 1 20)]
      (let [ca  (atom {:max-turns max-turns})
            res (check-constraints* ca turn nil)
            var (adt/adt-variant res)]
        (if (> turn max-turns)
          (is (= :constraint/max-turns var)
              (format "expected max-turns trip for turn=%d limit=%d got=%s"
                      turn max-turns var))
          (is (= :constraint/ok var)
              (format "expected ok for turn=%d limit=%d got=%s"
                      turn max-turns var)))))
    (doseq [limit [0.01 0.10 1.0 5.0]
            spent [0.0  0.05 0.5  10.0]]
      (let [ca   (atom {:max-cost-usd limit})
            cost (atom {:total-cost-usd spent})
            res  (check-constraints* ca 1 cost)
            var  (adt/adt-variant res)]
        (if (> spent limit)
          (is (= :constraint/budget-exceeded var)
              (format "expected budget trip for spent=%s limit=%s got=%s"
                      spent limit var))
          (is (= :constraint/ok var)
              (format "expected ok for spent=%s limit=%s got=%s"
                      spent limit var)))))))

;; -----------------------------------------------------------------------------
;; Purity / idempotence: repeated calls with the same state yield same ADT
;; -----------------------------------------------------------------------------

(deftest idempotent
  (testing "check-constraints is pure under fixed state (no double-eval side effects)"
    (let [ca   (atom {:max-turns 3 :max-cost-usd 1.0})
          cost (atom {:total-cost-usd 0.5})
          r1   (check-constraints* ca 2 cost)
          r2   (check-constraints* ca 2 cost)
          r3   (check-constraints* ca 2 cost)]
      (is (= r1 r2 r3))
      (is (= :constraint/ok (adt/adt-variant r1))))))

;; -----------------------------------------------------------------------------
;; Priority: max-turns takes precedence over budget when both trip
;; -----------------------------------------------------------------------------

(deftest max-turns-precedence
  (testing "when both constraints trip, max-turns is reported first"
    (let [ca   (atom {:max-turns 2 :max-cost-usd 0.1})
          cost (atom {:total-cost-usd 5.0})
          res  (check-constraints* ca 10 cost)]
      (is (= :constraint/max-turns (adt/adt-variant res))))))
