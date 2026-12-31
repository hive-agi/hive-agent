(ns hive-agent.crdts.schema-test
  "Ties each CRDT's schema to the hand-rolled predicate it duplicated, and to
   the merge laws its property tests already assert.

   Each namespace carried an ad-hoc `gset?` / `lwwr?` shape check written next
   to a prose description of the same shape. Two statements of one type is the
   drift this sweep has been removing everywhere else; here the tests pin them
   together rather than deleting either, because the predicates are load-bearing
   guards inside the ops.

   The merge-law properties below are deliberately NOT a re-run of the existing
   per-CRDT suites — they check something those cannot: that the RESULT of a
   merge is still a well-formed value of the type."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.crdts.cdvcs :as cdvcs]
            [hive-agent.crdts.gset :as gset]
            [hive-agent.crdts.lwwr :as lwwr]
            [hive-agent.crdts.ormap :as ormap]
            [hive-agent.crdts.schema :as cs]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Constructors produce values of their own type
;; =============================================================================

(deftest constructors-conform
  (is (m/validate cs/GSet (gset/new-gset)))
  (is (m/validate cs/LwwRegister (lwwr/new-lwwr :node-a 0)))
  (is (m/validate cs/OrMap (ormap/new-ormap)))
  (is (m/validate cs/Cdvcs (cdvcs/new-cdvcs))))

;; =============================================================================
;; Schema and hand-rolled predicate agree
;; =============================================================================

(deftest schema-agrees-with-gset-predicate
  (testing "on well-formed values"
    (let [v (gset/new-gset)]
      (is (= (gset/gset? v) (m/validate cs/GSet v)))))

  (testing "on the shapes the predicate exists to reject"
    (doseq [bad [nil {} {:elements []} {:elements nil} "not-a-map" 42]]
      (is (= (boolean (gset/gset? bad)) (m/validate cs/GSet bad))
          (str "disagreement on " (pr-str bad))))))

(deftest schema-agrees-with-lwwr-predicate
  (testing "on a written register"
    (let [v (:ok (lwwr/write (lwwr/new-lwwr :n 0) 42))]
      (is (= (lwwr/lwwr? v) (m/validate cs/LwwRegister v)))))

  (testing "on malformed shapes"
    (doseq [bad [nil {} {:value 1} {:value 1 :ts "x" :node :n} 42]]
      (is (= (boolean (lwwr/lwwr? bad)) (m/validate cs/LwwRegister bad))
          (str "disagreement on " (pr-str bad))))))

;; =============================================================================
;; Merges stay well-formed — what the existing law tests cannot say
;; =============================================================================

(def ^:private gen-elems (gen/vector gen/small-integer 0 5))

(defn- gset-of [xs]
  (reduce (fn [s x] (:ok (gset/add s x))) (gset/new-gset) xs))

(defspec gset-merge-yields-a-gset 100
  (prop/for-all [a gen-elems
                 b gen-elems]
    (let [res (gset/merge-states (gset-of a) (gset-of b))]
      (and (r/ok? res)
           (m/validate cs/GSet (:ok res))
           (gset/gset? (:ok res))))))

(defspec lwwr-merge-yields-a-register 100
  (prop/for-all [av gen/small-integer
                 bv gen/small-integer]
    (let [a   (:ok (lwwr/write (lwwr/new-lwwr :a 0) av))
          b   (:ok (lwwr/write (lwwr/new-lwwr :b 0) bv))
          res (lwwr/merge-states a b)]
      (and (r/ok? res)
           (m/validate cs/LwwRegister (:ok res))
           (lwwr/lwwr? (:ok res))))))

(defspec ormap-merge-yields-an-ormap 60
  (prop/for-all [ks (gen/vector gen/keyword 0 3)]
    (let [a   (reduce (fn [mm k] (:ok (ormap/assoc mm k 1))) (ormap/new-ormap) ks)
          b   (ormap/new-ormap)
          res (ormap/merge-states a b)]
      (and (r/ok? res)
           (m/validate cs/OrMap (:ok res))))))

;; =============================================================================
;; A merge must refuse a mismatched pair — why there is no CrdtValue union
;; =============================================================================

(deftest merges-refuse-foreign-values
  (testing "a g-set merge rejects a register"
    (is (r/err? (gset/merge-states (gset/new-gset) (lwwr/new-lwwr :n 0)))))
  (testing "a register merge rejects a g-set"
    (is (r/err? (lwwr/merge-states (lwwr/new-lwwr :n 0) (gset/new-gset)))))
  (testing "and neither throws — every op returns a Result"
    (is (r/err? (gset/merge-states nil nil)))
    (is (r/err? (gset/add "not-a-gset" 1)))))

(deftest registry-resolves-crdt-schemas
  (doseq [k (keys cs/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))
