;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.auth.scope-policy-test
  "ScopePolicy ADT — Layer-1 pure tests.

   Trifecta:
     Unit       — variant construction, scopes-for canonical cases
     Property   — totality (defprop-total), invariants
     Structural — inference-only ⊊ full (subset law); custom round-trip"
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.properties :refer [defprop-total]]
            [hive-agent.auth.scope-policy :as sp]))

;; =============================================================================
;; Generators
;; =============================================================================

(def ^:private gen-custom-scopes
  "Non-empty vector of 1..5 alphanumeric scope strings."
  (gen/such-that not-empty
                 (gen/vector
                  (gen/such-that (complement empty?) gen/string-alphanumeric)
                  1 5)))

(def ^:private gen-policy
  "Generator over all three ScopePolicy variants."
  (gen/one-of
   [(gen/return sp/full)
    (gen/return sp/inference-only)
    (gen/fmap (fn [vs] (sp/scope-policy :scope/custom {:scopes vs}))
              gen-custom-scopes)]))

;; =============================================================================
;; Unit
;; =============================================================================

(deftest adt-variants-construct-and-tag
  (testing "Each variant constructs and reports its keyword"
    (is (= :scope/full           (sp/policy-keyword sp/full)))
    (is (= :scope/inference-only (sp/policy-keyword sp/inference-only)))
    (is (= :scope/custom
           (sp/policy-keyword (sp/scope-policy :scope/custom {:scopes ["a"]}))))))

(deftest scopes-for-canonical-cases
  (testing ":scope/full has the three Claude Code scopes"
    (let [v (sp/scopes-for sp/full)]
      (is (= 3 (count v)))
      (is (some #{"org:create_api_key"} v))
      (is (some #{"user:profile"} v))
      (is (some #{"user:inference"} v))))
  (testing ":scope/inference-only is exactly [user:inference]"
    (is (= ["user:inference"] (sp/scopes-for sp/inference-only))))
  (testing ":scope/custom round-trips its input"
    (let [vs ["x:1" "y:2" "z:3"]]
      (is (= vs (sp/scopes-for (sp/scope-policy :scope/custom {:scopes vs})))))))

(deftest stateless-policies-cover-stateless-variants
  (testing "Sentinel vector lists exactly the two stateless variants"
    (is (= #{:scope/full :scope/inference-only}
           (set (map sp/policy-keyword sp/stateless-policies))))))

;; =============================================================================
;; Property — totality
;; =============================================================================

(defprop-total scopes-for-total sp/scopes-for gen-policy)

(defprop-total policy-keyword-total sp/policy-keyword gen-policy)

;; =============================================================================
;; Property — invariants
;; =============================================================================

(defspec scopes-for-yields-non-empty-string-vec 100
  (prop/for-all [p gen-policy]
                (let [v (sp/scopes-for p)]
                  (and (sequential? v)
                       (seq v)
                       (every? string? v)
                       (every? (complement empty?) v)))))

(defspec inference-only-strict-subset-of-full 25
  (prop/for-all [_ (gen/return :draw)]
                (let [full      (set (sp/scopes-for sp/full))
                      inference (set (sp/scopes-for sp/inference-only))]
                  (and (set/subset? inference full)
                       (not= inference full)))))

(defspec custom-policy-roundtrips 100
  (prop/for-all [vs gen-custom-scopes]
                (= (vec vs)
                   (sp/scopes-for (sp/scope-policy :scope/custom {:scopes vs})))))

(defspec policy-keyword-matches-construction 100
  (prop/for-all [p gen-policy]
                (#{:scope/full :scope/inference-only :scope/custom}
                 (sp/policy-keyword p))))
