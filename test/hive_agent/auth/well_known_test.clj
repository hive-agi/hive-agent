;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.auth.well-known-test
  "well-known flow registry + (provider × policy) composition.

   Verifies:
     - Sugar registry has the four expected keys (claude-ai +
       claude-ai-inference-only + console + console-inference-only).
     - flow-config returns Result<flow-config> for each sugar key,
       with provider/policy/scopes/description fields populated.
     - Unknown sugar key surfaces :auth.flow/unknown.
     - resolve-explicit composes (provider, policy) directly and
       refuses unknown providers / non-ADT policies.
     - inference-only sugar resolves to a subset of the full sugar's
       scopes for the same provider — registry-level invariant,
       independent of scope-policy's own subset law."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.auth.scope-policy :as sp]
            [hive-agent.auth.well-known :as wk]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Registry shape
;; =============================================================================

(deftest flows-registry-has-four-sugar-keys
  (is (= #{:claude-ai
           :claude-ai-inference-only
           :console
           :console-inference-only}
         (set (keys wk/flows)))))

(deftest default-flow-is-registered
  (is (contains? wk/flows wk/default-flow))
  (is (= :claude-ai wk/default-flow)))

(deftest each-flow-config-has-required-fields
  (doseq [[k cfg] wk/flows]
    (testing (str k " has every contract field")
      (is (string? (:authorize-url cfg))   (str k " :authorize-url"))
      (is (string? (:token-url cfg))       (str k " :token-url"))
      (is (string? (:client-id cfg))       (str k " :client-id"))
      (is (vector? (:scopes cfg))          (str k " :scopes"))
      (is (string? (:description cfg))     (str k " :description"))
      (is (some? (:provider cfg))          (str k " :provider"))
      (is (some? (:policy cfg))            (str k " :policy ADT value"))
      (is (some? (:adt/variant (:policy cfg)))
          (str k " :policy is ScopePolicy ADT")))))

(deftest token-url-and-client-id-shared-across-flows
  (testing "Currently every flow shares Anthropic's token endpoint
            and Claude Code's public client id"
    (let [token-urls (set (map :token-url (vals wk/flows)))
          client-ids (set (map :client-id (vals wk/flows)))]
      (is (= 1 (count token-urls)))
      (is (= 1 (count client-ids)))
      (is (= wk/claude-token-url (first token-urls)))
      (is (= wk/claude-code-public-client-id (first client-ids))))))

;; =============================================================================
;; flow-config — sugar resolver
;; =============================================================================

(deftest flow-config-resolves-each-sugar-key
  (doseq [k (keys wk/flows)]
    (let [res (wk/flow-config k)]
      (is (r/ok? res) (str k " resolves to ok"))
      (is (= (get wk/flows k) (:ok res))))))

(deftest flow-config-rejects-unknown-key
  (let [res (wk/flow-config :nope)]
    (is (r/err? res))
    (is (= :auth.flow/unknown (:error res)))
    (is (= :nope (:flow res)))
    (is (vector? (:available res)))))

(deftest inference-only-sugar-narrows-to-single-scope
  (let [cfg (:ok (wk/flow-config :claude-ai-inference-only))]
    (is (= :scope/inference-only (:adt/variant (:policy cfg))))
    (is (= ["user:inference"] (:scopes cfg)))
    (is (= :claude-ai (:provider cfg)))))

(deftest console-inference-only-sugar-narrows-to-single-scope
  (let [cfg (:ok (wk/flow-config :console-inference-only))]
    (is (= :scope/inference-only (:adt/variant (:policy cfg))))
    (is (= ["user:inference"] (:scopes cfg)))
    (is (= :console (:provider cfg)))))

;; =============================================================================
;; Composition invariants
;; =============================================================================

(deftest inference-only-scopes-subset-of-full-per-provider
  (testing "Registry-level subset law: for every provider, the
            inference-only sugar's scopes are a strict subset of the
            full sugar's scopes."
    (doseq [provider [:claude-ai :console]]
      (let [full-key  provider
            inf-key   (keyword (str (name provider) "-inference-only"))
            full-cfg  (:ok (wk/flow-config full-key))
            inf-cfg   (:ok (wk/flow-config inf-key))
            full-set  (set (:scopes full-cfg))
            inf-set   (set (:scopes inf-cfg))]
        (is (set/subset? inf-set full-set)
            (str inf-key " ⊆ " full-key))
        (is (not= inf-set full-set)
            (str inf-key " ⊊ " full-key))))))

(deftest providers-keys-listed
  (is (= [:claude-ai :console] (sort (wk/providers-keys)))))

;; =============================================================================
;; resolve-explicit — explicit dimension API
;; =============================================================================

(deftest resolve-explicit-composes-provider-times-policy
  (testing "Direct (provider, policy) → flow-config"
    (let [res (wk/resolve-explicit {:provider :claude-ai :policy sp/full})]
      (is (r/ok? res))
      (is (= :claude-ai (:provider (:ok res))))
      (is (= 3 (count (:scopes (:ok res)))))))
  (testing "Custom policy with arbitrary scope vector"
    (let [custom (sp/scope-policy :scope/custom {:scopes ["x:1" "y:2"]})
          res    (wk/resolve-explicit {:provider :console :policy custom})]
      (is (r/ok? res))
      (is (= ["x:1" "y:2"] (:scopes (:ok res))))
      (is (= :console (:provider (:ok res)))))))

(deftest resolve-explicit-rejects-unknown-provider
  (let [res (wk/resolve-explicit {:provider :nope :policy sp/full})]
    (is (r/err? res))
    (is (= :auth.provider/unknown (:error res)))
    (is (= [:claude-ai :console] (sort (:available res))))))

(deftest resolve-explicit-rejects-non-adt-policy
  (let [res (wk/resolve-explicit {:provider :claude-ai :policy {:not :an-adt}})]
    (is (r/err? res))
    (is (= :auth.policy/invalid (:error res)))))

;; =============================================================================
;; Property — round-trip via sugar AND explicit
;; =============================================================================

(def ^:private gen-stateless-policy
  (gen/one-of [(gen/return sp/full) (gen/return sp/inference-only)]))

(def ^:private gen-provider
  (gen/elements [:claude-ai :console]))

(defspec resolve-explicit-matches-corresponding-sugar 50
  (prop/for-all [provider gen-provider
                 policy   gen-stateless-policy]
                (let [explicit-cfg (:ok (wk/resolve-explicit
                                          {:provider provider :policy policy}))
                      sugar-key    (case (:adt/variant policy)
                                     :scope/full           provider
                                     :scope/inference-only (keyword
                                                             (str (name provider)
                                                                  "-inference-only")))
                      sugar-cfg    (:ok (wk/flow-config sugar-key))]
                  (= (dissoc explicit-cfg :policy)
                     (dissoc sugar-cfg :policy)))))
