(ns hive-agent.agents.definitions-property-test
  "Property-based tests for built-in agent definitions registry.

   Tests totality of resolve, structural invariants of the registry,
   and case-insensitive resolution semantics."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.generators.core :as hg]
            [hive-test.properties :refer [defprop-total]]
            [hive-agent.agents.definitions :as defs]))

;; =============================================================================
;; Property: resolve-agent-definition never throws for any string
;; =============================================================================

(defprop-total resolve-agent-definition-total
  defs/resolve-agent-definition
  (gen/one-of [hg/gen-non-blank-string
               (gen/return nil)
               (gen/return "")
               (gen/elements ["general-purpose" "explore" "plan" "verification"
                              "EXPLORE" "Plan" "nonexistent"
                              "GENERAL-PURPOSE" "VERIFICATION"])])
  {:num-tests 100})

;; =============================================================================
;; Property: get-built-in-agents returns exactly 4 definitions
;; =============================================================================

(defspec get-built-in-agents-count 1
  (prop/for-all [_ (gen/return nil)]
    (= 4 (count (defs/get-built-in-agents)))))

;; =============================================================================
;; Property: all built-in defs have required keys
;; =============================================================================

(defspec built-in-defs-have-required-keys 1
  (prop/for-all [_ (gen/return nil)]
    (every? (fn [d]
              (and (contains? d :agent-type)
                   (contains? d :description)
                   (contains? d :tools)
                   (contains? d :source)))
            (defs/get-built-in-agents))))

;; =============================================================================
;; Property: resolve is case-insensitive
;; =============================================================================

(defspec resolve-case-insensitive 50
  (prop/for-all [agent-type (gen/elements ["general-purpose" "explore"
                                           "plan" "verification"])]
    (let [upper (defs/resolve-agent-definition (.toUpperCase ^String agent-type))
          lower (defs/resolve-agent-definition (.toLowerCase ^String agent-type))
          mixed (defs/resolve-agent-definition
                  (apply str (map-indexed
                               (fn [i c]
                                 (if (even? i)
                                   (Character/toUpperCase ^char c)
                                   (Character/toLowerCase ^char c)))
                               agent-type)))]
      (and (some? upper) (some? lower) (some? mixed)
           (= upper lower mixed)))))
