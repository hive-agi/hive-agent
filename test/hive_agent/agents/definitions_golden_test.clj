(ns hive-agent.agents.definitions-golden-test
  "Golden/characterization tests for built-in agent definitions.

   Pins the exact shape of each agent definition as EDN snapshots.
   Catches unintended changes to definitions during refactoring.
   Run with UPDATE_GOLDEN=true to regenerate after intentional changes."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-agent.agents.definitions :as defs]))

;; =============================================================================
;; Pin each of the 4 built-in agent definitions
;; =============================================================================

(deftest-golden general-purpose-definition-pin
  "test/golden/agents/general-purpose-definition.edn"
  defs/general-purpose-definition)

(deftest-golden explore-definition-pin
  "test/golden/agents/explore-definition.edn"
  defs/explore-definition)

(deftest-golden plan-definition-pin
  "test/golden/agents/plan-definition.edn"
  defs/plan-definition)

(deftest-golden verification-definition-pin
  "test/golden/agents/verification-definition.edn"
  defs/verification-definition)

;; =============================================================================
;; Pin the full list of agent-type strings
;; =============================================================================

(deftest-golden agent-type-strings-pin
  "test/golden/agents/agent-type-strings.edn"
  (mapv :agent-type (defs/get-built-in-agents)))

;; =============================================================================
;; Pin tool sets for explore and plan (regression guard for read-only)
;; =============================================================================

(deftest-golden explore-tools-pin
  "test/golden/agents/explore-tools.edn"
  (select-keys (defs/resolve-agent-definition "explore")
               [:tools :disallowed-tools]))

(deftest-golden plan-tools-pin
  "test/golden/agents/plan-tools.edn"
  (select-keys (defs/resolve-agent-definition "plan")
               [:tools :disallowed-tools]))
