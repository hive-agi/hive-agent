(ns hive-agent.core-test
  "hive-agent.core: the version golden, and the contract-coverage gate over
   hive-agent's root namespaces and hive-agent.agents (batch hive-agent-00)."
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [hive-agent.core :as core]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden version-pin
  "test/golden/core/version.edn"
  {:version (core/version)})

(deftest version-honours-its-contract
  (is (= (m/form (m/schema [:=> [:cat] [:string {:min 5}]]))
         (m/form (:schema (get-in (m/function-schemas) ['hive-agent.core 'version])))))
  (is (m/validate [:string {:min 5}] (core/version))))

;; =============================================================================
;; Coverage gate: every public fn of the root namespaces and of
;; hive-agent.agents carries an m/=> contract. hive-agent.ports defines no fn
;; (it re-exports protocol vars), so it adds nothing to the universe.
;; =============================================================================

(deftest-contract-coverage root-contract-coverage
  {:paths  ["src/hive_agent/agents"
            "src/hive_agent/addon.clj"
            "src/hive_agent/config.clj"
            "src/hive_agent/core.clj"
            "src/hive_agent/cost.clj"
            "src/hive_agent/init.clj"
            "src/hive_agent/persona.clj"
            "src/hive_agent/ports.clj"
            "src/hive_agent/reload_safe.clj"
            "src/hive_agent/state.clj"]
   :exempt {}})
