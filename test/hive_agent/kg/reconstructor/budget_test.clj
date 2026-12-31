(ns hive-agent.kg.reconstructor.budget-test
  "hive-agent.kg.reconstructor.budget/tokens-for: a trifecta from its contract,
   and the contract-coverage gate over hive-agent.kg and hive-agent.lifecycle
   (batch hive-agent-03)."
  (:require [hive-agent.kg.reconstructor.budget :as budget]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private Section
  [:enum :system-prompt :file-states :reasoning-chain :tool-summaries :task-reminder :unknown])

(deftrifecta-from-schema tokens-for
  hive-agent.kg.reconstructor.budget/tokens-for
  {:in          [:cat Section [:int {:min 100 :max 100000}]]
   :out         :int
   ;; spelled out: the section's fraction (10% when unknown) of the total,
   ;; truncated toward zero
   :rel         (fn [[section total] out]
                  (= out (int (* (get budget/budget-allocation section 0.1) total))))
   :golden-path "test/golden/kg/reconstructor/tokens-for.edn"
   :num-tests   200})

;; =============================================================================
;; Coverage gate for batch hive-agent-03: every public fn of hive-agent.kg.*
;; and hive-agent.lifecycle.* carries an m/=> contract.
;; =============================================================================

(deftest-contract-coverage kg-lifecycle-contract-coverage
  {:paths  ["src/hive_agent/kg" "src/hive_agent/lifecycle"]
   :exempt {}})
