(ns hive-agent.kg.reconstructor.budget
  "Token-budget constants and per-section allocation for KG reconstruction."
  (:require [malli.core :as m]))

(def ^:const default-reconstruction-budget
  "Default token budget for reconstructed context."
  6000)

(def ^:const budget-allocation
  "Budget allocation as fractions of total budget."
  {:system-prompt   0.25
   :file-states     0.30
   :reasoning-chain 0.25
   :tool-summaries  0.15
   :task-reminder   0.05})

(defn tokens-for
  "Calculate token budget for a section."
  [section total-budget]
  (int (* (get budget-allocation section 0.1) total-budget)))

(m/=> tokens-for
  ;; An unknown section gets 10%. The total is any number; `int` truncates.
  [:=> [:cat [:any {:gen/elements [:system-prompt :file-states :reasoning-chain
                                    :tool-summaries :task-reminder :unknown]}]
        [:int {:min 0 :max 1000000}]]
   :int])
