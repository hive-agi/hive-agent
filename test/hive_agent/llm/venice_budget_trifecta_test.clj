(ns hive-agent.llm.venice-budget-trifecta-test
  "Completion budgets are bounded by both prompt size and a conservative
   Venice ceiling; another provider retains the request it was given."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.openrouter :as openrouter]))

(defn budget-case
  [{:keys [provider model requested window prompt]}]
  (openrouter/venice-output-budget
   {:max_tokens requested :context-window window}
   model {:provider provider}
   [{:role "user" :content (apply str (repeat prompt "x"))}]))

(def cases
  {"minimax-original-overflow" {:provider :venice :model "minimax-m27"
                                 :requested 512000 :window 524288 :prompt 12289}
   "long-prompt" {:provider :venice :model "minimax-m27"
                  :requested 16000 :window 12000 :prompt 18000}
   "other-venice" {:provider :venice :model "z-ai-glm-5-3-flash"
                   :requested 512000 :window nil :prompt 300}
   "other-provider" {:provider :groq :model "llama"
                     :requested 512000 :window 10000 :prompt 300}
   "no-request" {:provider :venice :model "minimax-m27"
                 :requested nil :window nil :prompt 300}})

(def gen-input
  (gen/let [requested (gen/choose 1 512000)
            prompt (gen/choose 0 20000)
            window (gen/elements [nil 12000 198000 524288])
            provider (gen/elements [:venice :groq])]
    {:provider provider :model "minimax-m27" :requested requested
     :window window :prompt prompt}))

(deftrifecta venice-budget
  hive-agent.llm.venice-budget-trifecta-test/budget-case
  {:golden-path "test/golden/llm/venice-budget.edn"
   :cases cases
   :gen gen-input
   :pred #(or (nil? %) (and (number? %) (pos? %) (<= % 512000)))
   :num-tests 80
   :mutations [["unbounded-output" (fn [{:keys [requested]}] requested)]
               ["fixed-zero" (fn [_] 0)]]})

(deftest long-prompt-reduces-the-budget
  (is (< (budget-case (get cases "long-prompt")) 16000)))
