(ns hive-agent.kg.reconstructor.contract-test
  "hive-agent.kg.reconstructor: a golden over reconstruct-context on a seeded
   AtomStore (with and without a preset, at two budgets), and a trifecta over
   compression-stats."
  (:require [hive-agent.kg.reconstructor :as reconstructor]
            [hive-agent.kg.store :as store]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(defn- seeded-store []
  (let [s (store/create-store)]
    (store/add-node! s :file-state "File: a.clj (2 lines)\n(ns a)" 1 {:path "a.clj"})
    (store/add-node! s :reasoning "a.clj needs a fix" 2)
    (store/add-node! s :command-result "$ clojure -M:test\n3 failures" 2)
    (store/mark-turn-compressed! s)
    s))

(defn- project [messages]
  (mapv #(select-keys % [:role :content :cache/stable]) messages))

(deftest-golden reconstructed-context
  "test/golden/kg/reconstructor/reconstruct-context.edn"
  {:with-preset (project (reconstructor/reconstruct-context
                          (seeded-store) {:task "fix a.clj" :preset-content "Be terse." :turn 3}))
   :no-preset   (project (reconstructor/reconstruct-context
                          (seeded-store) {:task "fix a.clj" :turn 3 :token-budget 200}))
   :empty-store (project (reconstructor/reconstruct-context
                          (store/create-store) {:task "start"}))})

(def ^:private Messages
  [:vector {:max 6} [:map [:role [:enum "user" "assistant" "system"]]
                     [:content [:string {:max 200}]]]])

(deftrifecta-from-schema compression-stats
  hive-agent.kg.reconstructor/compression-stats
  {:in          [:cat Messages Messages]
   :out         [:map [:raw-tokens :int] [:compressed-tokens :int]
                 [:compression-ratio double?] [:tokens-saved :int]]
   ;; the subject divides exactly then converts, so compare within 1e-9
   :rel         (fn [_ {:keys [raw-tokens compressed-tokens compression-ratio tokens-saved]}]
                  (and (= tokens-saved (- raw-tokens compressed-tokens))
                       (if (pos? compressed-tokens)
                         (< (Math/abs (- compression-ratio (/ (double raw-tokens) compressed-tokens)))
                            1e-9)
                         (== 0.0 compression-ratio))))
   :golden-path "test/golden/kg/reconstructor/compression-stats.edn"
   :num-tests   200})
