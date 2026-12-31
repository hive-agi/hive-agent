(ns hive-agent.kg.seed-resolver.contract-test
  "hive-agent.kg.seed-resolver/resolve-seeds: a trifecta over explicit ids
   (tags and task left empty, so no host vector store is reached)."
  (:require [clojure.string :as str]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private Ids
  [:vector {:max 30} [:maybe [:string {:gen/elements ["a" "b" "c" "" "d" "e"]}]]])

(deftrifecta-from-schema resolve-explicit-ids
  hive-agent.kg.seed-resolver/resolve-seeds
  {:in          [:map [:ids Ids]]
   :out         [:vector {:max 20} :string]
   ;; nil and blank ids are dropped, the rest kept in first-seen order without
   ;; duplicates, capped at 20
   :rel         (fn [{:keys [ids]} out]
                  (= out (->> ids (remove nil?) (remove str/blank?) distinct (take 20) vec)))
   :golden-path "test/golden/kg/seed-resolver/explicit-ids.edn"
   :num-tests   200})
