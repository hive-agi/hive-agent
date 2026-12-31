(ns hive-agent.kg.priming.contract-test
  "hive-agent.kg.priming, hive-agent.kg.seed-resolver and
   hive-agent.kg.global-bridge: goldens over what each answers when the host's
   global KG and vector store are not mounted (their documented degraded path:
   requiring-resolve finds nothing live). Explicit ids still pass through."
  (:require [hive-agent.kg.global-bridge :as bridge]
            [hive-agent.kg.priming :as priming]
            [hive-agent.kg.seed-resolver :as resolver]
            [hive-agent.kg.store :as store]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private ids
  ["20260101000000-abcdef12" "20260101000000-abcdef12" "" "20260202000000-0011aabb"])

(deftest-golden degraded-answers
  "test/golden/kg/priming/degraded.edn"
  {:prime-no-seeds   (priming/prime-context {:task "t" :seeds []})
   :resolve-ids      (priming/resolve-seeds {:ids ids})
   :resolve-capped   (count (resolver/resolve-seeds {:ids (mapv #(str "id-" %) (range 30))}))
   :resolve-nothing  (resolver/resolve-seeds {})
   :seed-from-global (bridge/seed-from-global! (store/create-store) {:task "t" :files ["a.clj"]})})
