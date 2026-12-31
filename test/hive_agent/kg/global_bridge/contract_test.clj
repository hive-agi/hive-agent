(ns hive-agent.kg.global-bridge.contract-test
  "hive-agent.kg.global-bridge/seed-from-global!: a golden over the degraded
   path (no global KG store is set in the test JVM), where nothing is seeded
   and the conversational store is left untouched."
  (:require [hive-agent.kg.global-bridge :as bridge]
            [hive-agent.kg.store :as store]
            [hive-test.golden :refer [deftest-golden]]))

(deftest-golden seeding-without-a-global-kg
  "test/golden/kg/global-bridge/degraded.edn"
  (let [s (store/create-store)]
    {:seeded       (bridge/seed-from-global! s {:task "t" :files ["src/a.clj"]})
     :seeded-empty (bridge/seed-from-global! s {})
     :nodes-after  (count (store/get-all-nodes s))}))
