;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.flow.reload
  "Carry the process-wide flow across a reload of hive-agent.flow.

   The flow lives in a defonce, so a reload keeps the value an earlier load
   built while the reloaded functions expect the keys this load's make-flow
   builds. A key the old value lacks then reaches code as nil: a flow built
   before :sub-queue-cap existed failed every subscribe! with an NPE from
   (int nil), and Carto Flow could not mount. `current!` swaps such a stale
   value for a fresh one, once.")

(defn stale?
  "True when FL lacks one of KEYS, the keys a flow this load builds carries."
  [fl keys]
  (not-every? #(contains? fl %) keys))

(defn current!
  "The flow the delay in var V holds. When it is stale against KEYS it is
   replaced, once, by (BUILD), and (ADOPT! fresh stale) runs for the one
   caller that replaced it. Every caller answers the replacement."
  [v keys build adopt!]
  (let [fl @@v]
    (if-not (stale? fl keys)
      fl
      (let [fresh (build)
            won? (volatile! false)]
        (alter-var-root v (fn [d]
                            (if (identical? @d fl)
                              (do (vreset! won? true) (delay fresh))
                              d)))
        (when @won? (adopt! fresh fl))
        @@v))))
