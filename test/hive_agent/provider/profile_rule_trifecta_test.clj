;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.profile-rule-trifecta-test
  "Trifectas for the shared-profile rule, read from the vendor table's
   :profile-required? route flag: wave/profile-refusal over resolved members
   and planner/shared-profile-refusal over unrouted ones."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.swarm.planner :as planner]
            [hive-test.trifecta :refer [deftrifecta]]))

(def t vendors/seed-table)

(def unflagged
  "The seed table with no route flagged :profile-required?."
  (update-vals t (fn [e] (update e :routes update-vals #(dissoc % :profile-required?)))))

(defn- refusal? [x]
  (or (nil? x)
      (and (= :wave/anthropic-no-profile (:error x))
           (vector? (:offenders x))
           (every? nat-int? (:offenders x)))))

;;; ------------------------------------------------------- wave/profile-refusal

(defn- on [v s] {:provider/ref (ref/->ref v s)})

(def resolved
  {:direct-no-profile [(on :anthropic :substrate/oauth-direct)]
   :direct-profile    [(assoc (on :anthropic :substrate/oauth-direct) :profile "work")]
   :direct-allowed    [(assoc (on :anthropic :substrate/oauth-direct) :allow-shared-profile? true)]
   :cli               [(on :anthropic :substrate/oauth)]
   :key               [(on :anthropic :substrate/key)]
   :kimi-direct       [(on :moonshot :substrate/oauth-direct)]
   :mixed             [(assoc (on :anthropic :substrate/oauth-direct) :profile "a")
                       (on :anthropic :substrate/oauth-direct)
                       (on :openai :substrate/oauth-direct)
                       (on :anthropic :substrate/oauth-direct)]
   :empty             []})

(defn wave-rule
  "profile-refusal over the seed table."
  [members]
  (pwave/profile-refusal t members))

(defn- flag-ignored [members] (pwave/profile-refusal unflagged members))

(defn- profile-ignored [members]
  (pwave/profile-refusal t (mapv #(dissoc % :profile) members)))

(deftrifecta wave-profile-refusal
  hive-agent.provider.profile-rule-trifecta-test/wave-rule
  {:golden-path "test/golden/provider/wave-profile-refusal.edn"
   :cases       resolved
   :gen         (gen/elements (vals resolved))
   :pred        refusal?
   :num-tests   50
   :mutations   [["flag-ignored"    flag-ignored]
                 ["profile-ignored" profile-ignored]]})

;;; ---------------------------------------------- planner/shared-profile-refusal

(def planned
  {:anthropic-no-profile [{:provider :anthropic}]
   :anthropic-profile    [{:provider :anthropic :profile "work"}]
   :anthropic-allowed    [{:provider :anthropic :allow-shared-profile? true}]
   :anthropic-routed     [{:provider :anthropic
                           :provider/ref (ref/->ref :anthropic :substrate/oauth-direct)}]
   :claude-cli           [{:provider :claude}]
   :kimi                 [{:provider :kimi}]
   :mixed                [{:provider :kimi} {:provider :anthropic} {:provider :anthropic :profile "p"}
                          {:provider :anthropic}]})

(defn planner-rule
  "shared-profile-refusal over the seed table."
  [members]
  (planner/shared-profile-refusal t members))

(defn- routed-judged [members]
  (planner/shared-profile-refusal t (mapv #(dissoc % :provider/ref) members)))

(defn- planner-flag-ignored [members] (planner/shared-profile-refusal unflagged members))

(deftrifecta planner-shared-profile-refusal
  hive-agent.provider.profile-rule-trifecta-test/planner-rule
  {:golden-path "test/golden/swarm/planner-shared-profile-refusal.edn"
   :cases       planned
   :gen         (gen/elements (vals planned))
   :pred        refusal?
   :num-tests   50
   :mutations   [["routed-judged" routed-judged]
                 ["flag-ignored"  planner-flag-ignored]]})

(deftest the-rule-is-table-data
  (is (= #{:anthropic} (vendors/profile-required-sources t)))
  (is (vendors/profile-required? t :anthropic :substrate/oauth-direct))
  (is (not (vendors/profile-required? t :anthropic :substrate/oauth)))
  (is (= :anthropic (vendors/default-vendor t)))
  (is (nil? (vendors/default-vendor (update t :anthropic dissoc :default?)))))
