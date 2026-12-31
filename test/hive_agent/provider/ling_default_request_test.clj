;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.ling-default-request-test
  "The default request an unnamed spawn (and an unnamed wave member) is
   routed as: the host config's ling default ([:agent-defaults :ling]
   {:provider :model}) when it names one, else the vendor table's default
   vendor. The config default is the operator's own choice, so it admits a
   key-only vendor such as venice."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.host :as host]
            [hive-agent.provider.ling-route :as lr]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-dsl.result :as r]))

(def catalog
  (cat/catalog {:table                  vendors/seed-table
                :subscriptions          {:providers {:claude {} :codex {} :kimi {}}}
                :key-vendors            [:anthropic :openai :moonshot :openrouter :venice :groq]
                :direct-oauth-providers #{:anthropic :chatgpt :kimi}}))

(defn- host-default-request
  "`host/default-request` read against LING-CFG as the [:agent-defaults :ling]
   config entry."
  [ling-cfg]
  (with-redefs [config/config-edn-value (fn [path]
                                          (when (= path [:agent-defaults :ling])
                                            ling-cfg))]
    (host/default-request)))

(defn- env
  "The routing env an unnamed ctx routes through, its :default-request built
   from LING-CFG by `host/default-request`."
  [ling-cfg]
  {:table           vendors/seed-table
   :catalog         catalog
   :key-of          (fn [_] "a-key")
   :default-request (host-default-request ling-cfg)})

(deftest an-unnamed-ctx-routes-to-the-config-ling-default
  (let [ling {:provider "venice" :model "deepseek-v4-1-flash-1214"}
        res  (lr/plan vendors/seed-table catalog {:id "a"} (select-keys (env ling) [:default-request]))]
    (testing "the config default's provider and model are the route"
      (is (r/ok? res))
      (is (= :venice (get-in res [:ok :route :route/vendor])))
      (is (= "deepseek-v4-1-flash-1214" (get-in res [:ok :route :route/model])))
      (is (= :venice (:provider (get-in res [:ok :ctx]))))
      (is (= "deepseek-v4-1-flash-1214" (:model (get-in res [:ok :ctx])))))
    (testing "a key-only vendor is admitted as the operator's own default"
      (is (= :substrate/key (get-in res [:ok :route :route/substrate])))
      (is (= :api-key (get-in res [:ok :ctx :auth-mode]))))))

(deftest a-wave-member-naming-nothing-takes-the-same-default
  (let [ling {:provider "venice" :model "deepseek-v4-1-flash-1214"}
        res  (pwave/resolve-member {:task "t"} (env ling))]
    (is (r/ok? res))
    (is (= :venice (:provider (:ok res))))
    (is (= "deepseek-v4-1-flash-1214" (:model (:ok res))))))

(deftest with-no-config-the-table-default-vendor-is-unchanged
  (let [t vendors/seed-table
        dr (host-default-request nil)]
    (is (= {:provider (vendors/default-vendor t)} dr))
    (let [route (get-in (lr/plan t catalog {:id "a"} {:default-request dr}) [:ok :route])]
      (is (= :anthropic (:route/vendor route)))
      (is (= (:default-model (vendors/route-entry t :anthropic (:route/substrate route)))
             (:route/model route))
          "the table default stands when the config names nothing"))))
