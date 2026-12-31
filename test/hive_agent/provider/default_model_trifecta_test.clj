;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.default-model-trifecta-test
  "A request naming no model (tier=cheap drops it on purpose) runs on the
   host's configured default when that default belongs to the routed vendor,
   read through an injected :default-model port; otherwise the table default."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-agent.provider.catalog :as catalog]
            [hive-agent.provider.ling-route :as lr]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.swarm.wave-params :as wp]
            [hive-test.trifecta :refer [deftrifecta]]))

(def t vendors/seed-table)

(defn- rt [v s]
  {:route/vendor v :route/substrate s :route/source v
   :route/model (vendors/native-model t v s nil) :route/auth :oauth :route/consent :default})

(defn default-case
  "The routed model with-default-model answers for [vendor substrate requested default]."
  [[v s requested default]]
  (:route/model (lr/with-default-model t (rt v s) requested default)))

(def inputs
  {:claude-nil        [:anthropic :substrate/oauth-direct nil "claude-sonnet-4-6"]
   :claude-blank      [:anthropic :substrate/oauth-direct "" "claude-sonnet-4-6"]
   :claude-named      [:anthropic :substrate/oauth-direct "opus" "claude-sonnet-4-6"]
   :other-vendor      [:moonshot :substrate/oauth-direct nil "claude-sonnet-4-6"]
   :kimi-cli          [:moonshot :substrate/oauth nil "moonshotai/kimi-k2.6"]
   :reseller-default  [:openai :substrate/oauth-direct nil "deepseek/deepseek-chat"]
   :no-default        [:anthropic :substrate/oauth-direct nil nil]})

(defn- default-ignored [[v s _ _]]
  (:route/model (rt v s)))

(defn- vendor-unchecked [[v s requested default]]
  (if (and (nil? requested) (string? default))
    (vendors/native-model t v s default)
    (:route/model (rt v s))))

(deftrifecta with-default-model
  hive-agent.provider.default-model-trifecta-test/default-case
  {:golden-path "test/golden/provider/with-default-model.edn"
   :cases       inputs
   :gen         (gen/elements (vals inputs))
   :pred        #(and (string? %) (some? (vendors/vendor-of t %)))
   :num-tests   50
   :mutations   [["default-ignored"  default-ignored]
                 ["vendor-unchecked" vendor-unchecked]]})

(def env
  {:table         t
   :catalog       (catalog/catalog {:table t :direct-oauth-providers #{:anthropic :chatgpt :kimi}})
   :default-model (constantly "claude-sonnet-4-6")})

(deftest a-cheap-member-takes-the-configured-default-through-the-port
  (let [member (wp/normalize-member-provider "claude")]
    (testing "tier=cheap withholds the model, so the port's default is sent"
      (is (= "claude-sonnet-4-6"
             (:model (:ok (pwave/resolve-member {:provider member :tier :cheap} env))))))
    (testing "a named model still wins"
      (is (= (get-in t [:anthropic :families :names "opus"])
             (:model (:ok (pwave/resolve-member {:provider member :model "opus"} env))))))
    (testing "a default of another vendor leaves the table default"
      (is (= "k3" (:model (:ok (pwave/resolve-member {:provider :kimi} env))))))
    (testing "no port, table default"
      (is (= (:default-model (vendors/route-entry t :anthropic :substrate/oauth-direct))
             (:model (:ok (pwave/resolve-member {:provider :claude} (dissoc env :default-model)))))))))
