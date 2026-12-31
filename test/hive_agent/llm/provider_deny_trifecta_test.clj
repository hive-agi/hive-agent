;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.provider-deny-trifecta-test
  "Trifecta for policy/model-refusal under the vendor-table guard: a Claude,
   GPT or Kimi model is never billed to another vendor's key, and to its own
   vendor's key only under auth-mode :api-key."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.provider :as provider]
            [hive-agent.llm.provider.model :as model]
            [hive-agent.llm.provider.policy :as policy]
            [hive-agent.provider.vendors :as vendors]
            [hive-test.trifecta :refer [deftrifecta]]))

(def providers [:venice :openrouter :openai :moonshot :deepseek :azure-openai :ollama-compat])

(def subscription-models
  ["claude-sonnet-5" "Claude-Opus-5-5" "anthropic/claude-opus-4-7" "opus"
   "openai-gpt-6-sol" "gpt-5.5" "openai/gpt-5.5" "o3" "openai-o4-mini"
   "kimi-k3" "moonshotai/kimi-k2.6" "moonshot-v1-8k" "k3"
   "gemini-3-8-flash" "gemini-2.5-pro"])

(def other-models
  ["openai-gpt-oss-120b" "openai/gpt-oss-120b" "deepseek-v4-1-flash" "z-ai/glm-5.1"
   "qwen3-coder-480b-a35b-instruct-turbo" "minimax/minimax-m2.7"])

(defn refusal-case
  "model-refusal for one {:provider :model :auth-mode} under the production
   guard, projected to what decides: nil, or {:type :vendor}."
  [{:keys [provider model auth-mode] :as _in}]
  (some-> (policy/model-refusal provider (get model/seed-registry provider) model
                                (assoc provider/subscription-guard :auth-mode auth-mode))
          (select-keys [:type :vendor])))

(def cases
  (into {} (for [p providers m (concat subscription-models other-models) a [nil :api-key]]
             [(pr-str [p m a]) {:provider p :model m :auth-mode a}])))

(def gen-input
  (gen/let [p (gen/elements providers)
            m (gen/elements (concat subscription-models other-models))
            a (gen/elements [nil :oauth :api-key])]
    {:provider p :model m :auth-mode a}))

(defn- guarded [in guard]
  (some-> (policy/model-refusal (:provider in) (get model/seed-registry (:provider in)) (:model in)
                                (assoc guard :auth-mode (:auth-mode in)))
          (select-keys [:type :vendor])))

(defn- aggregator-exempt [in]
  (guarded in (assoc provider/subscription-guard
                     :provider-vendor #(vendors/family-vendor vendors/seed-table (:model in)))))

(defn- auth-mode-ignored [in]
  (refusal-case (assoc in :auth-mode :api-key)))

(defn- family-guard-dropped [in]
  (guarded in nil))

(defn- reseller-spelling-missed [in]
  (guarded in (assoc provider/subscription-guard :family-of #(vendors/vendor-of vendors/seed-table %))))

(deftrifecta model-refusal
  hive-agent.llm.provider-deny-trifecta-test/refusal-case
  {:golden-path "test/golden/llm/model-refusal.edn"
   :cases       cases
   :gen         gen-input
   :pred        #(or (nil? %) (= :provider/model-denied (:type %)))
   :num-tests   200
   :mutations   [["aggregator-exempt"        aggregator-exempt]
                 ["auth-mode-ignored"        auth-mode-ignored]
                 ["family-guard-dropped"     family-guard-dropped]
                 ["reseller-spelling-missed" reseller-spelling-missed]]})

(defspec no-subscription-model-reaches-an-aggregator 200
  (prop/for-all [p (gen/elements [:venice :openrouter :deepseek :azure-openai])
                 m (gen/elements subscription-models)
                 a (gen/elements [nil :oauth :api-key])]
    (some? (refusal-case {:provider p :model m :auth-mode a}))))

(deftest a-vendor-bills-its-own-key-only-when-asked
  (is (nil? (refusal-case {:provider :openai :model "gpt-5.5" :auth-mode :api-key})))
  (is (nil? (refusal-case {:provider :moonshot :model "k3" :auth-mode :api-key})))
  (is (some? (refusal-case {:provider :openai :model "gpt-5.5" :auth-mode nil})))
  (is (some? (refusal-case {:provider :openai :model "kimi-k3" :auth-mode :api-key}))
      "its own key, never another vendor's family"))

(deftest resolution-refuses-and-a-host-lifts-it-by-naming-the-field
  (let [denied (fn [reg params]
                 (try (policy/resolve-provider reg params provider/subscription-guard) nil
                      (catch clojure.lang.ExceptionInfo ex (ex-data ex))))]
    (testing "by explicit provider, by prefix and at the default provider alike"
      (is (= :provider/model-denied (:type (denied model/seed-registry {:provider :venice :model "claude-sonnet-5"}))))
      (is (= :openrouter (:provider (denied model/seed-registry {:model "openrouter:anthropic/claude-sonnet-4.6"}))))
      (is (= :moonshot (:vendor (denied model/seed-registry {:model "moonshotai/kimi-k2.6"})))))
    (testing "a host :deny-models replaces the guard with its own prefixes"
      (let [lifted (policy/overlay model/seed-registry {:venice {:deny-models []}})
            own    (policy/overlay model/seed-registry {:venice {:deny-models ["deepseek-"]}})]
        (is (= "claude-sonnet-5"
               (:model (policy/resolve-provider lifted {:provider :venice :model "claude-sonnet-5"}
                                                provider/subscription-guard))))
        (is (= "deepseek-" (:pattern (denied own {:provider :venice :model "deepseek-v4-flash"}))))))
    (testing "a keyless entry spends nothing and refuses nothing"
      (is (nil? (refusal-case {:provider :ollama-compat :model "claude-opus-4-8"}))))
    (testing "the 2-arity, with no guard, refuses only :deny-models"
      (is (= "gpt-4o-mini" (:model (policy/resolve-provider model/seed-registry {:provider :openai})))))))
