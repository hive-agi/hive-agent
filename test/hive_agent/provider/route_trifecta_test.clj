;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.route-trifecta-test
  "Trifecta for route/route over spellings x auth x host catalogs.

   The properties: OAuth by default, a pin is never substituted, api-key
   yields a key or an error, a key-only vendor needs to be named."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.route :as route]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.vendors-schema :as vschema]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]))

(def t vendors/seed-table)

(def key-vendors [:anthropic :openai :moonshot :openrouter :venice :groq])

(def subscriptions {:providers {:claude {} :codex {} :kimi {}}})

(def direct #{:anthropic :chatgpt :kimi})

(def catalogs
  "Three hosts: everything mounted, no CLI subscriptions, no direct OAuth."
  {:full             (cat/catalog {:table t :subscriptions subscriptions
                                   :key-vendors key-vendors :direct-oauth-providers direct})
   :no-subscriptions (cat/catalog {:table t :key-vendors key-vendors
                                   :direct-oauth-providers direct})
   :no-direct        (cat/catalog {:table t :subscriptions subscriptions
                                   :key-vendors key-vendors})})

(def spellings
  "What a caller names: {:provider ..} or {:model ..}."
  [{:provider :kimi} {:provider :claude} {:provider :chatgpt} {:provider :codex}
   {:provider :openai} {:provider :moonshot} {:provider :anthropic}
   {:model "opus"} {:model "kimi"} {:provider [:kimi :any]}
   {:provider "moonshot:oauth"} {:provider ["moonshot" "oauth"]}
   {:provider [:groq :oauth]} {:provider :openrouter}
   {:model "openrouter:deepseek/deepseek-v3.2"} {:model "venice:llama-3.3-70b"}
   {:provider :kimi :model "claude-opus-5-5"} {:provider "moonshot:bogus"}])

(defn route-case
  "route over one {:req :cat} input: the trifecta's one-argument target."
  [{:keys [req cat] :as _in}]
  (route/route t (get catalogs cat) req))

(def cases
  (into {}
        (for [sp spellings auth [nil :oauth :api-key] c (keys catalogs)
              named? [true false]
              :when (or named? (nil? auth))]
          [(pr-str [sp auth c named?])
           {:req (cond-> (assoc sp :named? named?) auth (assoc :auth auth)) :cat c}])))

(def gen-input
  (gen/let [sp     (gen/elements spellings)
            auth   (gen/elements [nil :oauth :api-key])
            c      (gen/elements (keys catalogs))
            named? gen/boolean]
    {:req (cond-> (assoc sp :named? named?) auth (assoc :auth auth)) :cat c}))

;;; ----------------------------------------------------------------- mutants

(def ^:private original
  "route-case as loaded; mutants delegate here, never to the redefined var."
  route-case)

(defn- with-preference [pref]
  (update-vals t #(assoc % :oauth-preference pref)))

(defn- bare-keyword-means-key [{:keys [req] :as in}]
  (if (and (keyword? (:provider req)) (nil? (:auth req)))
    (original (assoc-in in [:req :auth] :api-key))
    (original in)))

(defn- key-before-oauth [{:keys [req cat]}]
  (route/route (with-preference [:substrate/key :substrate/oauth-direct :substrate/oauth])
               (get catalogs cat) req))

(defn- silent-key-fallback [{:keys [req] :as in}]
  (let [out (original in)]
    (if (= :route/substrate-unavailable (:error out))
      (original (assoc-in in [:req :auth] :api-key))
      out)))

(defn- explicit-pair-substituted [{:keys [req] :as in}]
  (if-let [[v _] (ref/pair-parts (:provider req))]
    (original (assoc-in in [:req :provider] [v :any]))
    (original in)))

(defn- auth-ignored [in]
  (original (update in :req dissoc :auth)))

(defn- cli-before-direct [{:keys [req cat]}]
  (route/route (with-preference [:substrate/oauth :substrate/oauth-direct])
               (get catalogs cat) req))

(defn- unnamed-key-vendor-admitted [in]
  (original (assoc-in in [:req :named?] true)))

(deftrifecta route
  hive-agent.provider.route-trifecta-test/route-case
  {:golden-path "test/golden/provider/route.edn"
   :cases       cases
   :gen         gen-input
   :pred        #(m/validate vschema/RouteResult %)
   :num-tests   200
   :mutations   [["bare-keyword-means-key"      bare-keyword-means-key]
                 ["key-before-oauth"            key-before-oauth]
                 ["silent-key-fallback"         silent-key-fallback]
                 ["explicit-pair-substituted"   explicit-pair-substituted]
                 ["auth-ignored"                auth-ignored]
                 ["cli-before-direct"           cli-before-direct]
                 ["unnamed-key-vendor-admitted" unnamed-key-vendor-admitted]]})

;;; ------------------------------------------------------------- properties

(def oauth-substrates #{:substrate/oauth-direct :substrate/oauth})

(defn- pin-of [req]
  (when-let [[_ s] (ref/pair-parts (:provider req))]
    (get ref/substrates s)))

(defspec oauth-is-the-default-and-a-pin-is-never-substituted 400
  (prop/for-all [{:keys [req] :as in} gen-input]
    (let [{rt :ok :as out} (route-case in)
          pin (pin-of req)]
      (and (m/validate vschema/RouteResult out)
           (or (nil? rt)
               (and (or (nil? pin) (= pin (:route/substrate rt)))
                    (or (not= :api-key (:auth req)) (= :substrate/key (:route/substrate rt)))
                    (or (= :api-key (:auth req)) pin
                        (not (contains? t (:route/vendor rt)))
                        (contains? oauth-substrates (:route/substrate rt)))))))))

(defspec an-unnamed-key-only-vendor-is-refused 200
  (prop/for-all [c (gen/elements (keys catalogs))
                 kv (gen/elements [:openrouter :venice :groq])]
    (= :route/key-requires-auth
       (:error (route/route t (get catalogs c) {:provider kv :named? false})))))

;;; ------------------------------------------------------------ spot checks

(deftest the-simplest-calls-route-as-the-plan-says
  (let [full (:full catalogs)
        ok   (fn [req] (:ok (route/route t full (assoc req :named? true))))]
    (testing "bare names take their vendor's direct OAuth route"
      (is (= [:moonshot :substrate/oauth-direct "k3" :kimi]
             ((juxt :route/vendor :route/substrate :route/model :route/source)
              (ok {:model "kimi"}))))
      (is (= [:openai :substrate/oauth-direct
              (:default-model (vendors/route-entry t :openai :substrate/oauth-direct))]
             ((juxt :route/vendor :route/substrate :route/model) (ok {:model "chatgpt"}))))
      (is (= :substrate/oauth-direct (:route/substrate (ok {:model "claude"})))))
    (testing "a pin to the Kimi CLI sends the CLI's model spelling"
      (is (= "kimi-code/k3" (:route/model (ok {:provider "moonshot:oauth" :model "kimi"})))))
    (testing "api-key flips the substrate, not the vendor"
      (is (= [:anthropic :substrate/key :explicit]
             ((juxt :route/vendor :route/substrate :route/consent)
              (ok {:model "claude" :auth :api-key})))))
    (testing "naming a key vendor is its consent"
      (is (= [:openrouter :substrate/key :named-key-vendor]
             ((juxt :route/vendor :route/substrate :route/consent)
              (ok {:model "openrouter:deepseek/deepseek-v3.2"})))))
    (testing "an unreachable OAuth route says how to get the key, never takes it"
      (let [keyed (cat/catalog {:table t :key-vendors key-vendors})
            res   (route/route t keyed {:model "kimi" :named? true})]
        (is (= :route/substrate-unavailable (:error res)))
        (is (= "pass auth=api-key" (:hint res)))))
    (testing "a pinned unreachable substrate is refused without that hint"
      (let [res (route/route t full {:provider [:groq :oauth] :named? true})]
        (is (= :route/substrate-unavailable (:error res)))
        (is (nil? (:hint res)))))))
