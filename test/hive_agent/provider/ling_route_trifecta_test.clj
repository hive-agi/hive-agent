;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.ling-route-trifecta-test
  "Trifectas for routing one ling: `provider.wave/route-ling` (the single-ling
   door), the fallback filter and the wave's profile rule, plus the door
   itself over a recording backend.

   The properties: every routed ctx carries a ref; an OAuth route never
   carries a key; a table key route carries the key the port supplied or is
   refused naming where a key would come from."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.ling-route :as lr]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.provider.vendors :as vendors]
            [hive-dsl.result :as r]
            [hive-spi.addon.headless :as headless]
            [hive-test.trifecta :refer [deftrifecta]]))

(def t vendors/seed-table)

(def catalog
  (cat/catalog {:table t
                :subscriptions {:providers {:claude {} :codex {} :kimi {}}}
                :key-vendors [:anthropic :openai :moonshot :openrouter :venice :groq]
                :direct-oauth-providers #{:anthropic :chatgpt :kimi}}))

(def chain ["moonshotai/kimi-k2.6" "minimax/minimax-m2.7" "k3"])

(defn env
  "The routing env; KEY? decides whether the key-of port finds a key."
  [key?]
  {:table           t
   :catalog         catalog
   :key-of          (fn [entry] (when key? (str "key-for-" (:env entry))))
   :fallbacks       (constantly chain)
   :default-request {:provider :anthropic}})

;;; ------------------------------------------------------------ route-ling

(def ctxs
  [{:id "a"} {:id "a" :provider :kimi :model "kimi-code/k3"} {:id "a" :model "opus"}
   {:id "a" :model "chatgpt"} {:id "a" :provider "moonshot:oauth" :model "kimi"}
   {:id "a" :provider :openrouter :model "deepseek/deepseek-v3.2"}
   {:id "a" :model "claude" :auth "api-key"} {:id "a" :provider [:groq :oauth]}
   {:id "a" :model "mystery"} {:id "a" :provider :claude :api-key "stale"}])

(def opts-list [{:task "t"} {:task "t" :auth :api-key} {:task "t" :api-key "host-key"}])

(defn route-ling-case
  "route-ling over one {:ctx :opts :key?} input: the trifecta's target."
  [{:keys [ctx opts key?]}]
  (pwave/route-ling (env key?) ctx opts))

(def cases
  (into {} (for [c ctxs o opts-list k [true false]]
             [(pr-str [c o k]) {:ctx c :opts o :key? k}])))

(def gen-input
  (gen/let [c (gen/elements ctxs) o (gen/elements opts-list) k gen/boolean]
    {:ctx c :opts o :key? k}))

(defn- well-routed?
  "An error with a keyword :error, or [ctx opts] where ctx carries a ref and
   an OAuth ctx carries no key in either map."
  [res]
  (if (r/err? res)
    (keyword? (:error res))
    (let [[c o] (:ok res)]
      (and (some? (:provider/ref c))
           (#{:oauth :api-key} (:auth-mode c))
           (not (contains? c :auth))
           (or (= :api-key (:auth-mode c))
               (and (nil? (:api-key c)) (nil? (:api-key o))))))))

(def ^:private original route-ling-case)

(defn- subscription?-gate-restored
  "Mutant: the old door, which left a ctx naming a key vendor unrouted."
  [{:keys [ctx opts] :as in}]
  (if (and (keyword? (:provider ctx)) (not (vendors/vendor-of t (:provider ctx))))
    (r/ok [ctx opts])
    (original in)))

(defn- api-key-left-in-opts [{:keys [opts] :as in}]
  (let [res (original in)]
    (if-let [[c o] (:ok res)]
      (r/ok [(cond-> c (:api-key (:ctx in)) (assoc :api-key (:api-key (:ctx in))))
             (merge o (select-keys opts [:api-key]))])
      res)))

(defn- auth-ignored [in]
  (original (-> in (update :ctx dissoc :auth) (update :opts dissoc :auth))))

(deftrifecta route-ling
  hive-agent.provider.ling-route-trifecta-test/route-ling-case
  {:golden-path "test/golden/provider/route-ling.edn"
   :cases       cases
   :gen         gen-input
   :pred        well-routed?
   :num-tests   200
   :mutations   [["subscription?-gate-restored" subscription?-gate-restored]
                 ["api-key-left-in-opts"        api-key-left-in-opts]
                 ["auth-ignored"                auth-ignored]]})

(defspec an-oauth-ling-never-carries-a-key 300
  (prop/for-all [in gen-input]
    (well-routed? (route-ling-case in))))

(deftest the-key-route-takes-the-port-key-or-names-the-fix
  (let [ok  (route-ling-case {:ctx {:id "a" :model "claude"} :opts {:task "t" :auth "api-key"} :key? true})
        err (route-ling-case {:ctx {:id "a" :model "claude"} :opts {:task "t" :auth "api-key"} :key? false})]
    (is (= "key-for-ANTHROPIC_API_KEY" (:api-key (first (:ok ok)))))
    (is (= :api-key (:auth-mode (first (:ok ok)))))
    (is (= :route/key-unavailable (:error err)))
    (is (= "ANTHROPIC_API_KEY" (:env err)))
    (is (re-find #"anthropic-api-key" (:fix err)))))

(deftest a-kimi-ctx-runs-on-direct-oauth-with-its-native-model
  (let [[c _] (:ok (route-ling-case {:ctx {:id "a" :provider :kimi :model "kimi-code/k3"}
                                     :opts {:task "t"} :key? false}))]
    (is (= [:moonshot :substrate/oauth-direct] ((juxt :provider/vendor :provider/substrate) (:provider/ref c))))
    (is (= ["k3" :kimi :oauth] ((juxt :model :provider :auth-mode) c)))))

;;; ------------------------------------------------------------- fallbacks

(defn fallbacks-case
  "The fallback chain a ling routed by {:ctx} may hop to."
  [{:keys [ctx]}]
  (let [res (lr/plan t catalog ctx {:fallback-models chain})]
    (or (get-in res [:ok :ctx :fallback-models]) (:error res))))

(defn- unfiltered-chain [{:keys [ctx]}]
  (let [res (lr/plan t catalog ctx {:fallback-models chain})]
    (if (r/ok? res)
      (when (contains? t (get-in res [:ok :route :route/vendor])) chain)
      (:error res))))

(def fallback-ctxs
  [{:model "kimi"} {:model "opus"} {:model "chatgpt"} {:provider "moonshot:oauth"}
   {:model "claude" :auth :api-key} {:provider :openrouter :model "x/y"}])

(defn- same-account?
  "Every fallback a ling may take routes to its own source and substrate."
  [ctx out]
  (let [rt (get-in (lr/plan t catalog ctx {}) [:ok :route])]
    (or (keyword? out)
        (nil? rt)
        (not (contains? t (:route/vendor rt)))
        (every? (fn [m]
                  (let [x (:ok (lr/plan t catalog {:model m :auth (:route/auth rt)} {}))]
                    (= ((juxt :route/source :route/substrate) rt)
                       ((juxt :route/source :route/substrate) (:route x)))))
                out))))

(deftrifecta fallbacks
  hive-agent.provider.ling-route-trifecta-test/fallbacks-case
  {:golden-path "test/golden/provider/ling-fallbacks.edn"
   :cases       (into {} (map (fn [c] [(pr-str c) {:ctx c}])) fallback-ctxs)
   :gen         (gen/fmap (fn [c] {:ctx c}) (gen/elements fallback-ctxs))
   :pred        #(or (nil? %) (keyword? %) (vector? %))
   :num-tests   50
   :mutations   [["unfiltered-chain" unfiltered-chain]]})

(defspec a-fallback-never-changes-the-account 100
  (prop/for-all [c (gen/elements fallback-ctxs)]
    (same-account? c (fallbacks-case {:ctx c}))))

(deftest the-filter-keeps-the-kimi-chain-and-drops-it-for-claude
  (is (= ["kimi-k2.6" "k3"] (fallbacks-case {:ctx {:model "kimi"}})))
  (is (= [] (fallbacks-case {:ctx {:model "opus"}})))
  (is (nil? (fallbacks-case {:ctx {:provider :openrouter :model "x/y"}}))
      "a key-only vendor gets no stamped chain: the loop's own default applies"))

;;; --------------------------------------------------------- profile rule

(deftest a-direct-claude-member-needs-a-profile
  (let [env* (env false)
        res  (fn [ms] (pwave/resolve-members ms env*))]
    (is (= :wave/anthropic-no-profile (:error (res [{:model "kimi"} {:model "opus"}]))))
    (is (= [1] (:offenders (res [{:model "kimi"} {:model "opus"}]))))
    (is (r/ok? (res [{:model "opus" :profile "work"}])))
    (is (r/ok? (res [{:model "opus" :allow-shared-profile? true}])))
    (is (not-any? :allow-shared-profile? (:ok (res [{:model "opus" :allow-shared-profile? true}]))))
    (is (r/ok? (res [{:provider "anthropic:oauth"}]))
        "the CLI keeps its credentials in its own profile directory")))

;;; --------------------------------------------------------- the door

(defn- recorder [seen]
  (reify headless/IHeadlessBackend
    (headless-id [_] :rec)
    (headless-spawn! [_ ctx opts] (swap! seen conj [ctx opts]) (:id ctx))
    (headless-dispatch! [_ ctx _] (swap! seen conj [:dispatch (:id ctx)]) true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ ctx] {:killed? true :id (:id ctx)})
    (headless-interrupt! [_ ctx] {:success? false :ling-id (:id ctx)})))

(deftest the-single-ling-door-routes-spawns-and-passes-the-rest
  (let [seen (atom [])
        door (pwave/single-ling-backend (recorder seen) (pwave/substrate-opts (env true)))]
    (headless/headless-spawn! door {:id "x" :model "kimi"} {:task "t" :api-key "host"})
    (headless/headless-dispatch! door {:id "x"} {:task "u"})
    (let [[[c o] d] @seen]
      (is (= :substrate/oauth-direct (get-in c [:provider/ref :provider/substrate])))
      (is (nil? (:api-key o)))
      (is (= [:dispatch "x"] d)))
    (let [e (try (headless/headless-spawn! door {:id "y" :model "mystery"} {:task "t"}) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :route/unknown-vendor (:cause (ex-data e))))
      (is (= 2 (count @seen)) "a refused route spawns nothing"))))
