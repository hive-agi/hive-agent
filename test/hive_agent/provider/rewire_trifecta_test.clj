;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.rewire-trifecta-test
  "rewire re-routes a live host: the registered single-ling door wraps the
   live composed backend and routes under the new env, and the live wave's
   gate and resolver are swapped together. Ports are stubs."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.rewire :as rewire]
            [hive-agent.provider.vendors :as vendors]
            [hive-spi.addon.headless :as headless]
            [hive-test.trifecta :refer [deftrifecta]]))

(def t vendors/seed-table)

(defn env-of [direct]
  {:table   t
   :catalog (cat/catalog {:table t :key-vendors [:groq] :direct-oauth-providers direct})
   :default-request {:provider :anthropic}})

(defn- recorder [seen]
  (reify headless/IHeadlessBackend
    (headless-id [_] :live)
    (headless-spawn! [_ ctx _] (swap! seen conj ctx) (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(defn plan-case
  "What a plan under the env reaching DIRECT does to a kimi spawn and a wave
   member: the substrate each lands on, and whether the gate admits :kimi."
  [direct]
  (let [seen (atom [])
        p    (rewire/plan {:backend (recorder seen)} (env-of direct))
        res  ((get-in p [:wave :resolve-fn]) [{:model "kimi"}])]
    (try (headless/headless-spawn! (:headless-backend p) {:id "s" :model "kimi"} {:task "t"})
         (catch clojure.lang.ExceptionInfo _refused nil))
    {:spawned  (mapv (comp :provider/substrate :provider/ref) @seen)
     :member   (or (some-> res :ok first :provider/ref :provider/substrate) (:error res))
     :admits?  (contains? (get-in p [:wave :known-providers]) :kimi)}))

(def ^:private original plan-case)

(defn- stale-env [_direct] (original #{}))

(defn- backend-ignored [direct]
  (assoc (original direct) :spawned []))

(def inputs [#{} #{:kimi} #{:anthropic :chatgpt :kimi}])

(deftrifecta plan
  hive-agent.provider.rewire-trifecta-test/plan-case
  {:golden-path "test/golden/provider/rewire-plan.edn"
   :cases       (into {} (map (fn [d] [(pr-str (sort d)) d])) inputs)
   :gen         (gen/elements inputs)
   :pred        #(and (vector? (:spawned %)) (boolean? (:admits? %)))
   :num-tests   20
   :mutations   [["stale-env"       stale-env]
                 ["backend-ignored" backend-ignored]]})

(deftest rewire-applies-the-plan-through-its-ports
  (let [seen       (atom [])
        registered (atom nil)
        wave       (atom {:resolve-fn :old :known-providers #{} :backend :keep})
        state      (atom {:backend (recorder seen) :subscriptions nil})
        out        (rewire/rewire! state
                                   {:routing-env  (fn [_] (env-of #{:kimi}))
                                    :register!    (fn [id b o] (reset! registered [id b o]))
                                    :update-wave! (fn [f & args] (apply swap! wave f args))})]
    (is (= {:registered :hive-agent :wave-keys [:known-providers :resolve-fn]} out))
    (is (= :hive-agent (first @registered)))
    (headless/headless-spawn! (second @registered) {:id "x" :model "kimi"} {:task "t"})
    (is (= [:substrate/oauth-direct] (mapv (comp :provider/substrate :provider/ref) @seen)))
    (is (fn? (:resolve-fn @wave)))
    (is (= :keep (:backend @wave)) "the wave keeps its backend and its lings")
    (is (some? (:substrate-opts @state)))
    (testing "an unmounted addon is not rewired"
      (is (= {:error :rewire/not-mounted} (rewire/rewire! (atom nil) {}))))))
