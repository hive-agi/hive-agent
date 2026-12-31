;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.host
  "L3 Boundary: the routing env this host runs lings under.

   Reads the world once per call (the router's installed providers, the host
   config's fallback chain, env vars and the hive secret store) and hands it
   to the pure routing strata as values and ports."
  (:require [hive-agent.config :as config]
            [hive-agent.llm.provider :as llm-provider]
            [hive-agent.llm.provider.collect :as collect]
            [hive-agent.llm.provider.model :as llm-model]
            [hive-agent.llm.provider.policy :as llm-policy]
            [hive-agent.llm.router :as router]
            [hive-agent.provider.catalog :as catalog]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.llm.gemini :as gemini]))

(defn default-request
  "What a spawn ctx naming neither provider nor model is routed as: the host
   config's ling default ([:agent-defaults :ling] {:provider :model}) when it
   names a provider and/or a model. The config default is the operator's own
   choice, so it is carried :named? true, which admits a key-only vendor such
   as venice. When the config names nothing, the vendor table's default vendor
   (`vendors/default-vendor`), unnamed, so it never admits a key-only vendor."
  []
  (let [cfg (config/config-edn-value [:agent-defaults :ling])]
    (if (and (map? cfg)
             (or (some? (:provider cfg)) (some? (:model cfg))))
      (cond-> {:named? true}
        (some? (:provider cfg)) (assoc :provider (keyword (:provider cfg)))
        (some? (:model cfg))    (assoc :model (str (:model cfg))))
      {:provider (vendors/default-vendor vendors/seed-table)})))

(defn key-of
  "The credential a table key route ENTRY bills: its :env variable, then its
   :secret in the hive secret store. nil when neither holds one."
  [entry]
  (or (not-empty (collect/env-value (:env entry)))
      (not-empty (collect/stored-secret (:secret entry)))))

(defn key-only-entry
  "The credential a key-only vendor V bills, in the table key-route shape
   {:env \"VENICE_API_KEY\" :secret :venice-api-key}, read from the effective
   LLM registry (seed plus host config) with the LLM layer's own secret plan.
   nil for a keyless entry (ollama-compat and friends) or a vendor the
   registry does not name."
  [v]
  (when-let [entry (get (llm-provider/effective-registry) v)]
    (when-not (llm-model/keyless? entry)
      (let [{:keys [env-var secret-key]} (llm-policy/secret-plan entry)]
        {:env env-var :secret secret-key}))))

(defmulti direct-credential?
  "Whether the direct OAuth route ENTRY's source can call right now: true or
   false for a source with a method here, nil for any other (not judged).
   Dispatches on the entry's :source."
  :source)

(defmethod direct-credential? :default [_] nil)

;; :gemini serves on its CLI login, else on an API key (the choice
;; hive-agent.llm.gemini/credential-mode makes per call): false only with neither.
(defmethod direct-credential? :gemini [_]
  (not= :none (gemini/credential-mode {} {})))

(defn routing-env
  "The routing env over the vendor table: the catalog of what this host
   reaches (SUBSCRIPTIONS is the CLI runtime's configuration, or nil when it
   mounted none), the :key-of, :direct-credential?, :fallbacks and
   :default-model ports and the default request (`default-request`: the
   config ling default, else the vendor table's default vendor)."
  [{:keys [subscriptions]}]
  {:table              vendors/seed-table
   :catalog            (catalog/catalog {:table                  vendors/seed-table
                                         :subscriptions          subscriptions
                                         :key-vendors            (router/known-provider-keys)
                                         :direct-oauth-providers (router/direct-oauth-provider-keys)})
   :key-of             key-of
   :key-only-entry     key-only-entry
   :direct-credential? direct-credential?
   :fallbacks          config/resolve-default-fallback-models
   :default-model      config/resolve-default-model
   :default-request    (default-request)})
