;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.provider
  "Provider PIPELINE stratum: collect, then promote, and nothing else.

   This is the single seam every caller asks \"which providers exist, which
   one answers this request, where does it go and with what credential\". It
   performs no I/O of its own: it calls collectors
   (`hive-agent.llm.provider.collect`) and hands what they return to pure
   decisions (`hive-agent.llm.provider.policy`).

   Adding, removing or re-pointing a provider is therefore a host-config edit:
     hive config set llm-providers.acme.api-url https://acme.test/v1/chat/completions
     hive config set llm-providers.venice false        ;; take one out

   The boundary that speaks HTTP lives in `hive-agent.llm.openrouter`, which
   consumes this namespace and re-exports its surface for back-compat."
  (:require [hive-agent.llm.provider.collect :as collect]
            [hive-agent.llm.provider.model :as model]
            [hive-agent.llm.provider.policy :as policy]
            [hive-agent.provider.vendors :as vendors]))

(defn effective-registry
  "The seed registry overlaid with the host config's :llm-providers.
   Config extends it, overrides entry fields, and removes an entry whose
   value is `false` or `nil`."
  []
  (policy/overlay model/seed-registry (collect/config-providers)))

(defn parse-model-prefix
  "Parse a `<provider>:<model>` prefix against the effective registry."
  [model]
  (policy/parse-model-prefix (effective-registry) model))

(def subscription-guard
  "The model-refusal guard every OpenAI-compatible request runs under: model
   families and vendors come from the vendor table, so a Claude, GPT or Kimi
   model is billed only through its own subscription, or its own vendor's key
   under auth-mode :api-key."
  {:family-of       #(vendors/family-vendor vendors/seed-table %)
   :provider-vendor #(vendors/vendor-of vendors/seed-table %)})

(defn resolve-provider
  "Resolve {:provider :registry :model} for a request against the effective
   registry under `subscription-guard`. Throws on a provider the registry
   does not know and on a model the guard refuses."
  [params]
  (policy/resolve-provider (effective-registry) params subscription-guard))

(defn resolve-api-url
  "The effective API URL for a request, interpolating a :url-template when the
   entry carries one."
  [entry params]
  (policy/resolve-api-url entry params))

(defn api-key
  "Resolve the credential for `entry`, collecting only what the entry asks
   for: an explicit per-call `:api-key`, then the host secret store, then the
   environment variable it names.

   Returns nil for a keyless provider; throws :missing-api-key for one whose
   named credential nothing supplies."
  [params entry]
  (let [{:keys [env-var secret-key]} (policy/secret-plan entry)]
    (policy/choose-api-key entry
                           {:explicit (:api-key params)
                            :stored   (collect/stored-secret secret-key)
                            :env      (collect/env-value env-var)})))

(defn available-providers
  "Provider keywords callable right now: keyless, or with their environment
   variable set."
  []
  (let [registry (effective-registry)]
    (policy/available registry
                      (collect/present-env-vars (policy/env-vars-of registry)))))
