;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.provider.policy
  "Provider PROMOTE stratum: pure data to data.

   Everything that decides WHICH provider, WHERE its request goes and WHICH
   credential answers for it lives here, taking the world it needs as
   arguments (a registry, a config overlay, already-collected secrets). No
   config read, no env read, no HTTP.

   May require `hive-agent.llm.provider.model` and clojure.string, nothing
   else. `hive-agent.llm.provider-strata-test` gates that."
  (:require [clojure.string :as str]
            [hive-agent.llm.provider.model :as model]))

;; =============================================================================
;; Secret vocabulary
;; =============================================================================

(defn secret-key->env-var
  "`:axon-api-key` -> \"AXON_API_KEY\". nil for nil."
  [secret-key]
  (when secret-key
    (-> (name secret-key) (str/replace "-" "_") str/upper-case)))

(defn env-var->secret-key
  "`\"OPENROUTER_API_KEY\"` -> `:openrouter-api-key`. nil for nil."
  [env-var]
  (when env-var
    (-> env-var str/lower-case (str/replace "_" "-") keyword)))

(defn config-entry->registry-entry
  "A host-config :llm-providers entry names its secret as :secret-key; this
   registry names it by env var. :api-key-env is derived only when the entry
   names a :secret-key (nil there means the provider needs no key). An entry
   that says nothing about its secret leaves the seed's :api-key-env alone."
  [entry]
  (cond
    (contains? entry :api-key-env) entry
    (contains? entry :secret-key)  (assoc entry :api-key-env
                                          (secret-key->env-var (:secret-key entry)))
    :else                          entry))

;; =============================================================================
;; Registry overlay
;; =============================================================================

(defn overlay
  "Overlay a config `:llm-providers` map onto `seed`, returning the effective
   registry.

   Per config value:
     map            merges into the seeded entry, field by field (config wins)
     false or nil   REMOVES the provider, the disable lever
     anything else  is ignored, leaving the seeded entry untouched

   A dispatch-routed map is SKIPPED whatever else it says: it names its own
   client, so this OpenAI-compatible registry neither adds it nor lets it
   overwrite a seeded entry.

   A non-map `config-providers` (absent config) leaves the seed alone."
  [seed config-providers]
  (if (map? config-providers)
    (reduce-kv (fn [acc k v]
                 (cond
                   (not (keyword? k))         acc
                   (model/dispatch-routed? v) acc
                   (map? v)                   (update acc k merge (config-entry->registry-entry v))
                   (or (nil? v) (false? v))   (dissoc acc k)
                   :else                      acc))
               seed
               config-providers)
    seed))

;; =============================================================================
;; Resolution
;; =============================================================================

(defn parse-model-prefix
  "Parse an optional `<provider>:<model>` prefix against `registry`.
   Returns {:provider <kw-or-nil> :model <str>}. Only a prefix naming a
   provider the registry knows is recognized — a colon is legal inside a
   model name."
  [registry model]
  (if-let [idx (and (string? model) (str/index-of model ":"))]
    (let [prefix  (subs model 0 idx)
          tail    (subs model (inc idx))
          prov-kw (keyword prefix)]
      (if (contains? registry prov-kw)
        {:provider prov-kw :model tail}
        {:provider nil :model model}))
    {:provider nil :model model}))

(defn- deny-prefix
  "The first of PREFIXES that MODEL, or its last `/` segment, starts with;
   case-insensitive. nil when none does."
  [prefixes model]
  (let [low (str/lower-case model)
        seg (if-let [i (str/last-index-of low "/")] (subs low (inc i)) low)]
    (some (fn [p]
            (let [p (str/lower-case (str p))]
              (when (and (seq p) (or (str/starts-with? low p) (str/starts-with? seg p)))
                p)))
          prefixes)))

(defn model-refusal
  "nil when ENTRY may bill MODEL for PROVIDER, else a :provider/model-denied
   error map.

   A keyless entry spends nothing and refuses nothing. An entry that names
   :deny-models refuses a model whose id or last `/` segment starts with one
   of those prefixes (case-insensitive), and nothing else. Otherwise GUARD
   decides: (:family-of guard) maps MODEL to the subscription vendor whose
   family it belongs to, and such a model is refused unless PROVIDER is that
   vendor's own key endpoint ((:provider-vendor guard) of PROVIDER) and
   (:auth-mode guard) is :api-key. A nil GUARD refuses only :deny-models."
  [provider entry model {:keys [family-of provider-vendor auth-mode]}]
  (when (and (string? model) (not (model/keyless? entry)))
    (let [denied (fn [why]
                   (merge {:type     :provider/model-denied
                           :provider provider
                           :model    model
                           :fix      (str "Run " model " on its own subscription (omit auth, or "
                                          "pass auth=api-key to bill that vendor's own key), or "
                                          "name llm-providers." (name provider) ".deny-models.")}
                          why))]
      (if (contains? entry :deny-models)
        (when-let [p (deny-prefix (:deny-models entry) model)]
          (denied {:pattern p}))
        (when-let [v (when family-of (family-of model))]
          (when-not (and (= :api-key auth-mode)
                         provider-vendor
                         (= v (provider-vendor provider)))
            (denied {:vendor v})))))))

(defn resolve-provider
  "Resolve the effective provider, its entry and the cleaned model, against
   `registry`.

   Precedence:
     1. Explicit :provider in params (keyword or string)
     2. Colon prefix in :model string
     3. `model/default-provider`

   Throws ex-info when the resolved provider is not in `registry`, so a
   provider the host config removed fails loudly rather than falling back,
   when its entry names no endpoint, so an unroutable entry fails here
   rather than as a request to a nil URL, and when `model-refusal` refuses
   the resolved model under GUARD (with params :auth-mode)."
  ([registry params] (resolve-provider registry params nil))
  ([registry {:keys [provider model auth-mode]} guard]
   (let [{prefix-prov :provider clean-model :model} (parse-model-prefix registry model)
         eff-provider (or (some-> provider keyword)
                          prefix-prov
                          model/default-provider)
         entry        (get registry eff-provider)]
     (when-not entry
       (throw (ex-info (str "Unknown LLM provider: " eff-provider)
                       {:provider  eff-provider
                        :available (vec (keys registry))})))
     (when-not (:api-url entry)
       (throw (ex-info (str "Provider names no OpenAI-compatible endpoint: " eff-provider)
                       {:type     :provider/no-endpoint
                        :provider eff-provider})))
     (let [eff-model (or clean-model (:default-model entry))]
       (when-let [refusal (model-refusal eff-provider entry eff-model
                                         (when guard (assoc guard :auth-mode auth-mode)))]
         (throw (ex-info (str "Model " eff-model " is denied on provider "
                              (name eff-provider) ": " (:fix refusal))
                         refusal)))
       {:provider eff-provider
        :registry entry
        :model    eff-model}))))

(defn resolve-api-url
  "The effective API URL for a request. When the entry carries a
   :url-template, interpolate its :vars from `params` into the {placeholders}
   of :api-url and append :path-extra. Otherwise return :api-url as-is.

   Example — Azure:
     :api-url \"https://myresource.openai.azure.com/openai/deployments/{deployment}/chat/completions\"
     :url-template {:path-extra \"?api-version=2024-10-21\" :vars #{:deployment}}
     :params {:deployment \"gpt-4o\"}

     -> \"https://myresource.openai.azure.com/openai/deployments/gpt-4o/chat/completions?api-version=2024-10-21\""
  [entry params]
  (let [base-url (:api-url entry)]
    (if (model/templated-url? entry)
      (let [{:keys [path-extra vars]} (:url-template entry)
            interp-url (reduce (fn [url v]
                                 (str/replace url
                                              (str "{" (name v) "}")
                                              (some-> params v str)))
                               base-url
                               (or vars #{}))]
        (cond-> interp-url
          (seq path-extra) (str path-extra)))
      base-url)))

;; =============================================================================
;; Credentials
;; =============================================================================

(defn secret-plan
  "What a collector must look up to credential this entry:
   {:env-var <str-or-nil> :secret-key <kw-or-nil>}. Both nil for a keyless
   provider, which is the signal that no lookup is owed at all."
  [entry]
  (let [env-var (:api-key-env entry)]
    {:env-var    env-var
     :secret-key (env-var->secret-key env-var)}))

(defn choose-api-key
  "Pick the credential from already-collected candidates.

   Coalesce order: an explicit per-call `:explicit`, then the host secret
   store, then the environment variable. Store beats env so a stale shell
   variable cannot shadow the canonical key. Blank counts as missing.

   Returns nil for a keyless entry; throws for an entry that names a key
   none of the candidates supplied."
  [entry {:keys [explicit stored env]}]
  (let [blank->nil #(when-not (str/blank? %) %)
        {:keys [env-var secret-key]} (secret-plan entry)]
    (or (blank->nil explicit)
        (blank->nil stored)
        (blank->nil env)
        (when-not (model/keyless? entry)
          (throw (ex-info (str "Missing API key for provider. Set " env-var
                               ", populate hive-mcp secret " secret-key
                               ", or pass :api-key.")
                          {:type       :missing-api-key
                           :env-var    env-var
                           :secret-key secret-key}))))))

(defn available
  "Providers of `registry` that can be called given `present-env-vars`, the
   set of environment-variable names that hold a value. A keyless entry is
   always callable."
  [registry present-env-vars]
  (let [present? (set present-env-vars)]
    (filter (fn [k]
              (let [entry (get registry k)]
                (or (model/keyless? entry)
                    (contains? present? (:api-key-env entry)))))
            (keys registry))))

(defn env-vars-of
  "The environment-variable names `registry` would consult, ready for a
   collector to resolve. Keyless entries contribute nothing."
  [registry]
  (into [] (comp (map #(:api-key-env (get registry %))) (remove nil?))
        (keys registry)))
