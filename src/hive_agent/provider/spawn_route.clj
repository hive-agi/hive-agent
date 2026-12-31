;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.spawn-route
  "L3 Boundary: hive-agent's ISpawnRouter, ISpawnPreflight and ISpawnParamDocs,
   reified over the vendor resolver (`provider.ling-route/plan`) and the host
   routing env, and installed in the hive-spi slot.

   Provider, model and vendor routing belongs to the agent backend, never to
   the host kernel. The hive-mcp spawn
   path asks the slot (hive-spi.agent.spawn-route.registry) for a route; this
   namespace is what answers, with hive-agent's own requires only and no
   hive-mcp import. It is inert until the host asks the slot.

   The port's `Routed` answer is
   {:provider :model :requested-model? :available-models?}; this adapter adds
   :substrate, the [vendor substrate] the resolver settled on, so a substrate
   pin a caller named survives (`Routed` is an open schema).

   `route-spawn` never throws: an unexpected fault is a refusal, not an
   escaping exception."
  (:require [clojure.string :as str]
            [hive-agent.llm.entitlement-ledger :as entitlement]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.ling-route :as lr]
            [hive-agent.provider.route :as route]
            [hive-agent.provider.vendors :as vendors]
            [hive-dsl.result :as r]
            [hive-spi.agent.spawn-route :as sr]
            [hive-spi.agent.spawn-route.registry :as registry]
            [malli.core :as m]
            [hive-agent.auth.quota-account :as quota]
            [hive-agent.swarm.spawn-gate :as gate]))

(def default-fix
  "What a refusal says to do when the resolver named no remedy of its own."
  "name a provider and model the host serves, or omit both for the default")

;;; -------------------------------------------------------------- route-spawn

(defn- named-model?
  "True when REQUEST named a model of its own (a non-blank :model)."
  [request]
  (let [model (:model request)]
    (boolean (and (some? model) (not (str/blank? (str model)))))))

(defn- available-models
  "The native models this router knows for VENDOR: the distinct default models
   its table routes declare, sorted. nil when VENDOR has no table entry (a
   key-only vendor resolves its own models in the LLM layer)."
  [t v]
  (when (contains? t v)
    (vec (sort (distinct (keep #(:default-model (vendors/route-entry t v %))
                               vendors/substrate-order))))))

(defn- refusal-of
  "The Refusal a resolver error becomes: the resolver's own :fix when it
   carries one, a message naming the error and its detail. A value that is not
   a Result is an internal error, never a throw."
  [res]
  (let [e (:error res)]
    (if (keyword? e)
      {:error   e
       :message (or (:message res)
                    (str "spawn route refused: " (name e)
                         (let [d (not-empty (dissoc res :error :fix))]
                           (when d (str " " (pr-str d))))))
       :fix     (or (:fix res) default-fix)}
      (sr/refusal :spawn-route/internal-error
                  (str "spawn resolver answered " (pr-str res))
                  "report this; the request was not routed"))))

(defn- routed-of
  "The Result `route-spawn` answers for REQUEST under ENV: {:ok Routed} or a
   Refusal. The resolver settles the route; this reads the [vendor substrate]
   it chose and the native model the routed ctx was written with."
  [env request]
  (let [t    (:table env)
        c    (:catalog env)
        req  {:provider (:provider request) :model (:model request)}
        opts {:default-request (:default-request env)
              :default-model   (some-> (:default-model env) (apply []))
              :fallback-models (some-> (:fallbacks env) (apply []))}
        res  (r/let-ok [planned (lr/plan t c req opts)
                        _keyed  (lr/with-key planned
                                  (when-let [e (:key-entry planned)]
                                    (when-let [kf (:key-of env)] (kf e))))]
               (let [rt (:route planned)]
                 (r/ok {:provider          (name (:route/vendor rt))
                        :model             (:route/model rt)
                        :requested-model?  (named-model? req)
                        :available-models? (available-models t (:route/vendor rt))
                        :substrate         (:route/substrate rt)})))]
    (if (r/ok? res) res (refusal-of res))))

;;; --------------------------------------------------------------- preflight

(defn- provider-vendor
  "The vendor PROVIDER names, or nil. A pair ('google:oauth') reads through
   ref/pair-parts; a bare name through the vendor table, else as itself."
  [env provider]
  (let [pv (route/read-provider (:table env) provider)]
    (when (r/ok? pv) (:vendor (:ok pv)))))

(defn- throttle-refusal
  "Same refusal as the spawn gate, with an absolute deferral deadline.
   Resolve the host's substrate before assuming the direct login."
  [env provider v]
  (when-let [candidate (ledger/current-verdict v)]
    (let [rt (:ok (route/route (:table env) (:catalog env)
                                {:provider provider :named? true}))
          account (when (= :substrate/oauth-direct (:route/substrate rt))
                    (quota/*active-id* v))]
      (gate/rate-hold-answer
       (if account
         (ledger/current-verdict v ledger/default-max-delay-ms account)
         candidate)))))

(defn- entitlement-refusal
  "A Refusal when VENDOR (or PROVIDER, as named) last answered HTTP 402 (no
   credit) or 403 (no entitlement) within the hold, quoting the provider's own
   message and body, else nil. A later successful call clears it
   (hive-agent.llm.entitlement-ledger), as does the hold lapsing."
  [v provider]
  (let [names (distinct (keep #(when (or (keyword? %) (string? %))
                                 (keyword (name (keyword %))))
                              [v provider]))]
    (when-let [e (some entitlement/current-verdict names)]
      (sr/refusal :spawn-route/no-entitlement
                  (str "provider " (some-> (first names) name) " last answered HTTP "
                       (:status e) (when (:model e) (str " for model " (:model e)))
                       (when (:message e) (str ": " (:message e)))
                       (when (and (:body e) (not (str/includes? (str (:message e)) (:body e))))
                         (str " | provider body: " (:body e))))
                  (if (= 402 (:status e))
                    "top up the provider's balance, or spawn on another provider"
                    "the account has no access to this provider or model: spawn on another one")))))

(defn missing-key-message
  "The one sentence a spawn refused for a missing credential says:
   'provider X has no key (secret :x-api-key); set it or pick another model'."
  [provider secret]
  (str "provider " (name provider) " has no key"
       (when secret (str " (secret " secret ")"))
       "; set it or pick another model"))

(defn- missing-key-refusal
  "A Refusal when VENDOR is a table vendor reachable ONLY on its key route and
   no key is configured, else nil."
  [env v]
  (let [t     (:table env)
        entry (when (contains? t v) (vendors/route-entry t v :substrate/key))]
    (when (and entry
               (= #{:substrate/key} (cat/substrates-for (:catalog env) v))
               (nil? (some-> (:key-of env) (apply [entry]))))
      (sr/refusal :spawn-route/missing-key
                  (missing-key-message v (:secret entry))
                  (str "set " (:env entry) " or the hive secret "
                       (some-> (:secret entry) name)
                       ", or pick another model")))))

(defn- direct-only-reach
  "{:direct entry :keyed entry-or-nil}: the direct OAuth route entry of table
   vendor V and, when reachable, its key route entry, when V is reachable on
   its direct OAuth route but on no CLI runtime route (:substrate/oauth), else
   nil."
  [env v]
  (let [t    (:table env)
        subs (when (contains? t v) (cat/substrates-for (:catalog env) v))]
    (when (and (contains? subs :substrate/oauth-direct)
               (not (contains? subs :substrate/oauth)))
      {:direct (vendors/route-entry t v :substrate/oauth-direct)
       :keyed  (when (contains? subs :substrate/key)
                 (vendors/route-entry t v :substrate/key))})))

(defn- missing-credential
  "The Refusal for table vendor V whose DIRECT route has no login and whose
   KEYED route (nil when unreachable) has no key."
  [v {:keys [direct keyed]}]
  (let [source (name (:source direct))]
    (sr/refusal :spawn-route/missing-credential
                (str "provider " (name v) " has no " source
                     " login and no key; sign in or set a key, or pick another model")
                (str "sign in with the " source " CLI"
                     (when keyed
                       (str ", or set " (:env keyed) " or the hive secret "
                            (some-> (:secret keyed) name)))
                     ", or pick another model"))))

(defn- no-credential-refusal
  "A Refusal when table vendor V is reachable on a direct OAuth route but on
   no CLI runtime route, the :direct-credential? port answers false for that
   direct route, and the key route, when reachable, has no key, else nil. A
   nil from the port means this host cannot tell and is not refused."
  [env v]
  (when-let [{:keys [direct keyed] :as reach} (direct-only-reach env v)]
    (when (and (false? (some-> (:direct-credential? env) (apply [direct])))
               (nil? (when keyed (some-> (:key-of env) (apply [keyed])))))
      (missing-credential v reach))))

(defn- key-only-refusal
  "A Refusal when PROVIDER is a key-only vendor (no table entry: venice, groq,
   openrouter, ...) whose credential nothing supplies, else nil. The
   :key-only-entry port answers the vendor's {:env :secret} (nil for a keyless
   or unknown vendor) and the :key-of port reads it, the same classification
   the LLM layer applies when it throws :missing-api-key at the first request."
  [env v]
  (when (and (keyword? v) (not (contains? (:table env) v)))
    (when-let [entry (some-> (:key-only-entry env) (apply [v]))]
      (when (nil? (some-> (:key-of env) (apply [entry])))
        (sr/refusal :spawn-route/missing-key
                    (missing-key-message v (:secret entry))
                    (str "set " (:env entry) " or the hive secret "
                         (some-> (:secret entry) name)
                         ", or pick another model"))))))

(defn credential-refusal
  "nil when PROVIDER can serve, else a Refusal. Reads hive-agent's own
   credential knowledge: a vendor whose last answer was 402/403, a
   subscription vendor held by a recent 429, a table vendor whose only
   reachable substrate is its key route with no key configured, a table
   vendor reachable only on its direct OAuth route (and key route) with no
   login and no key, and a key-only vendor (venice, groq, ...) with no key
   configured. A missing key is named with its secret: 'provider venice has
   no key (secret :venice-api-key); set it or pick another model'."
  [env provider]
  (let [v (provider-vendor env provider)]
    (or (entitlement-refusal v provider)
        (throttle-refusal env provider v)
        (missing-key-refusal env v)
        (no-credential-refusal env v)
        (key-only-refusal env v))))

;;; -------------------------------------------------------------- param docs

(defn model-description
  "Help text for a spawn's `model` parameter, generated from the vendor table
   so a new vendor needs no doc edit."
  [t]
  (let [rows (for [v (sort (keys t))
                   :let [e         (get t v)
                         fams      (:families e)
                         defaults  (distinct (keep #(:default-model (vendors/route-entry t v %))
                                                   vendors/substrate-order))
                         spellings (concat (sort (:aliases e))
                                           (sort (keys (:names fams)))
                                           (map #(str % "*") (sort (:prefixes fams))))]]
               (str (or (:label e) (name v)) " (" (str/join ", " spellings) ")"
                    " -> " (or (first defaults) "no default")))]
    (str "Model id. A vendor alias, a family name or a family prefix picks the "
         "vendor; a bare alias or an omitted model takes the route's default "
         "model; a '<vendor>:' or '<vendor>/' prefix is stripped. "
         (str/join "; " rows)
         ". A key-only provider (listed under provider) is named as 'provider:model'.")))

(defn param-docs-map
  "The model and provider help text a tool description shows, generated from
   the vendor table so a new vendor needs no doc edit."
  [env]
  (let [t (:table env)]
    {:provider (vendors/provider-description t)
     :model    (model-description t)}))

;;; ------------------------------------------------------------------ router

(defrecord SpawnRouter [env]
  sr/ISpawnRouter
  (route-spawn [_ request]
    (try
      (routed-of env (or request {}))
      (catch Throwable t
        (sr/refusal :spawn-route/internal-error
                    (str "spawn route failed: " (ex-message t))
                    "report this; the request was not routed"))))
  sr/ISpawnPreflight
  ;; Fail OPEN: a fault in the credential check must not block a spawn.
  (preflight [_ provider]
    (try (credential-refusal env provider)
         (catch Throwable _ nil)))
  sr/ISpawnParamDocs
  (param-docs [_] (param-docs-map env)))

(defn make-router
  "A SpawnRouter over the host routing ENV: the value
   `hive-agent.provider.host/routing-env` answers
   ({:table :catalog :key-of :key-only-entry :direct-credential? :fallbacks
   :default-model :default-request})."
  [env]
  (->SpawnRouter env))

;;; --------------------------------------------------------------------- slot

(defn install!
  "Install a SpawnRouter over ENV into the hive-spi slot (DIP: the host's spawn
   path asks the slot and never names this namespace). Returns the router."
  [env]
  (registry/set-router! (make-router env)))

(defn clear!
  "Clear the hive-spi slot, so every request passes through again. Returns nil."
  []
  (registry/clear-router!))

;;; ---------------------------------------------------------------- contracts

(m/=> make-router [:=> [:cat :map] :any])
(m/=> install! [:=> [:cat :map] :any])
(m/=> clear! [:=> [:cat] :nil])
(m/=> credential-refusal
  [:=> [:cat :map [:maybe [:or :string :keyword]]] [:maybe sr/Refusal]])
(m/=> model-description [:=> [:cat :map] :string])
(m/=> param-docs-map [:=> [:cat :map] sr/ParamDocs])
