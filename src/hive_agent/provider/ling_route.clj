;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.ling-route
  "L1 Promote: one spawn ctx (a single ling or a wave member) routed onto its
   [vendor substrate].

   Pure over the vendor TABLE, the host CATALOG and the ctx. The credential a
   table vendor's key route needs is not read here: `plan` names the route
   entry that wants one, and the caller passes the value it looked up to
   `with-key`."
  (:require [hive-agent.provider.route :as route]
            [hive-agent.provider.vendors :as vendors]
            [hive-dsl.result :as r]
            [clojure.string :as str]))

(defn named?
  "True when CTX itself names a provider or a model."
  [ctx]
  (boolean (or (some? (:provider ctx)) (some? (:model ctx)))))

(defn request-of
  "The route request for CTX. Its own :auth wins over AUTH, the default the
   caller supplies (the wave's auth for a member); either may be a keyword or
   its name. NAMED says the caller named the vendor, which is what admits a
   key-only vendor without auth=api-key."
  [ctx auth named]
  {:provider (:provider ctx)
   :model    (:model ctx)
   :auth     (some-> (or (:auth ctx) auth) name keyword)
   :named?   (boolean named)})

(defn key-entry
  "The table route entry whose credential route RT needs, or nil. Only a table
   vendor's :substrate/key route names one; a key-only vendor resolves its own
   key in the LLM layer, as it always has."
  [t rt]
  (when (= :substrate/key (:route/substrate rt))
    (vendors/route-entry t (:route/vendor rt) :substrate/key)))

(defn fallbacks
  "The fallback MODELS a ling on route RT may hop to, as native ids. A model is
   kept only when it routes, under RT's auth, to RT's own source and
   substrate: the hop changes the model, never the account it bills. A
   key-only vendor's chain is returned unchanged."
  [t c rt models]
  (if-not (contains? t (:route/vendor rt))
    (vec models)
    (into []
          (comp (keep (fn [m] (:ok (route/route t c {:model m :auth (:route/auth rt) :named? true}))))
                (filter #(and (= (:route/source %) (:route/source rt))
                              (= (:route/substrate %) (:route/substrate rt))))
                (map :route/model)
                (distinct))
          models)))

(defn apply-route
  "CTX rewritten for route RT: :provider/ref, :provider (the route's source),
   :model (the native id, when there is one) and :auth-mode (:oauth or
   :api-key). :auth is consumed. :api-key is dropped unless RT bills a key.
   FALLBACK-MODELS, when not nil, become :fallback-models. When the native id
   differs from the model CTX named, that name is kept as :requested-model."
  [ctx rt fallback-models]
  (let [keyed?    (= :api-key (:route/auth rt))
        requested (:model ctx)]
    (cond-> (-> ctx
                (dissoc :auth)
                (assoc :provider/ref (route/->ref rt)
                       :provider     (:route/source rt)
                       :auth-mode    (:route/auth rt)))
      (some? (:route/model rt)) (assoc :model (:route/model rt))
      (and (string? requested) (not (str/blank? requested))
           (some? (:route/model rt)) (not= requested (:route/model rt))
           (nil? (:requested-model ctx)))
      (assoc :requested-model requested)
      (not keyed?)              (dissoc :api-key)
      (some? fallback-models)   (assoc :fallback-models (vec fallback-models)))))

(defn with-default-model
  "RT carrying DEFAULT-MODEL (the host's configured default) as its native
   id, when the request named no model (REQUESTED nil or blank) and table T
   says DEFAULT-MODEL is a model of RT's vendor. Otherwise RT unchanged, so
   the route's table default stands."
  [t rt requested default-model]
  (let [v (:route/vendor rt)]
    (if (and (str/blank? (vendors/token requested))
             (string? default-model)
             (not (str/blank? default-model))
             (= v (vendors/vendor-of t default-model)))
      (assoc rt :route/model (vendors/native-model t v (:route/substrate rt) default-model))
      rt)))

(defn plan
  "Route CTX against table T and catalog C. Result over
   {:ctx routed-ctx :route rt :key-entry entry-or-nil}.

   OPTS: :auth the default auth when CTX has none; :default-request the
   {:provider :model} an unnamed CTX is routed as (usually unnamed, so a host
   default never admits a key-only vendor; a default-request carrying
   :named? true — the operator's configured ling default — does admit one);
   :default-model the host's configured default, sent instead of the route's
   table default when the request names no model and it belongs to the routed
   vendor (`with-default-model`); :fallback-models the host chain, filtered by
   `fallbacks` for a table vendor."
  [t c ctx {:keys [auth default-request default-model fallback-models]}]
  (let [named (named? ctx)
        req   (request-of (if named ctx (merge ctx default-request)) auth
                          (or named (:named? default-request)))]
    (r/let-ok [rt0 (route/route t c req)]
      (let [rt    (with-default-model t rt0 (:model req) default-model)
            chain (or (:fallback-models ctx) fallback-models)
            fbs   (when (and (some? chain) (contains? t (:route/vendor rt)))
                    (fallbacks t c rt chain))]
        (r/ok {:ctx       (apply-route ctx rt fbs)
               :route     rt
               :key-entry (key-entry t rt)})))))

(defn with-key
  "The routed ctx of PLANNED, carrying KEY when its route needs one. A key
   route with no KEY is refused :route/key-unavailable, naming the env var and
   hive secret that would supply it."
  [{:keys [ctx route key-entry]} key]
  (cond
    (nil? key-entry) (r/ok ctx)
    (and (string? key) (seq key)) (r/ok (assoc ctx :api-key key))
    :else
    (r/err :route/key-unavailable
           {:vendor (:route/vendor route)
            :env    (:env key-entry)
            :secret (:secret key-entry)
            :fix    (str "set " (:env key-entry) " or the hive secret "
                         (some-> (:secret key-entry) name))})))
