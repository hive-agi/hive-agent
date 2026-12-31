;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.catalog
  "L1 Collect: the [vendor substrate] pairs this host can actually run.

   Derived from the vendor table (provider.vendors): a table route is admitted
   when the host reaches its source, and every key vendor no table vendor
   claims is admitted on its key. Pure: the caller supplies the table and the
   host configuration; nothing here reads them."
  (:require [hive-agent.provider.ref :as ref]
            [hive-agent.provider.vendors :as vendors]))

(defn- reachable?
  "Whether the host can launch SOURCE on substrate S."
  [s source {:keys [subscriptions key-vendors direct-oauth-providers]}]
  (case s
    :substrate/oauth        (contains? (:providers subscriptions) source)
    :substrate/oauth-direct (contains? (set direct-oauth-providers) source)
    :substrate/key          (contains? (set key-vendors) source)
    false))

(defn catalog
  "Every runnable entry: its ProviderRef and the flat source it launches under.

   Table routes are admitted when their source is reachable: :substrate/oauth
   when SUBSCRIPTIONS mounts it, :substrate/oauth-direct when it is in
   DIRECT-OAUTH-PROVIDERS, :substrate/key when it is in KEY-VENDORS. Every key
   vendor no table vendor claims is admitted as its own [vendor :substrate/key]."
  [{:keys [table key-vendors] :as host}]
  (vec
   (concat
    (for [v (sort (keys table))
          s vendors/substrate-order
          :let [{:keys [source]} (vendors/route-entry table v s)]
          :when (and source (reachable? s source host))]
      {:ref (ref/->ref v s) :source source})
    (map (fn [kv] {:ref (ref/->ref kv :substrate/key) :source kv})
         (vendors/key-only-vendors table key-vendors)))))

(defn refs [cat] (mapv :ref cat))

(defn entry
  "The catalog entry for REF, or nil."
  [cat r]
  (first (filter #(= r (:ref %)) cat)))

(defn available? [cat r] (some? (entry cat r)))

(defn source
  "The flat name REF launches under, or nil when REF is not runnable."
  [cat r]
  (:source (entry cat r)))

(defn vendors [cat] (into #{} (map (comp ref/vendor :ref)) cat))

(defn substrates-for
  "Every substrate VENDOR can be reached on."
  [cat v]
  (into #{}
        (comp (map :ref)
              (filter #(= v (ref/vendor %)))
              (map ref/substrate))
        cat))

(defn addressable
  "Every provider spelling a wave member may legally name: each entry's
   source, each vendor, and every TABLE alias of a vendor present in CAT."
  [table cat]
  (let [present (vendors cat)]
    (into (into present (map :source) cat)
          (comp (filter (fn [[_ v]] (contains? present v)))
                (map key))
          (vendors/oauth-aliases table))))
