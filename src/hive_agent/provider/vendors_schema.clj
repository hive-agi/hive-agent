;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.vendors-schema
  "Malli schemas for the vendor table, a route request and the route it
   resolves to. Registered under `:hive-agent.provider/*` in the hive-spi
   composite registry."
  (:require [hive-spi.schema.registry :as reg]))

(def Substrate
  "A credential substrate."
  [:enum :substrate/oauth :substrate/oauth-direct :substrate/key])

(def RouteEntry
  "How one vendor is reached on one substrate."
  [:map {:closed true}
   [:source :keyword]
   [:default-model {:optional true} :string]
   [:model-prefix {:optional true} :string]
   [:env {:optional true} :string]
   [:secret {:optional true} :keyword]
   [:profile-required? {:optional true} :boolean]])

(def Families
  "A vendor's model families as prefix data."
  [:map {:closed true}
   [:prefixes [:vector :string]]
   [:exclude {:optional true} [:vector :string]]
   [:strip {:optional true} [:vector :string]]
   [:names {:optional true} [:map-of :string :string]]])

(def VendorEntry
  "One vendor of the table. :lower-case-ids? marks a vendor whose model ids
   are lower-case, so a bare id is sent lower-cased."
  [:map {:closed true}
   [:label :string]
   [:default? {:optional true} :boolean]
   [:lower-case-ids? {:optional true} :boolean]
   [:aliases [:set :string]]
   [:families Families]
   [:routes [:map-of Substrate RouteEntry]]
   [:oauth-preference [:vector Substrate]]])

(def VendorTable
  "Canonical vendor keyword -> entry."
  [:map-of :keyword VendorEntry])

(def Auth
  "How a route is paid for."
  [:enum :oauth :api-key])

(def ProviderSpelling
  "What a caller may pass as a provider: a name, or a [vendor substrate] pair."
  [:or :keyword :string [:vector [:or :keyword :string]]])

(def RouteRequest
  "What a caller asks `route` for."
  [:map
   [:model {:optional true} [:maybe [:or :string :keyword]]]
   [:provider {:optional true} [:maybe ProviderSpelling]]
   [:auth {:optional true} [:maybe Auth]]
   [:named? {:optional true} :boolean]])

(def Consent
  "Why the chosen substrate is allowed to bill."
  [:enum :default :explicit :named-key-vendor])

(def Route
  "A resolved route."
  [:map {:closed true}
   [:route/vendor :keyword]
   [:route/substrate Substrate]
   [:route/source :keyword]
   [:route/model [:maybe :string]]
   [:route/auth Auth]
   [:route/consent Consent]])

(def RouteError
  "Every refusal `route` returns."
  [:enum
   :route/unreadable
   :route/unknown-substrate
   :route/unknown-vendor
   :route/auth-conflict
   :route/key-requires-auth
   :route/substrate-unavailable
   :route/model-vendor-mismatch
   :route/unnormalized-model])

(def RouteResult
  "A Result over Route."
  [:or
   [:map [:ok Route]]
   [:map [:error RouteError]]])

(def registered
  "Qualified-keyword names for the schemas of the vendor seam."
  {:hive-agent.provider/substrate     Substrate
   :hive-agent.provider/route-entry   RouteEntry
   :hive-agent.provider/families      Families
   :hive-agent.provider/vendor-entry  VendorEntry
   :hive-agent.provider/vendor-table  VendorTable
   :hive-agent.provider/auth          Auth
   :hive-agent.provider/route-request RouteRequest
   :hive-agent.provider/consent       Consent
   :hive-agent.provider/route         Route
   :hive-agent.provider/route-error   RouteError
   :hive-agent.provider/route-result  RouteResult})

(reg/register-all! registered)
