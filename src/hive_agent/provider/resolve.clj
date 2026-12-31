;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.resolve
  "L1 Promote: choose the ProviderRef a wave member runs on.

   A thin delegate to `hive-agent.provider.route/route`, which owns the
   decision. Pure."
  (:require [hive-agent.provider.route :as route]
            [hive-dsl.result :as r]))

(defn ->request
  "X as a route request: a request map is kept, any other value is a provider
   spelling the caller named."
  [x]
  (if (map? x) x {:provider x :named? true}))

(defn resolve-route
  "The route for X (a request map or a provider spelling) against vendor table
   T and catalog CAT. Result over :hive-agent.provider/route."
  [t cat x]
  (route/route t cat (->request x)))

(defn resolve-provider
  "The ProviderRef X resolves to against T and CAT. Result over a ProviderRef."
  [t cat x]
  (r/map-ok (resolve-route t cat x) route/->ref))
