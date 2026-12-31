;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.choice
  "L0: which credential a request is paid with, given the ones on hand.

   Pure. The caller collects the explicit key, the environment key and the
   OAuth token at its boundary and passes them in as values."
  (:require [malli.core :as m]))

(defn- present
  "S when it is a non-blank string, else nil."
  [s]
  (when (and (string? s) (seq s)) s))

(m/=> present [:=> [:cat :any] [:maybe [:string {:min 1}]]])

(defn choose-auth
  "The credential MODE allows, from EXPLICIT (a key the caller passed),
   ENV-KEY (the vendor's key variable) and TOKEN (an OAuth access token).

   MODE :oauth   -> the token, or unavailable; never a key.
   MODE :api-key -> EXPLICIT, then ENV-KEY, or unavailable; never the token.
   MODE nil      -> EXPLICIT, then TOKEN, then ENV-KEY.

   Returns {:auth/kind :oauth|:api-key :value s} or
   {:auth/unavailable :auth/no-oauth-token|:auth/no-api-key|:auth/no-credential}."
  [{:keys [mode explicit env-key token]}]
  (let [explicit (present explicit)
        env-key  (present env-key)
        token    (present token)
        key-of   (fn [v] {:auth/kind :api-key :value v})
        oauth-of (fn [v] {:auth/kind :oauth :value v})]
    (case mode
      :oauth   (if token (oauth-of token) {:auth/unavailable :auth/no-oauth-token})
      :api-key (if-let [k (or explicit env-key)]
                 (key-of k)
                 {:auth/unavailable :auth/no-api-key})
      (cond explicit (key-of explicit)
            token    (oauth-of token)
            env-key  (key-of env-key)
            :else    {:auth/unavailable :auth/no-credential}))))

(def AuthChoice
  "What choose-auth answers: the credential to pay with, or why there is none."
  [:or
   [:map [:auth/kind [:enum :oauth :api-key]] [:value [:string {:min 1}]]]
   [:map [:auth/unavailable [:enum :auth/no-oauth-token :auth/no-api-key :auth/no-credential]]]])

(m/=> choose-auth
  [:=> [:cat [:map
              [:mode {:optional true} :any]
              [:explicit {:optional true} :any]
              [:env-key {:optional true} :any]
              [:token {:optional true} :any]]]
   AuthChoice])
