;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.quota-account
  "Read the stable account identity used by the default direct OAuth route.
   A token fingerprint is useful in auth recovery logs, but rotation is not
   evidence of a different quota. Unknown identities stay vendor-wide."
  (:require [clojure.string :as str]
            [hive-agent.auth.credential-source :as credentials]
            [hive-agent.auth.oauth :as oauth]))

(defn chatgpt-id
  "The account ID behind Responses authentication, or nil. A login without
   a usable token cannot establish its account for admission."
  [token account]
  (when (and (string? token) (not (str/blank? token))
             (string? account) (not (str/blank? account)))
    account))

(defn active-id
  "The host-selected account ID for a direct OAuth vendor, read without
   forcing a refresh. An unreadable, unidentifiable or unsupported login is
   unknown. No spawn argument supplies a profile or an account to this port."
  [vendor]
  (try
    (case vendor
      :anthropic (oauth/quota-account-id (oauth/read-credentials nil))
      :openai (let [{:keys [token account]} (credentials/current (credentials/chatgpt-source))]
                (chatgpt-id token account))
      nil)
    (catch Exception _ nil)))

(def ^:dynamic *active-id*
  "The shared host read port for admission and the park watcher."
  active-id)
