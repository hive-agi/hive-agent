;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.resolve-auth-trifecta-test
  "Trifecta for oauth/resolve-auth over injected credential sources: :oauth
   never reads the environment key, :api-key never reads the token, and the
   chosen credential becomes its AuthType."
  (:require [clojure.test.check.generators :as gen]
            [hive-agent.auth.oauth :as oauth]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test :refer [deftest is]]))

(defn- run-with
  "RESOLVE over IN {:mode :explicit :env :token} with counting sources:
   [auth-type env-read? token-read?]."
  [resolve {:keys [mode explicit env token]}]
  (let [reads (atom #{})
        out   (resolve {:api-key explicit :auth-mode mode :profile "p"}
                       {:env-key (fn [] (swap! reads conj :env) env)
                        :token   (fn [profile] (swap! reads conj [:token profile]) token)})]
    [(when out (into (sorted-map) out))
     (contains? @reads :env)
     (contains? @reads [:token "p"])]))

(defn resolve-case
  "resolve-auth over IN with counting sources."
  [in]
  (run-with oauth/resolve-auth in))

(def cube
  (vec (for [mode [nil :oauth :api-key]
             explicit [nil "explicit-key"]
             env [nil "env-key"]
             token [nil "oauth-token"]]
         {:mode mode :explicit explicit :env env :token token})))

(defn- env-read-under-oauth
  "Pre-fix shape: the environment key read whatever the mode."
  [in]
  (let [[out _ token-read?] (run-with oauth/resolve-auth in)]
    [out true token-read?]))

(defn- mode-dropped [in]
  (run-with oauth/resolve-auth (dissoc in :mode)))

(defn- crossed? [[out env-read? token-read?] mode]
  (case mode
    :oauth   (or env-read? (contains? out :key))
    :api-key (or token-read? (contains? out :token))
    false))

(def gen-input (gen/elements cube))

(deftrifecta resolve-auth
  hive-agent.auth.resolve-auth-trifecta-test/resolve-case
  {:golden-path "test/golden/auth/resolve-auth.edn"
   :cases       (into {} (map (fn [in] [(pr-str (mapv in [:mode :explicit :env :token])) in])) cube)
   :gen         gen-input
   :pred        (fn [[out e t]] (and (or (nil? out) (map? out)) (boolean? e) (boolean? t)))
   :num-tests   100
   :mutations   [["env-read-under-oauth" env-read-under-oauth]
                 ["mode-dropped"         mode-dropped]]})

(defn mode-never-crosses?
  "True for every cube input: the mode never reads or yields the other credential."
  []
  (every? #(not (crossed? (resolve-case %) (:mode %))) cube))

(clojure.test/deftest a-mode-never-reads-the-other-credential
  (clojure.test/is (mode-never-crosses?)))
