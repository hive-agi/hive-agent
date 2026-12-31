;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.choice-trifecta-test
  "Trifecta for choose-auth over the whole cube mode x explicit x env x token.

   The properties: :oauth never yields a key, :api-key never yields the token."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.auth.choice :as choice]
            [hive-test.trifecta :refer [deftrifecta]]))

(def cube
  (vec (for [mode [nil :oauth :api-key]
             explicit [nil "explicit-key"]
             env-key [nil "env-key"]
             token [nil "oauth-token"]]
         {:mode mode :explicit explicit :env-key env-key :token token})))

(def gen-input
  (gen/let [mode     (gen/elements [nil :oauth :api-key])
            explicit (gen/elements [nil "" "explicit-key"])
            env-key  (gen/elements [nil "" "env-key"])
            token    (gen/elements [nil "" "oauth-token"])]
    {:mode mode :explicit explicit :env-key env-key :token token}))

(defn- well-formed? [out]
  (or (and (#{:oauth :api-key} (:auth/kind out)) (string? (:value out)))
      (keyword? (:auth/unavailable out))))

(def ^:private original
  "choose-auth as loaded; mutants delegate here, never to the redefined var."
  choice/choose-auth)

(defn- env-key-beats-oauth
  "Mutant: the order main ran before the decision, explicit > env > token."
  [{:keys [mode explicit env-key token] :as in}]
  (if mode
    (original in)
    (cond explicit {:auth/kind :api-key :value explicit}
          env-key  {:auth/kind :api-key :value env-key}
          token    {:auth/kind :oauth :value token}
          :else    {:auth/unavailable :auth/no-credential})))

(defn- oauth-falls-back-to-key [{:keys [mode] :as in}]
  (let [out (original in)]
    (if (and (= :oauth mode) (:auth/unavailable out))
      (original (assoc in :mode :api-key))
      out)))

(defn- api-key-falls-back-to-oauth [{:keys [mode] :as in}]
  (let [out (original in)]
    (if (and (= :api-key mode) (:auth/unavailable out))
      (original (assoc in :mode :oauth))
      out)))

(deftrifecta choose-auth
  hive-agent.auth.choice/choose-auth
  {:golden-path "test/golden/auth/choose-auth.edn"
   :cases       (into {} (map (fn [in] [(pr-str (mapv in [:mode :explicit :env-key :token])) in]))
                      cube)
   :gen         gen-input
   :pred        well-formed?
   :num-tests   200
   :mutations   [["env-key-beats-oauth"         env-key-beats-oauth]
                 ["oauth-falls-back-to-key"     oauth-falls-back-to-key]
                 ["api-key-falls-back-to-oauth" api-key-falls-back-to-oauth]]})

(defspec a-mode-never-crosses-to-the-other-credential 300
  (prop/for-all [in gen-input]
    (let [out (choice/choose-auth in)]
      (case (:mode in)
        :oauth   (not= :api-key (:auth/kind out))
        :api-key (not= :oauth (:auth/kind out))
        true))))

(deftest the-decided-order-holds
  (is (= {:auth/kind :oauth :value "t"}
         (choice/choose-auth {:env-key "e" :token "t"}))
      "with no mode the OAuth token beats the environment key")
  (is (= {:auth/unavailable :auth/no-oauth-token}
         (choice/choose-auth {:mode :oauth :explicit "k" :env-key "e"})))
  (is (= {:auth/unavailable :auth/no-api-key}
         (choice/choose-auth {:mode :api-key :token "t"}))))
