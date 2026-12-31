;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.spawn-auth-mode-test
  "The routed :auth-mode reaches the loop config and the Anthropic client:
   an OAuth ling never carries a key into its LLM params, and the Anthropic
   client under :oauth never picks a key."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.auth.oauth :as oauth]
            [hive-agent.loop.spawn :as spawn]))

(def gen-call
  (gen/let [mode    (gen/elements [nil :oauth :api-key])
            ctx-key (gen/elements [nil "ctx-key"])
            opt-key (gen/elements [nil "opt-key"])]
    {:ctx  (cond-> {:id "l" :provider :anthropic :model "claude-sonnet-5-5"}
             mode    (assoc :auth-mode mode)
             ctx-key (assoc :api-key ctx-key))
     :opts (cond-> {:task "t"} opt-key (assoc :api-key opt-key))}))

(defspec an-oauth-config-never-carries-a-key 200
  (prop/for-all [{:keys [ctx opts]} gen-call]
    (let [cfg (spawn/build-spawn-config ctx opts nil)]
      (and (= (:auth-mode ctx) (:auth-mode cfg))
           (if (= :oauth (:auth-mode ctx))
             (not (contains? cfg :api-key))
             (= (or (:api-key ctx) (:api-key opts)) (:api-key cfg)))))))

(deftest the-routed-key-wins-over-the-host-injection
  (is (= "ctx-key" (:api-key (spawn/build-spawn-config
                              {:id "l" :auth-mode :api-key :api-key "ctx-key"}
                              {:api-key "opt-key"} nil)))))

(deftest the-anthropic-client-obeys-the-auth-mode
  ;; bin/run-tests sandboxes HOME and unsets ANTHROPIC_API_KEY: no token, no env key.
  (testing ":oauth never takes the explicit key"
    (is (nil? (oauth/resolve-auth {:auth-mode :oauth :api-key "explicit-k"}))))
  (testing ":api-key takes the explicit key"
    (is (str/includes? (pr-str (oauth/resolve-auth {:auth-mode :api-key :api-key "explicit-k"}))
                       "explicit-k")))
  (testing "no mode keeps the decided order: an explicit key first"
    (is (str/includes? (pr-str (oauth/resolve-auth {:api-key "explicit-k"})) "explicit-k"))))
