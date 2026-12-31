;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.llm.provider-schema-test
  "The provider seam's coverage, synthesized from its own schemas.

   Everything here is derived from `hive-agent.llm.provider-schema`, so a
   schema change re-aims the tests rather than leaving them asserting a stale
   shape. The hand-written deftests cover what a schema cannot state: that the
   registry resolves, and that resolution's precedence rules hold."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.llm.openrouter :as or]
            [hive-agent.llm.provider-schema :as pschema]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Generable inputs
;; =============================================================================

(def GenerableModel
  "A model string, sometimes carrying a registered provider prefix. Generation
   stays on real prefixes: an unregistered one is the branch we assert by hand.
   No subscription family (gpt-*, claude-*, kimi-*): an aggregator refuses
   those, which provider-deny-trifecta-test owns."
  [:string {:min 1
            :gen/elements ["deepseek-chat" "venice:llama" "openrouter:x/y" "a:b:c"
                           "ollama-compat:qwen" "weird::model"]}])

(def GenerableParams
  [:map {:closed false}
   [:model GenerableModel]])

;; =============================================================================
;; Synthesized: parse-model-prefix
;; =============================================================================

(defn- prefix-preserves-the-string
  "Whatever comes back can be put back together: either the prefix named a real
   provider and the model lost exactly that prefix, or nothing was consumed."
  [[in] out]
  (let [{:keys [provider model]} out]
    (if provider
      (= in (str (name provider) ":" model))
      (= in model))))

(deftrifecta-from-schema prefix
  hive-agent.llm.openrouter/parse-model-prefix
  {:in        [:cat GenerableModel]
   :out       pschema/ModelPrefix
   :rel       prefix-preserves-the-string
   :mutation  true
   :num-tests 120})

;; =============================================================================
;; Synthesized: resolve-provider
;; =============================================================================

(defn- resolution-is-registered
  "A resolved provider always carries the registry entry it resolved to — the
   pair is the whole point of the fn, and a nil entry would surface only as a
   NullPointer three frames later."
  [_in out]
  (and (keyword? (:provider out))
       (map? (:registry out))))

(deftrifecta-from-schema resolution
  hive-agent.llm.openrouter/resolve-provider
  {:in        [:cat GenerableParams]
   :out       pschema/ResolvedProvider
   :rel       resolution-is-registered
   :mutation  true
   :num-tests 120})

;; =============================================================================
;; What a schema cannot say
;; =============================================================================

(deftest every-schema-is-reachable-by-its-registered-name
  (testing "the registry is the single name for each schema"
    (doseq [[k schema] pschema/registered]
      (is (some? (reg/schema k)) (str k " does not resolve"))
      (is (some? (m/schema schema)) (str k " is not a valid schema")))))

(deftest an-unregistered-prefix-is-part-of-the-model-name
  (testing "a colon is legal inside a model name, so an unknown prefix must not
            be eaten — `anthropic/claude:beta` is one model, not a provider"
    (let [{:keys [provider model]} (or/parse-model-prefix "nosuchprovider:m")]
      (is (nil? provider))
      (is (= "nosuchprovider:m" model)))))

(deftest explicit-provider-beats-the-prefix
  (testing "precedence: :provider param, then prefix, then the default"
    (is (= :openrouter (:provider (or/resolve-provider {:provider :openrouter
                                                        :model "venice:llama"}))))
    (is (= :venice (:provider (or/resolve-provider {:model "venice:llama"}))))
    (is (= :openrouter (:provider (or/resolve-provider {:model "plain-model"}))))))

(deftest an-unknown-explicit-provider-is-refused-loudly
  (testing "a typo in :provider must not silently fall back to the default and
            send the request somewhere the caller did not ask for"
    (is (thrown? clojure.lang.ExceptionInfo
                 (or/resolve-provider {:provider :nope :model "m"})))))

(deftest a-response-with-no-choices-parses-to-nil
  (testing "nil is the contract, not an accident — callers branch on it"
    (is (nil? (or/parse-response "{\"choices\":[]}")))))

(deftest url-templating-interpolates-and-appends
  (let [entry {:api-url "https://x/openai/deployments/{deployment}/chat"
               :url-template {:path-extra "?api-version=2024-10-21"
                              :vars #{:deployment}}}]
    (is (= "https://x/openai/deployments/gpt-4o/chat?api-version=2024-10-21"
           (or/resolve-api-url entry {:deployment "gpt-4o"})))
    (testing "an entry with no template returns its url untouched"
      (is (= "https://y/v1" (or/resolve-api-url {:api-url "https://y/v1"} {}))))))
