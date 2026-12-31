;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.substrate-trifecta-test
  "Trifectas for the substrate seam's two pure guards: model-is-alias? (a
   vendor name is never sent as a model id) and ctx-ref (an unrouted ctx is
   refused, never read as key-backed)."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.substrate :as sub]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.provider.vendors :as vendors]))

;;; -------------------------------------------------------- model-is-alias?

(def model-spellings
  ["kimi" " Claude " "CHATGPT" "moonshot" "gpt" "codex" "openai" "anthropic"
   "claude-opus-5-5" "k3" "kimi-code/k3" "gpt-6-sol" "opus" "sonnet" "" nil :kimi 42])

(defn alias-case
  "model-is-alias? over the seed table: the trifecta's one-argument target."
  [m]
  (sub/model-is-alias? vendors/seed-table m))

(defn- original-alias? [m] (sub/model-is-alias? vendors/seed-table m))

(defn- untrimmed [m]
  (if (and (string? m) (not= m (str/trim m))) false (original-alias? m)))

(defn- family-names-as-aliases [m]
  (or (original-alias? m) (contains? #{"opus" "sonnet" "haiku" "fable"} m)))

(deftrifecta model-is-alias
  hive-agent.provider.substrate-trifecta-test/alias-case
  {:golden-path "test/golden/provider/model-is-alias.edn"
   :cases       (into {} (map (fn [m] [(pr-str m) m])) model-spellings)
   :gen         (gen/elements model-spellings)
   :pred        boolean?
   :num-tests   50
   :mutations   [["untrimmed"                untrimmed]
                 ["family-names-as-aliases" family-names-as-aliases]]})

;;; ----------------------------------------------------------------- ctx-ref

(defn ref-or-refusal
  "The rendered ref ctx-ref answers for CTX, or the refusal's :error."
  [ctx]
  (try (ref/render (sub/ctx-ref ctx))
       (catch clojure.lang.ExceptionInfo e (:error (ex-data e)))))

(def ctxs
  {:routed-oauth  {:id "a" :provider :claude :provider/ref (ref/->ref :anthropic :substrate/oauth)}
   :routed-key    {:id "b" :provider :groq :provider/ref (ref/->ref :groq :substrate/key)}
   :routed-direct {:id "c" :provider :kimi :provider/ref (ref/->ref :moonshot :substrate/oauth-direct)}
   :bare-key      {:id "d" :provider :groq}
   :bare-claude   {:id "e" :provider :anthropic :model "claude-sonnet-4-6"}
   :empty         {:id "f"}})

(defn- unrouted-as-key [ctx]
  (if-let [r (:provider/ref ctx)] (ref/render r) [(:provider ctx) :substrate/key]))

(defn- ref-ignored [_ctx] :route/unresolved)

(deftrifecta ctx-ref
  hive-agent.provider.substrate-trifecta-test/ref-or-refusal
  {:golden-path "test/golden/provider/ctx-ref.edn"
   :cases       ctxs
   :gen         (gen/elements (vals ctxs))
   :pred        #(or (= :route/unresolved %)
                     (and (vector? %) (= 2 (count %)) (every? keyword? %)))
   :num-tests   50
   :mutations   [["unrouted-as-key" unrouted-as-key]
                 ["ref-ignored"     ref-ignored]]})
