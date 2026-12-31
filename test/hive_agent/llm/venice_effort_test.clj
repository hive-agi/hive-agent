;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.venice-effort-test
  "Venice deepseek reasoning effort: the per-model option table, the clamp of
   hive's canonical levels onto the model's accepted options, the
   `reasoning_effort` field the venice request body carries, and the operator
   default ([:agent-defaults :ling :effort]) a spawn that names none picks up."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.loop.spawn :as spawn]))

(def ^:private deepseek "deepseek-v4-1-flash-1214")
(def ^:private compat-request #'openrouter/build-request-body)

;;; ------------------------------------------------------------- clamp table

(deftest the-venice-table-maps-every-canonical-level
  (testing "minimal->low, medium->high, xhigh/max/ultra->max, none passes through"
    (is (= "none"  (openrouter/effort-option :venice deepseek :none)))
    (is (= "low"   (openrouter/effort-option :venice deepseek :minimal)))
    (is (= "low"   (openrouter/effort-option :venice deepseek :low)))
    (is (= "high"  (openrouter/effort-option :venice deepseek :medium)))
    (is (= "high"  (openrouter/effort-option :venice deepseek :high)))
    (is (= "max"   (openrouter/effort-option :venice deepseek :xhigh)))
    (is (= "max"   (openrouter/effort-option :venice deepseek :max)))
    (is (= "max"   (openrouter/effort-option :venice deepseek :ultra))))
  (testing "every canonical level has an option on the deepseek row"
    (doseq [l (conj reasoning/effort-order :none)]
      (is (some? (openrouter/effort-option :venice deepseek l))
          (str "no option for " l)))))

(deftest a-model-not-in-the-table-keeps-todays-behaviour
  (testing "no reasoning_effort field, and the effort is ignored explicitly"
    (is (nil? (openrouter/effort-option :venice "z-ai-glm-5-3-flash" :high)))
    (is (nil? (openrouter/effort-option :groq "llama-3.3-70b-versatile" :high)))
    (is (nil? (reasoning/effort-projection :venice "z-ai-glm-5-3-flash" :high)))
    (is (nil? (reasoning/effort-projection :venice deepseek nil)))))

(deftest the-venice-projection-carries-the-option
  (is (= {:reasoning_effort "high"}
         (reasoning/effort-projection :venice deepseek :medium)))
  (is (= {:reasoning_effort "max"}
         (reasoning/effort-projection :venice deepseek :ultra)))
  (is (= {:reasoning_effort "none"}
         (reasoning/effort-projection :venice deepseek :none))))

;;; ----------------------------------------------------------- the venice body

(defn- venice-body
  "The request body a venice request with PARAMS builds for MODEL."
  [params model]
  (compat-request (merge {:messages [{:role "user" :content "q"}]} params)
                  model {:provider :venice}))

(deftest the-venice-request-body-carries-reasoning-effort
  (testing "a spawn-named effort reaches the wire, clamped to the model's options"
    (is (= "high" (:reasoning_effort (venice-body {:effort :medium} deepseek))))
    (is (= "max"  (:reasoning_effort (venice-body {:effort :ultra} deepseek))))
    (is (= "low"  (:reasoning_effort (venice-body {:effort :minimal} deepseek)))))
  (testing "an operator-configured openai-compat effort reaches the wire too"
    (is (= "max" (:reasoning_effort (venice-body {:reasoning {:effort :max}} deepseek)))))
  (testing "a model the table does not name gets no field"
    (is (not (contains? (venice-body {:effort :high} "z-ai-glm-5-3-flash")
                        :reasoning_effort)))))

;;; -------------------------------------------- spawn effort -> venice wire

(defn- spawn-config
  "The loop config a spawn of MODEL on :venice builds, with OPTS."
  [model opts]
  (spawn/build-spawn-config
   {:id "ling-1" :model model :provider :venice :cwd "/tmp"}
   (merge {:task "t"} opts)
   nil))

(deftest spawn-effort-reaches-the-venice-wire
  (let [cfg  (spawn-config deepseek {:effort :medium})
        body (venice-body {:effort (:effort cfg)} (:model cfg))]
    (is (= :medium (:effort cfg)))
    (is (= "high" (:reasoning_effort body))))
  (testing "an unknown level is refused at the spawn boundary"
    (is (= :reasoning/invalid-effort
           (:error (ex-data (try (spawn-config deepseek {:effort :extreme})
                                 nil
                                 (catch Exception e e))))))))

;;; ------------------------------------------------------- the config default

(deftest the-default-ling-effort-is-read-from-config
  (is (= :high (with-redefs [config/config-edn-value (fn [_] "high")]
                 (config/resolve-agent-default-effort))))
  (is (= :medium (with-redefs [config/config-edn-value (fn [_] :medium)]
                   (config/resolve-agent-default-effort))))
  (is (nil? (with-redefs [config/config-edn-value (fn [_] nil)]
              (config/resolve-agent-default-effort)))))

(deftest a-spawn-that-names-no-effort-uses-the-config-default
  (testing "the default fills :effort when the spawn names none"
    (is (= :high (:effort (spawn-config deepseek {:default-effort :high})))))
  (testing "a spawn-named effort wins over the default"
    (is (= :low (:effort (spawn-config deepseek {:effort :low
                                                 :default-effort :high})))))
  (testing "no default and no spawn effort leaves the key out"
    (is (not (contains? (spawn-config deepseek {}) :effort)))))
