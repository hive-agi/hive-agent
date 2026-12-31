;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.alias-freshness-test
  "Pins the bare family aliases of the vendor table (opus, sonnet, haiku,
   fable) against the provider's own model list: each alias must name the
   NEWEST member of its family in the direct Anthropic pricing snapshot.
   Refreshing that snapshot turns this test red until the alias follows it,
   independently of when resellers add the model."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.provider.vendors :as vendors]))

(defn- provider-model-ids
  "Claude releases in the direct Anthropic pricing snapshot, not Venice's catalogue."
  []
  (-> (io/resource "hive_agent/pricing/direct.edn") slurp edn/read-string :anthropic keys set))

(defn- version
  "The numeric version of `id` as a member of `family` (\"claude-opus-5-5\" ->
   [5 5]), or nil when `id` is not a plain release of that family (a variant
   suffix such as -fast is not a release)."
  [family id]
  (let [prefix (str "claude-" family "-")]
    (when (str/starts-with? id prefix)
      (let [parts (str/split (subs id (count prefix)) #"-")]
        (when (every? #(re-matches #"\d+" %) parts)
          (mapv parse-long parts))))))

(defn- newer?
  "True when version a is newer than version b (missing segments read as 0)."
  [a b]
  (let [n (max (count a) (count b))
        pad #(into % (repeat (- n (count %)) 0))]
    (pos? (compare (pad a) (pad b)))))

(defn newest-member
  "The newest plain release of `family` in `ids`, or nil."
  [family ids]
  (reduce (fn [best id]
            (if-let [v (version family id)]
              (if (or (nil? best) (newer? v (version family best))) id best)
              best))
          nil ids))

(deftest newest-member-orders-by-version
  (is (= "claude-fable-5-2"
         (newest-member "fable" ["claude-fable-5" "claude-fable-5-2" "claude-fable-5-1"])))
  (is (= "claude-opus-5-5"
         (newest-member "opus" ["claude-opus-4-8" "claude-opus-5" "claude-opus-5-5"
                                "claude-opus-5-5-fast"])))
  (is (nil? (newest-member "fable" ["claude-opus-5-5"]))))

(deftest every-family-alias-names-the-newest-listed-member
  (let [ids   (provider-model-ids)
        names (get-in vendors/seed-table [:anthropic :families :names])]
    (is (seq names))
    (doseq [[alias target] names]
      (testing alias
        (let [newest (newest-member alias ids)]
          (is (some? newest) (str "the provider lists no " alias " model"))
          (is (= newest target)
              (str "alias " alias " resolves to " target
                   " but the newest listed member is " newest)))))))

(deftest fable-follows-the-current-fable
  (is (= "claude-fable-5-2"
         (vendors/native-model vendors/seed-table :anthropic :substrate/oauth-direct "fable"))))
