;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.catalog-trifecta-test
  "Trifectas for the pair reader (ref/pair-parts) and the catalog derived from
   the vendor table (catalog/catalog, catalog/addressable)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.vendors :as vendors]
            [hive-test.trifecta :refer [deftrifecta]]))

(def t vendors/seed-table)

;;; ------------------------------------------------------------- pair-parts

(def pair-spellings
  [[:kimi :oauth] [:kimi :any] ["moonshot" "oauth"] ["Moonshot" "KEY"]
   "moonshot:oauth" "moonshot:oauth-direct" "kimi:any" "openai:substrate/key"
   "moonshot:bogus" ":oauth" "kimi" :kimi [:kimi] [:a :b :c] nil 42 ["" "oauth"]])

(def ^:private original-pair-parts ref/pair-parts)

(defn- string-pair-unread [x]
  (when-not (string? x) (original-pair-parts x)))

(defn- any-dropped [x]
  (let [out (original-pair-parts x)]
    (when-not (= :any (second out)) out)))

(deftrifecta pair-parts
  hive-agent.provider.ref/pair-parts
  {:golden-path "test/golden/provider/pair-parts.edn"
   :cases       (into {} (map (fn [x] [(pr-str x) x])) pair-spellings)
   :gen         (gen/elements pair-spellings)
   :pred        #(or (nil? %) (and (vector? %) (= 2 (count %)) (every? keyword? %)))
   :num-tests   100
   :mutations   [["string-pair-unread" string-pair-unread]
                 ["any-dropped"        any-dropped]]})

(deftest parse-reads-pairs-only-and-canonicalizes-the-vendor
  (let [aliases (vendors/oauth-aliases t)]
    (is (= (ref/->ref :moonshot :substrate/oauth) (:ok (ref/parse [:kimi :oauth] aliases))))
    (is (= (ref/->ref :openrouter :substrate/key) (:ok (ref/parse "openrouter:key" aliases))))
    (is (= :provider/unreadable (:error (ref/parse :kimi aliases)))
        "a bare name is route's question, never read as key-backed")
    (is (= :provider/unknown-substrate (:error (ref/parse [:kimi :bogus] aliases))))))

;;; ---------------------------------------------------------------- catalog

(def hosts
  {:full    {:table t :subscriptions {:providers {:claude {} :codex {} :kimi {}}}
             :key-vendors [:anthropic :openrouter :bedrock]
             :direct-oauth-providers #{:anthropic :chatgpt :kimi :bedrock}}
   :keyed   {:table t :key-vendors [:openai :groq]}
   :cli     {:table t :subscriptions {:providers {:claude {} :glass {}}}}
   :empty   {:table t}})

(defn catalog-of
  "catalog over one named host: the trifecta's one-argument target."
  [k]
  (cat/catalog (get hosts k)))

(def ^:private original-catalog cat/catalog)

(defn- key-only-dropped [k]
  (filterv #(contains? t (ref/vendor (:ref %))) (original-catalog (get hosts k))))

(defn- unreachable-admitted [k]
  (original-catalog (assoc (get hosts k)
                           :subscriptions {:providers {:claude {} :codex {} :kimi {}}}
                           :direct-oauth-providers #{:anthropic :chatgpt :kimi})))

(deftrifecta catalog
  hive-agent.provider.catalog-trifecta-test/catalog-of
  {:golden-path "test/golden/provider/catalog.edn"
   :cases       (into {} (map (fn [k] [k k])) (keys hosts))
   :gen         (gen/elements (keys hosts))
   :pred        #(and (vector? %) (every? (fn [e] (and (:ref e) (keyword? (:source e)))) %))
   :num-tests   50
   :mutations   [["key-only-dropped"     key-only-dropped]
                 ["unreachable-admitted" unreachable-admitted]]})

(deftest the-catalog-speaks-canonical-vendors
  (let [c (catalog-of :full)]
    (testing "direct OAuth is addressed by vendor, launched by its source"
      (is (= :kimi (cat/source c (ref/->ref :moonshot :substrate/oauth-direct))))
      (is (= :chatgpt (cat/source c (ref/->ref :openai :substrate/oauth-direct)))))
    (testing "bedrock is key-only, never oauth-direct"
      (is (= #{:substrate/key} (cat/substrates-for c :bedrock))))
    (testing "a subscription outside the table is not runnable"
      (is (empty? (cat/substrates-for (catalog-of :cli) :glass))))))

(deftest addressable-admits-the-aliases-of-present-vendors
  (let [a (cat/addressable t (catalog-of :full))]
    (is (every? a [:kimi :moonshot :claude :anthropic :chatgpt :codex :gpt :openai :openrouter]))
    (is (not (contains? (cat/addressable t (catalog-of :keyed)) :kimi))
        "an alias of a vendor the host cannot reach is not addressable")))

(defn addressable-of
  "addressable over one named host, sorted: the trifecta's target."
  [k]
  (vec (sort (cat/addressable t (catalog-of k)))))

(defn- absent-aliases-admitted [k]
  (vec (sort (into (cat/addressable t (catalog-of k)) (keys (vendors/oauth-aliases t))))))

(defn- sources-dropped [k]
  (let [c (catalog-of k)]
    (vec (sort (remove (set (remove (cat/vendors c) (map :source c)))
                       (cat/addressable t c))))))

(deftrifecta addressable
  hive-agent.provider.catalog-trifecta-test/addressable-of
  {:golden-path "test/golden/provider/addressable.edn"
   :cases       (into {} (map (fn [k] [k k])) (keys hosts))
   :gen         (gen/elements (keys hosts))
   :pred        #(and (vector? %) (every? keyword? %))
   :num-tests   50
   :mutations   [["absent-aliases-admitted" absent-aliases-admitted]
                 ["sources-dropped"         sources-dropped]]})
