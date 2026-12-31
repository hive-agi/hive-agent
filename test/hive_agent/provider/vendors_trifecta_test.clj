;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.vendors-trifecta-test
  "Trifectas for the vendor table readers: vendor-of and native-model, plus
   the agreement with hive-mcp's own subscription family list (snapshot) and
   the schema registry."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.vendors-schema :as vschema]
            [hive-agent.runtime.worker :as worker]
            [hive-spi.schema.registry :as reg]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]
            [clojure.string :as str]))

(def t vendors/seed-table)

;;; ------------------------------------------------------------- vendor-of

(defn vendor-of
  "vendor-of over the seed table: the trifecta's one-argument target."
  [x]
  (vendors/vendor-of t x))

(def vendor-spellings
  ["claude" "anthropic" "opus" "sonnet" "haiku" "fable" "claude-opus-5-5"
   "anthropic/claude-x" "chatgpt" "codex" "openai" "gpt" "gpt-6-sol" "gpt-5.5"
   "o3" "o4-mini" "codex-mini" "chatgpt:gpt-x" "openai/gpt-4o" "gpt-oss-20b"
   "openai/gpt-oss-120b" "kimi" "moonshot" "k3" "kimi-k2" "kimi-code/k3"
   "kimi:k3" "moonshotai/kimi-k2.5" "openrouter:anthropic/x" "venice:llama"
   "deepseek/deepseek-chat" "llama-3.1-70b" "" :claude :kimi :chatgpt :codex
   :anthropic :openai :moonshot :openrouter :groq])

(defn- with-families
  "Seed table with F applied to every vendor's :families."
  [f]
  (update-vals t #(update % :families f)))

(defn- kimi->openai [x]
  (let [v (vendors/vendor-of t x)] (if (= :moonshot v) :openai v)))

(defn- families-dropped [x]
  (vendors/vendor-of (with-families #(assoc % :prefixes [] :names {} :strip [])) x))

(defn- gpt-oss-claimed [x]
  (vendors/vendor-of (with-families #(dissoc % :exclude)) x))

(deftrifecta vendor-of
  hive-agent.provider.vendors-trifecta-test/vendor-of
  {:golden-path "test/golden/provider/vendor-of.edn"
   :cases       (into {} (map (fn [x] [(pr-str x) x])) vendor-spellings)
   :gen         (gen/elements vendor-spellings)
   :pred        #(or (nil? %) (contains? t %))
   :num-tests   100
   :mutations   [["kimi->openai"     kimi->openai]
                 ["families-dropped" families-dropped]
                 ["gpt-oss-claimed"  gpt-oss-claimed]]})

;;; ---------------------------------------------------------- native-model

(defn native-model
  "native-model over the seed table on one [vendor substrate model] triple."
  [[v s model]]
  (vendors/native-model t v s model))

(def substrates [:substrate/oauth-direct :substrate/oauth :substrate/key])

(def models-of
  "Spellings a caller may send for each vendor."
  {:anthropic [nil "" "claude" "anthropic" "opus" "Sonnet" "haiku" "fable"
               "anthropic/claude-x" "claude-opus-5-5" :claude "anthropic:claude-opus-5-5"
               "claude:opus" "Claude-Sonnet-4-6"]
   :openai    [nil "chatgpt" "codex" "gpt" "openai" "chatgpt:gpt-x" "codex/gpt-y"
               "openai/gpt-4o" "o3" "gpt-6-sol" "openai:gpt-5" "gpt:gpt-5" "GPT-5"]
   :moonshot  [nil "kimi" "moonshot" "k3" "kimi-code/k3" "kimi:k3" "kimi/k3"
               "moonshotai/kimi-k2.5" "kimi-for-coding" "moonshot:k3" "MOONSHOT:K3"]})

(def triples
  (vec (for [[v ms] models-of s substrates m ms] [v s m])))

(defn- forward-alias-verbatim [[v s model]]
  (if (and model (vendors/alias? t v model)) model (vendors/native-model t v s model)))

(defn- ignore-model-prefix [[v s model]]
  (vendors/native-model (update-vals t (fn [e] (update e :routes update-vals #(dissoc % :model-prefix))))
                        v s model))

(defn- nil-stays-nil [[v s model]]
  (when (some? model) (vendors/native-model t v s model)))

(defn- strip-skipped [[v s model]]
  (vendors/native-model (with-families #(assoc % :strip [])) v s model))

(defn- vendor-colon-prefixed?
  "True when S starts with any table vendor's spelling followed by `:`."
  [s]
  (and (string? s)
       (boolean (some (fn [v] (some #(str/starts-with? (str/lower-case s) (str % ":"))
                                    (vendors/vendor-names t v)))
                      (keys t)))))

(defn- vendor-colon-kept
  "Pre-fix: a `<vendor spelling>:` prefix the hand :strip list missed was sent on."
  [[v s model]]
  (let [out (vendors/native-model t v s model)
        p   (when (string? model)
              (first (filter #(str/starts-with? (str/lower-case model) (str % ":"))
                             (vendors/vendor-names t v))))]
    (if p (str p ":" out) out)))

(defn- case-kept
  "Pre-fix: a bare id kept the caller's case (\"MOONSHOT:K3\" -> \"K3\")."
  [[v s model]]
  (vendors/native-model (update-vals t #(dissoc % :lower-case-ids?)) v s model))

(deftrifecta native-model
  hive-agent.provider.vendors-trifecta-test/native-model
  {:golden-path "test/golden/provider/native-model.edn"
   :cases       (into {} (map (fn [tr] [(pr-str tr) tr])) triples)
   :gen         (gen/elements triples)
   :pred        #(and (worker/model-id? %)
                      (= % (str/lower-case %))
                      (not (vendors/alias? t (vendors/vendor-of t %) %))
                      (not (vendor-colon-prefixed? %)))
   :num-tests   150
   :mutations   [["forward-alias-verbatim" forward-alias-verbatim]
                 ["ignore-model-prefix"    ignore-model-prefix]
                 ["nil-stays-nil"          nil-stays-nil]
                 ["strip-skipped"          strip-skipped]
                 ["vendor-colon-kept"      vendor-colon-kept]
                 ["case-kept"              case-kept]]})


(deftest native-model-reads-the-plan-table
  (testing "the section 6 normalization table, row by row"
    (doseq [m ["kimi" nil "kimi-code/k3" "kimi:k3"]]
      (is (= "k3" (vendors/native-model t :moonshot :substrate/oauth-direct m)))
      (is (= "kimi-code/k3" (vendors/native-model t :moonshot :substrate/oauth m)))
      (is (= "k3" (vendors/native-model t :moonshot :substrate/key m))))
    (is (= "gpt-x" (vendors/native-model t :openai :substrate/oauth-direct "chatgpt:gpt-x")))
    (doseq [s substrates]
      (is (= (:default-model (vendors/route-entry t :openai s))
             (vendors/native-model t :openai s "chatgpt")))
      (is (= (:default-model (vendors/route-entry t :google s))
             (vendors/native-model t :google s nil)))
      (is (= (get-in t [:anthropic :families :names "opus"])
             (vendors/native-model t :anthropic s "opus")))
      (is (= "claude-x" (vendors/native-model t :anthropic s "anthropic/claude-x")))
      (is (= (:default-model (vendors/route-entry t :anthropic s))
             (vendors/native-model t :anthropic s nil))))))

(defspec native-model-is-idempotent-and-keeps-its-vendor 200
  (prop/for-all [[v s m] (gen/elements triples)]
    (let [once (vendors/native-model t v s m)]
      (and (= once (vendors/native-model t v s once))
           (= v (vendors/vendor-of t once))))))

;;; ------------------------------------------------- agreement with hive-mcp

(def core-snapshot
  (delay (edn/read-string (slurp (io/file "test/golden/provider/hive-mcp-subscription-routes.edn")))))

(deftest the-table-agrees-with-hive-mcp-subscription-routes
  (let [{:keys [vendor-map routes claims model-aliases default-models]} @core-snapshot]
    (doseq [{:keys [provider aliases families]} routes
            spelling (concat aliases families)]
      (is (= (vendor-map provider) (vendors/vendor-of t spelling))
          (str spelling " is " provider " in hive-mcp")))
    (doseq [[id provider] claims]
      (is (= (some-> provider vendor-map) (vendors/vendor-of t id))
          (str id " is claimed by " provider " in hive-mcp")))
    (testing "core's model aliases and defaults name the same vendor (ids may differ)"
      (doseq [[alias id] model-aliases]
        (is (= (vendors/vendor-of t id) (vendors/vendor-of t alias))))
      (doseq [[provider id] default-models]
        (is (= (vendor-map provider) (vendors/vendor-of t id)))))))

;;; ------------------------------------------------------------ descriptions

;;; ------------------------------------------------------ auth-description

(defn occurrences
  "How many times SUB occurs in S, non-overlapping."
  [s sub]
  (loop [i 0 n 0]
    (if-let [j (str/index-of s sub i)]
      (recur (+ j (count sub)) (inc n))
      n)))

(deftest descriptions-are-built-from-the-table
  (let [kv   [:openrouter :venice :groq :anthropic :kimi]
        auth (vendors/auth-description t kv)
        prov (vendors/provider-description t)]
    (doseq [[_ e] t a (:aliases e)]
      (is (str/includes? auth a))
      (is (str/includes? prov a)))
    (doseq [[_ e] t :let [env (get-in e [:routes :substrate/key :env])]]
      (is (str/includes? auth env)))
    (testing "key-only vendors are named once, in the auth text only"
      (is (= 1 (occurrences auth "openrouter")))
      (is (zero? (occurrences prov "openrouter")))
      (is (= [:groq :openrouter :venice] (vendors/key-only-vendors t kv))))))

(defn auth-text
  "auth-description over the seed table for KEY-VENDORS."
  [key-vendors]
  (vendors/auth-description t key-vendors))

(def key-vendor-sets
  {:none       []
   :mixed      [:openrouter :venice :groq :anthropic :kimi]
   :table-only [:anthropic :openai :moonshot]
   :one        [:groq]})

(defn- complete-auth-text?
  "Names every alias and key variable, says where it applies, and lists each
   key-only provider exactly once."
  [d]
  (and (string? d)
       (str/includes? d "[ling-wave dispatch]")
       (str/includes? d "`agent spawn` takes no auth")
       (every? #(str/includes? d %) (mapcat :aliases (vals t)))
       (every? #(str/includes? d (get-in % [:routes :substrate/key :env])) (vals t))
       (let [listing (str "Key-only providers (")]
         (= 1 (occurrences d listing)))))

(defn- key-only-listed-twice [kv]
  (let [kos (str/join ", " (map name (vendors/key-only-vendors t kv)))]
    (str (vendors/auth-description t kv) " Key-only providers (" kos ").")))

(defn- aliases-dropped [kv]
  (reduce #(str/replace %1 %2 "") (vendors/auth-description t kv) ["codex" "moonshot"]))

(deftrifecta auth-description
  hive-agent.provider.vendors-trifecta-test/auth-text
  {:golden-path "test/golden/provider/auth-description.edn"
   :cases       key-vendor-sets
   :gen         (gen/elements (vals key-vendor-sets))
   :pred        complete-auth-text?
   :num-tests   20
   :mutations   [["key-only-listed-twice" key-only-listed-twice]
                 ["aliases-dropped"       aliases-dropped]]})

;;; ----------------------------------------------------------- family-vendor

(defn family-vendor
  "family-vendor over the seed table."
  [model]
  (vendors/family-vendor t model))

(def family-ids
  ["anthropic/claude-sonnet-4.6" "openrouter:anthropic/claude-x" "openai-gpt-6-sol"
   "gpt-oss-120b" "openai/gpt-oss-20b" "openai-gpt-oss-20b" "moonshotai/kimi-k2.5"
   "kimi-for-coding" "meta-llama/llama-3.1-405b" "Claude-Opus-5-5" "claude-x/llama" ""
   nil "x/" "deepseek/deepseek-chat" "kimi-k2.6"])

(defn- whole-id-read [model]
  (vendors/vendor-of t model))

(defn- dash-spelling-ignored [model]
  (when-let [s (vendors/token model)]
    (vendors/vendor-of t (subs s (inc (or (str/last-index-of s "/") -1))))))

(deftrifecta family-vendor
  hive-agent.provider.vendors-trifecta-test/family-vendor
  {:golden-path "test/golden/provider/family-vendor.edn"
   :cases       (into {} (map (fn [m] [(pr-str m) m])) family-ids)
   :gen         (gen/elements family-ids)
   :pred        #(or (nil? %) (contains? t %))
   :num-tests   50
   :mutations   [["whole-id-read"         whole-id-read]
                 ["dash-spelling-ignored" dash-spelling-ignored]]})

(deftest readers-derive-from-the-table
  (is (= #{:anthropic :chatgpt :kimi :gemini} (vendors/direct-oauth-sources t)))
  (is (= :moonshot (get (vendors/oauth-aliases t) :kimi)))
  (is (= :openai (get (vendors/oauth-aliases t) :codex)))
  (is (= :google (get (vendors/oauth-aliases t) :gemini)))
  (is (= ["gpt-oss"] (:exclude (vendors/subscription-only-prefixes t)))))

;;; ---------------------------------------------------------------- schemas

(deftest every-schema-is-reachable-by-its-registered-name
  (doseq [[k schema] vschema/registered]
    (is (some? (reg/schema k)) (str k " does not resolve"))
    (is (some? (m/schema schema)) (str k " is not a valid schema"))))

(deftest the-seed-table-validates
  (is (m/validate vschema/VendorTable t)
      (pr-str (m/explain vschema/VendorTable t))))
