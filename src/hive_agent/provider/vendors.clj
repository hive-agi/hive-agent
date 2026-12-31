;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.vendors
  "L0: the vendor table and pure readers over it.

   A vendor entry names its aliases, its model families (prefix data, never
   regex), its routes per substrate and the substrate order an OAuth request
   tries. Every reader takes the table as its first argument and closes over
   no vendor list of its own."
  (:require [clojure.string :as str]
            [hive-agent.provider.vendors-schema :as vs]
            [malli.core :as m]))

(def seed-table
  "The vendors served by subscription OAuth, keyed by canonical vendor."
  (let [claude-families {"opus" "claude-opus-5-6"
                         "sonnet" "claude-sonnet-5-6"
                         "haiku" "claude-haiku-5-5"
                         "fable" "claude-fable-5-2"}
        gemini-default "gemini-helium"
        gpt-default "gpt-6.2-sol"]
    {:anthropic {:label "Claude"
                 :default? true
                 :lower-case-ids? true
                 :aliases #{"claude" "anthropic"}
                 :families {:prefixes ["claude-"]
                            :strip ["anthropic/"]
                            :names claude-families}
                 :routes {:substrate/oauth-direct {:source :anthropic :default-model (claude-families "opus")
                                                   :profile-required? true}
                          :substrate/oauth {:source :claude :default-model (claude-families "opus")}
                          :substrate/key {:source :anthropic :default-model (claude-families "sonnet")
                                          :env "ANTHROPIC_API_KEY" :secret :anthropic-api-key}}
                 :oauth-preference [:substrate/oauth-direct :substrate/oauth]}
     :google {:label "Gemini"
              :lower-case-ids? true
              :aliases #{"gemini" "google"}
              :families {:prefixes ["gemini-"]
                         :strip ["google/" "gemini/"]}
              ;; Prefer Antigravity when mounted: the direct Code Assist rail
              ;; refuses personal plans served by Antigravity.
              :routes {:substrate/oauth-direct {:source :gemini :default-model gemini-default}
                       :substrate/oauth {:source :agy :default-model gemini-default}
                       :substrate/key {:source :gemini-openai-shim :default-model gemini-default
                                       :env "GEMINI_API_KEY" :secret :gemini-api-key}}
              :oauth-preference [:substrate/oauth :substrate/oauth-direct]}
     :openai {:label "ChatGPT"
              :lower-case-ids? true
              :aliases #{"chatgpt" "codex" "openai" "gpt"}
              :families {:prefixes ["gpt-" "chatgpt" "codex-" "o1" "o3" "o4"]
                         :exclude ["gpt-oss"]
                         :strip ["openai/" "chatgpt/" "codex/"]}
              :routes {:substrate/oauth-direct {:source :chatgpt :default-model gpt-default}
                       :substrate/oauth {:source :codex :default-model gpt-default}
                       :substrate/key {:source :openai :default-model gpt-default
                                       :env "OPENAI_API_KEY" :secret :openai-api-key}}
              :oauth-preference [:substrate/oauth-direct :substrate/oauth]}
     :moonshot {:label    "Kimi"
                :lower-case-ids? true
                :aliases  #{"kimi" "moonshot"}
                :families {:prefixes ["kimi-" "k3"]
                           :strip    ["moonshotai/" "kimi/" "kimi-code/"]}
                :routes   {:substrate/oauth-direct {:source :kimi :default-model "k3"}
                           :substrate/oauth        {:source :kimi :default-model "k3"
                                                    :model-prefix "kimi-code/"}
                           :substrate/key          {:source :moonshot :default-model "k3"
                                                    :env "MOONSHOT_API_KEY" :secret :moonshot-api-key}}
                :oauth-preference [:substrate/oauth-direct :substrate/oauth]}}))

(def substrate-order
  "Every substrate, in the order readers enumerate them."
  [:substrate/oauth-direct :substrate/oauth :substrate/key])

;;; ------------------------------------------------------------------ tokens

(defn token
  "Lower-cased name of a keyword, or a lower-cased string; nil for anything else."
  [x]
  (cond (keyword? x) (str/lower-case (name x))
        (string? x)  (str/lower-case x)
        :else        nil))

(defn- starts-with-any? [s prefixes]
  (boolean (some #(str/starts-with? s %) prefixes)))

(defn- strip-once
  "S without the first of PREFIXES it starts with (case-insensitive), or nil."
  [s prefixes]
  (let [low (str/lower-case s)]
    (some #(when (str/starts-with? low %) (subs s (count %))) prefixes)))

(defn strip-prefixes
  "S with every leading prefix in PREFIXES removed, repeatedly; case-insensitive."
  [prefixes s]
  (loop [s s]
    (if-let [s' (and (seq s) (strip-once s prefixes))]
      (recur s')
      s)))

;;; ----------------------------------------------------------------- readers

(defn route-entry
  "The route map of vendor V on substrate S, or nil."
  [t v s]
  (get-in t [v :routes s]))

(defn oauth-substrates
  "The substrates an OAuth request for vendor V tries, in order."
  [t v]
  (get-in t [v :oauth-preference] []))

(defn alias?
  "True when X names vendor V itself rather than a model of it."
  [t v x]
  (let [s (token x)]
    (boolean (and s (contains? t v)
                  (or (= s (name v))
                      (contains? (get-in t [v :aliases]) s))))))

(defn vendor-names
  "Vendor V's own spellings: its name, its aliases and the name of every
   route source, lower-case, sorted and distinct. Empty for a vendor absent
   from T."
  [t v]
  (if-let [e (get t v)]
    (vec (sort (into #{(name v)}
                     (concat (:aliases e) (map (comp name :source) (vals (:routes e)))))))
    []))

(defn model-prefixes
  "Every prefix a model id of vendor V may arrive wearing that is not part of
   the id: the table's :strip entries, then `<spelling>:` for each of
   `vendor-names`."
  [t v]
  (into (vec (get-in t [v :families :strip])) (map #(str % ":")) (vendor-names t v)))

(defn profile-required?
  "True when vendor V's route on substrate S carries :profile-required?: its
   OAuth credentials live in a process-wide store, so a member on it needs a
   :profile of its own."
  [t v s]
  (boolean (:profile-required? (route-entry t v s))))

(defn profile-required-sources
  "The source of every route that carries :profile-required?."
  [t]
  (into #{} (comp (mapcat (comp vals :routes)) (filter :profile-required?) (map :source)) (vals t)))

(defn default-vendor
  "The vendor a request naming neither provider nor model runs on: the first
   vendor, in sorted order, whose entry carries :default? true. nil when none does."
  [t]
  (some (fn [v] (when (get-in t [v :default?]) v)) (sort (keys t))))

(defn- claims?
  "True when the lower-cased token S names vendor V of table T or one of its models."
  [t v s]
  (let [entry (get t v)
        {:keys [prefixes exclude names]} (:families entry)
        bare (strip-prefixes (model-prefixes t v) s)]
    (and (not (starts-with-any? bare exclude))
         (or (= s (name v))
             (contains? (:aliases entry) s)
             (contains? names s)
             (not= bare s)
             (starts-with-any? bare prefixes)))))

(defn vendor-of
  "The table vendor X names: a vendor keyword, an alias, a family name or a
   model id (bare or wearing one of the vendor's `model-prefixes`), in keyword
   or string form. nil when X names no table vendor, including a
   `<keyvendor>:<id>` model."
  [t x]
  (when-let [s (token x)]
    (if (and (keyword? x) (contains? t x))
      x
      (some (fn [v] (when (claims? t v s) v)) (sort (keys t))))))

(defn native-model
  "The model id vendor V's route on substrate S is sent. nil, blank or an
   alias becomes the route's :default-model; a family name becomes its id;
   every `model-prefixes` entry is removed and the route's :model-prefix
   added; a vendor marked :lower-case-ids? gets the bare id lower-cased.
   Idempotent. A vendor absent from the table gets MODEL back unchanged."
  [t v s model]
  (let [model (if (keyword? model) (name model) model)]
    (if-not (contains? t v)
      model
      (let [{:keys [names]} (get-in t [v :families])
            route  (route-entry t v s)
            bare   (when (string? model) (strip-prefixes (model-prefixes t v) model))
            bare   (if (and bare (get-in t [v :lower-case-ids?])) (str/lower-case bare) bare)
            core   (cond (str/blank? bare)   (:default-model route)
                         (alias? t v bare)   (:default-model route)
                         :else               (get names (str/lower-case bare) bare))
            prefix (:model-prefix route)]
        (cond (nil? core)                                      nil
              (and prefix (not (str/starts-with? (str/lower-case core) prefix)))
              (str prefix core)
              :else                                            core)))))

(defn direct-oauth-sources
  "Every source keyword that serves a vendor on :substrate/oauth-direct."
  [t]
  (into #{} (keep #(get-in % [:routes :substrate/oauth-direct :source])) (vals t)))

(defn oauth-aliases
  "Keyword alias -> vendor, for every vendor name, alias and route source."
  [t]
  (into {}
        (mapcat (fn [[v e]]
                  (concat [[v v]]
                          (map (fn [a] [(keyword a) v]) (:aliases e))
                          (map (fn [r] [(:source r) v]) (vals (:routes e))))))
        t))

(defn subscription-only-prefixes
  "The model families of every table vendor, as prefix data a key reseller
   refuses: {:prefixes [..] :exclude [..] :names [..]}, each sorted and
   distinct. :prefixes holds each vendor's family prefixes and its
   `model-prefixes`."
  [t]
  (let [fams (map :families (vals t))
        coll (fn [xs] (vec (sort (into #{} xs))))]
    {:prefixes (coll (mapcat (fn [v] (concat (get-in t [v :families :prefixes])
                                             (model-prefixes t v)))
                             (keys t)))
     :exclude  (coll (mapcat :exclude fams))
     :names    (coll (mapcat (comp keys :names) fams))}))

(defn key-only-vendors
  "The KEY-VENDORS no table vendor claims, sorted."
  [t key-vendors]
  (vec (sort (remove #(vendor-of t %) key-vendors))))

;;; ------------------------------------------------------------ descriptions

(defn- vendor-spellings
  "What a caller may write for vendor V: aliases, family names and prefixes."
  [t v]
  (let [{:keys [aliases families]} (get t v)]
    (concat (sort aliases)
            (sort (keys (:names families)))
            (map #(str % "*") (:prefixes families)))))

(defn auth-description
  "The text of the ling-wave `auth` parameter, built from the table and
   KEY-VENDORS. It names where the parameter applies (ling-wave dispatch
   only) and lists the key-only providers once."
  [t key-vendors]
  (let [vs   (sort (keys t))
        runs (str/join "; " (map (fn [v] (str (str/join ", " (vendor-spellings t v))
                                              " run on " (get-in t [v :label])))
                                 vs))
        envs (keep #(route-entry t % :substrate/key) vs)
        kos  (str/join ", " (map name (key-only-vendors t key-vendors)))]
    (str "[ling-wave dispatch] How a member's model is paid for. "
         "oauth (default, omit the param): the vendor's subscription login. "
         runs ". It never falls back to an API key; a missing or rate-limited "
         "subscription fails the member and says so. api-key: bill that vendor's own key instead ("
         (str/join ", " (map :env envs)) " or the hive secret "
         (str/join ", " (map (comp name :secret) envs))
         "); refused before start if no key is configured, never falls back to OAuth. "
         "Key-only providers (" kos ") always use their key when named. "
         "A subscription model is never sent through another vendor's key. "
         "A member's auth overrides the wave's. `agent spawn` takes no auth: a single "
         "ling runs on its vendor's subscription unless it names a key-only provider.")))

(defn provider-description
  "The text of a member's `provider` parameter, built from the table. Key-only
   providers are referred to the `auth` text, which lists them."
  [t]
  (let [names (sort (into #{} (mapcat (fn [[v e]] (cons (name v) (:aliases e)))) t))]
    (str "Vendor or alias (" (str/join ", " names) ") or a key-only provider (listed under auth); "
         "'vendor:substrate' pins a route, e.g. 'moonshot:oauth' = Kimi CLI. "
         "Optional when model names the vendor.")))

(defn- last-segment
  "S after its last `/`, or S when it has none."
  [s]
  (if-let [i (str/last-index-of s "/")] (subs s (inc i)) s))

(defn- alias-dash-vendor
  "The vendor SEG names as `<name or alias>-<rest>`, when neither SEG nor
   REST starts with one of that vendor's :exclude prefixes; else nil."
  [t seg]
  (some (fn [[v e]]
          (let [ex (get-in e [:families :exclude])]
            (some (fn [a]
                    (let [p (str a "-")]
                      (when (and (str/starts-with? seg p) (< (count p) (count seg))
                                 (not (starts-with-any? seg ex))
                                 (not (starts-with-any? (subs seg (count p)) ex)))
                        v)))
                  (sort (cons (name v) (:aliases e))))))
        (sort-by key t)))

(defn family-vendor
  "The table vendor whose subscription-only model family MODEL belongs to, or
   nil. Reads the id's last `/` segment, case-insensitively: a segment
   vendor-of claims, or one written `<vendor name or alias>-<rest>` (a
   reseller's spelling, e.g. openai-gpt-6-sol) whose rest is not excluded."
  [t model]
  (when-let [s (token model)]
    (let [seg (last-segment s)]
      (when (seq seg)
        (or (vendor-of t seg) (alias-dash-vendor t seg))))))

;;; --------------------------------------------------------------- contracts

(def ^:private Spelling [:maybe [:or :keyword :string]])
(def ^:private Strings [:vector :string])
(def ^:private KeyVendors
  [:maybe [:or [:sequential [:or :keyword :string]] [:set [:or :keyword :string]]]])

(m/=> token [:=> [:cat [:maybe [:or :keyword :string :int]]] [:maybe :string]])
(m/=> strip-prefixes [:=> [:cat [:sequential :string] [:maybe :string]] [:maybe :string]])
(m/=> route-entry [:=> [:cat vs/VendorTable :keyword vs/Substrate] [:maybe vs/RouteEntry]])
(m/=> oauth-substrates [:=> [:cat vs/VendorTable :keyword] [:vector vs/Substrate]])
(m/=> alias? [:=> [:cat vs/VendorTable :keyword Spelling] :boolean])
(m/=> vendor-names [:=> [:cat vs/VendorTable :keyword] Strings])
(m/=> model-prefixes [:=> [:cat vs/VendorTable :keyword] Strings])
(m/=> profile-required? [:=> [:cat vs/VendorTable :keyword vs/Substrate] :boolean])
(m/=> profile-required-sources [:=> [:cat vs/VendorTable] [:set :keyword]])
(m/=> default-vendor [:=> [:cat vs/VendorTable] [:maybe :keyword]])
(m/=> vendor-of [:=> [:cat vs/VendorTable Spelling] [:maybe :keyword]])
(m/=> native-model [:=> [:cat vs/VendorTable :keyword vs/Substrate Spelling] [:maybe :string]])
(m/=> direct-oauth-sources [:=> [:cat vs/VendorTable] [:set :keyword]])
(m/=> oauth-aliases [:=> [:cat vs/VendorTable] [:map-of :keyword :keyword]])
(m/=> subscription-only-prefixes
  [:=> [:cat vs/VendorTable] [:map {:closed true} [:prefixes Strings] [:exclude Strings] [:names Strings]]])
(m/=> key-only-vendors [:=> [:cat vs/VendorTable KeyVendors] [:vector [:or :keyword :string]]])
(m/=> auth-description [:=> [:cat vs/VendorTable KeyVendors] :string])
(m/=> provider-description [:=> [:cat vs/VendorTable] :string])
(m/=> family-vendor [:=> [:cat vs/VendorTable Spelling] [:maybe :keyword]])
