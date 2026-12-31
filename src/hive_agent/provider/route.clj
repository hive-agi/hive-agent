;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.route
  "L1 Promote: the one decision of which [vendor substrate] a request runs on
   and which model id it is sent.

   Pure over the vendor TABLE (provider.vendors) and the host CATALOG
   (provider.catalog). Returns a hive-dsl Result over
   :hive-agent.provider/route."
  (:require [clojure.string :as str]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.vendors :as vendors]
            [hive-dsl.result :as r]))

;;; ------------------------------------------------------------ step 1: vendor

(defn read-provider
  "What a request's :provider spells, as a Result over {:vendor kw :pin s}.
   :pin is the substrate a pair names, or nil (absent, or the pair said :any).
   A nil provider reads as {:vendor nil :pin nil}."
  [t x]
  (if-let [[v s] (ref/pair-parts x)]
    (let [vendor (get (vendors/oauth-aliases t) v v)]
      (cond (= :any s)                 (r/ok {:vendor vendor :pin nil})
            (get ref/substrates s)     (r/ok {:vendor vendor :pin (get ref/substrates s)})
            :else (r/err :route/unknown-substrate
                         {:got s :available (vec (sort (keys ref/substrates)))})))
    (cond
      (nil? x) (r/ok {:vendor nil :pin nil})

      (and (string? x) (str/includes? x ":"))
      (r/err :route/unknown-substrate {:got x :available (vec (sort (keys ref/substrates)))})

      (or (keyword? x) (and (string? x) (not (str/blank? x))))
      (r/ok {:vendor (or (vendors/vendor-of t x) (keyword (vendors/token x))) :pin nil})

      :else (r/err :route/unreadable {:got x}))))

(defn model-vendor
  "The vendor MODEL names: a table vendor by alias or family, else a catalog
   vendor written as the `<vendor>:` prefix of the id. nil when neither."
  [t c model]
  (when-let [s (vendors/token model)]
    (or (vendors/vendor-of t model)
        (when-let [i (str/index-of s ":")]
          (let [kv (keyword (subs s 0 i))]
            (when (contains? (cat/vendors c) kv) kv))))))

(defn- choose-vendor
  "Step 1: the vendor, from the provider reading PV and the model vendor MV."
  [t c {:keys [provider model]} pv mv]
  (let [v (or pv mv)]
    (cond
      (and pv mv (not= pv mv) (contains? t pv) (contains? t mv))
      (r/err :route/model-vendor-mismatch {:provider pv :model model :model-vendor mv})

      (or (nil? v) (not (or (contains? t v) (contains? (cat/vendors c) v))))
      (r/err :route/unknown-vendor
             {:provider provider :model model
              :available (vec (sort (into (set (keys t)) (cat/vendors c))))})

      :else (r/ok v))))

;;; -------------------------------------------------------- step 2: substrates

(defn wanted
  "Step 2: the substrates vendor V may run on for this request, in order, and
   why it may bill there. Result over {:wanted [..] :consent kw}."
  [t v pin {:keys [auth named?]}]
  (cond
    (and pin (or (and (= :api-key auth) (not= :substrate/key pin))
                 (and (= :oauth auth) (= :substrate/key pin))))
    (r/err :route/auth-conflict {:vendor v :pin pin :auth auth})

    pin                  (r/ok {:wanted [pin] :consent :explicit})
    (= :api-key auth)    (r/ok {:wanted [:substrate/key] :consent :explicit})
    (contains? t v)      (r/ok {:wanted (vendors/oauth-substrates t v)
                                :consent (if auth :explicit :default)})
    (= :oauth auth)      (r/ok {:wanted [] :consent :explicit})
    named?               (r/ok {:wanted [:substrate/key] :consent :named-key-vendor})
    :else (r/err :route/key-requires-auth
                 {:vendor v :hint "name the provider, or pass auth=api-key"})))

;;; ------------------------------------------------ source spellings (agy:<m>)

(defn source-pins
  "Route sources that are a substrate of their own, not a spelling of the
   vendor: {source-token [vendor substrate]}. A source whose name is the
   vendor's name or one of its aliases (codex, chatgpt, claude, kimi, gemini)
   only names the vendor; one that is not (agy, gemini-openai-shim) names
   exactly one route, so a request spelling it means that route and nothing
   else."
  [t]
  (into {}
        (for [[v e] t
              [s r] (:routes e)
              :let [src (some-> (:source r) name)
                    spellings (into #{(name v)} (:aliases e))]
              :when (and src (not (contains? spellings src)))]
          [src [v s]])))

(defn source-pin
  "The [vendor substrate source] a request spells through a route source:
   a model '<source>:<id>' or a provider '<source>'. nil otherwise."
  [t {:keys [provider model]}]
  (let [pins (source-pins t)
        ptok (when (or (keyword? provider) (string? provider)) (vendors/token provider))
        mtok (vendors/token model)
        mpre (when (and mtok (str/includes? mtok ":")) (subs mtok 0 (str/index-of mtok ":")))]
    (some (fn [tok] (when-let [[v s] (get pins tok)] [v s (keyword tok)]))
          [ptok mpre])))

(defn- source-refusal
  "The typed refusal for a request that spelled route source SRC of vendor V
   on substrate S when catalog C does not reach it: the subscription that
   serves SRC is not mounted. Never rerouted to another substrate."
  [c [v s src]]
  (when-not (contains? (cat/substrates-for c v) s)
    (r/err :route/subscription-not-mounted
           {:vendor       v
            :substrate    s
            :subscription src
            :message      (str "model names the " (name src) " subscription, which is not mounted;"
                               " it is never rerouted to another " (name v) " route")
            :fix          (str "mount the " src " subscription (subscriptions.edn :providers "
                               src "), or name another model")})))

;;; ------------------------------------------------------ step 3 + 4: pick, model

(defn- pick
  "Step 3: the first WANTED substrate catalog C reaches for vendor V. The
   refusal hints auth=api-key only for an unpinned request whose vendor has a
   reachable key."
  [c v ws {:keys [auth pin]}]
  (let [reachable (cat/substrates-for c v)]
    (if-let [s (first (filter reachable ws))]
      (r/ok s)
      (r/err :route/substrate-unavailable
             (cond-> {:vendor v :wanted (vec ws) :reachable (vec (sort reachable))}
               (and (nil? pin) (not= :api-key auth) (contains? reachable :substrate/key))
               (assoc :hint "pass auth=api-key"))))))

(defn- model-for
  "Step 4: the model id vendor V is sent on substrate S."
  [t v s model]
  (let [m (vendors/native-model t v s model)]
    (if (and (contains? t v) m (vendors/alias? t v m))
      (r/err :route/unnormalized-model {:vendor v :model m})
      (r/ok m))))

(declare route-unpinned)

(defn route
  "Resolve REQUEST {:provider :model :auth :named?} against vendor table T
   and host catalog C.

   Ok value: {:route/vendor :route/substrate :route/source :route/model
              :route/auth :route/consent}.
   Contract: an explicit pair is never substituted; :auth :api-key yields
   :substrate/key or an error; with no pin and :auth other than :api-key a
   table vendor never lands on :substrate/key; a key-only vendor needs
   :named? or :auth :api-key. A request spelling a route source of its own
   (model 'agy:<m>', provider 'agy') pins that route: when the catalog does
   not reach it the answer is :route/subscription-not-mounted naming the
   subscription, never another substrate."
  [t c request]
  (if-let [sp (source-pin t request)]
    (or (source-refusal c sp)
        (route-unpinned t c (-> request
                                (assoc :provider [(first sp) (second sp)])
                                (update :model #(when (string? %)
                                                  (let [i (str/index-of % ":")]
                                                    (if (and i (= (name (nth sp 2))
                                                                  (str/lower-case (subs % 0 i))))
                                                      (subs % (inc i))
                                                      %)))))))
    (route-unpinned t c request)))

(defn- route-unpinned
  [t c request]
  (r/let-ok [{pv :vendor pin :pin} (read-provider t (:provider request))
             v       (choose-vendor t c request pv (model-vendor t c (:model request)))
             {ws :wanted consent :consent} (wanted t v pin request)
             s       (pick c v ws {:auth (:auth request) :pin pin})
             m       (model-for t v s (:model request))]
    (r/ok {:route/vendor    v
           :route/substrate s
           :route/source    (or (cat/source c (ref/->ref v s))
                                (:source (vendors/route-entry t v s))
                                v)
           :route/model     m
           :route/auth      (if (= :substrate/key s) :api-key :oauth)
           :route/consent   consent})))

(defn ->ref
  "The ProviderRef a route value names."
  [rt]
  (ref/->ref (:route/vendor rt) (:route/substrate rt)))
