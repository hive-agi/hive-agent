;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.ref
  "Value objects addressing a provider as [vendor substrate].

   VENDOR is who serves the model and is an OPEN set, so it stays a bare
   keyword no table here closes over. SUBSTRATE is how the run authenticates
   and is paid for, a CLOSED set, so it is an ADT.

   L0: values and total functions over them. No config, no registry, no I/O."
  (:require [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :as r]
            [clojure.string :as str]))

(defadt CredentialSubstrate
  "How a run authenticates and is paid for."
  :substrate/oauth
  :substrate/oauth-direct
  :substrate/key)

(def substrates
  "Every substrate spelling, longhand and shorthand, to its canonical keyword."
  {:substrate/oauth        :substrate/oauth
   :substrate/oauth-direct :substrate/oauth-direct
   :substrate/key          :substrate/key
   :oauth                 :substrate/oauth
   :oauth-direct          :substrate/oauth-direct
   :key                   :substrate/key})

(def ProviderRef
  "One addressable provider."
  [:map
   [:provider/vendor :keyword]
   [:provider/substrate [:enum :substrate/oauth :substrate/oauth-direct :substrate/key]]])

(defn ->ref
  "Build a ProviderRef. Total: callers pass canonical values."
  [vendor substrate]
  {:provider/vendor vendor :provider/substrate substrate})

(defn vendor [ref] (:provider/vendor ref))
(defn substrate [ref] (:provider/substrate ref))

(defn oauth? [ref] (= :substrate/oauth (:provider/substrate ref)))
(defn key-backed? [ref] (= :substrate/key (:provider/substrate ref)))

(defn render
  "The wire spelling of REF: the [vendor substrate] pair a wave spec carries."
  [ref]
  [(:provider/vendor ref) (:provider/substrate ref)])

(defn pair-parts
  "The [vendor substrate] keywords X spells as a pair, or nil when X is not a
   pair. Accepts a 2-element vector of keywords or strings, and a string
   \"vendor:substrate\" whose substrate half is a substrate spelling or \"any\"."
  [x]
  (let [kw (fn [p] (cond (keyword? p) p
                         (and (string? p) (seq p)) (keyword (str/lower-case p))))]
    (cond
      (and (sequential? x) (= 2 (count x)))
      (let [[v s] (map kw x)]
        (when (and v s) [v s]))

      (string? x)
      (let [i (str/index-of x ":")]
        (when (and i (pos? i))
          (let [v (kw (subs x 0 i))
                s (kw (subs x (inc i)))]
            (when (and v s (or (= :any s) (contains? substrates s)))
              [v s]))))

      :else nil)))

(defn parse
  "Read a [vendor substrate] pair into a ProviderRef. Returns a Result.

   The vendor half is canonicalized through OAUTH-ALIASES (alias -> vendor,
   supplied by the caller); a vendor absent from it is kept as written. Only
   pairs are read: a bare name is `route`'s question."
  [x oauth-aliases]
  (if-let [[v s] (pair-parts x)]
    (if-let [s' (get substrates s)]
      (r/ok (->ref (get oauth-aliases v v) s'))
      (r/err :provider/unknown-substrate
             {:got s :available (vec (sort (keys substrates)))}))
    (r/err :provider/unreadable {:got x})))
