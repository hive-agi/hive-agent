;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.grant
  "The capability grant a spawned agent runs under, and the one law that
   governs it: a child's grant is a subset of its parent's.

   Calculations only (stratified L1): no I/O, no atoms, no registry. The
   spawn boundary decides WHICH grant a child gets (`attenuate`); the tool
   dispatch boundary asks whether a call fits (`permits?` / `refusal`).

   A Grant is a map of DIMENSIONS. Each dimension has a KIND, and the kind
   alone defines how two values compare, so a new dimension is one entry in
   `dimensions` (OCP), never an edit of the comparison code:

     :set   :all, or a set of names; narrower = subset. A dimension may
            supply its own `covers?` so one element can cover another
            (tool \"memory\" covers \"memory:add\").
     :flag  true or false; narrower = false.
     :bound :unbounded, or a non-negative number; narrower = smaller.

   A missing dimension is unrestricted. So `{}` and `unrestricted` are the
   same grant, and a session nobody recorded a grant for (today's
   coordinators) keeps doing everything it did before.

   Requests passed to `attenuate` are PARTIAL: a dimension the request does
   not name is shared from the parent unchanged. No request at all is a
   plain share.

   :max-depth is an ABSOLUTE ceiling on lineage depth (a coordinator is 0),
   not a countdown, so sharing a grant does not have to rewrite it and
   `attenuate` stays idempotent. The spawn check passes the child's depth."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Dimensions (data; extend by adding an entry)
;; =============================================================================

(defn tool-covers?
  "Does the granted tool entry `held` cover the tool entry `wanted`?
   An entry is a tool name (\"memory\") or a tool and command
   (\"memory:add\"). A bare tool name covers every command of that tool."
  [held wanted]
  (or (= held wanted)
      (and (not (str/includes? held ":"))
           (str/starts-with? wanted (str held ":")))))

(def dimensions
  "Every dimension a grant carries: its kind and, for :set dimensions, how one
   element covers another (default: equality)."
  {:tools        {:kind :set :covers? tool-covers?
                  :doc "MCP tools the agent may call (\"memory\", \"memory:add\")."}
   :memory-read  {:kind :set :doc "Memory scopes the agent may read."}
   :memory-write {:kind :set :doc "Memory scopes the agent may write."}
   :seal-kids    {:kind :set :doc "Seal key ids the agent may open (data only for now)."}
   :enclaves     {:kind :set :doc "Enclaves the agent may be a member of (data only for now)."}
   :may-spawn?   {:kind :flag :doc "May the agent spawn children at all."}
   :max-depth    {:kind :bound :doc "Deepest lineage depth an agent holding this grant may sit at."}
   :budget-usd   {:kind :bound :doc "Spend ceiling in USD."}})

(def unrestricted-values
  "The top of each kind's order."
  {:set :all :flag true :bound :unbounded})

(def unrestricted
  "The identity grant: everything allowed. A session with no recorded grant
   is treated as holding this one."
  (into {} (map (fn [[k {:keys [kind]}]] [k (unrestricted-values kind)])) dimensions))

(def nothing
  "The narrowest grant: every dimension is named and holds nothing."
  (into {} (map (fn [[k {:keys [kind]}]] [k ({:set #{} :flag false :bound 0} kind)])) dimensions))

;; =============================================================================
;; Schemas
;; =============================================================================

(def SetValue   [:or [:= :all] [:set :string]])
(def FlagValue  :boolean)
(def BoundValue [:or [:= :unbounded] [:and number? [:>= 0]]])

(def ^:private kind-schema {:set SetValue :flag FlagValue :bound BoundValue})

(def Grant
  "A grant, every dimension optional (missing = unrestricted)."
  (into [:map {:closed true}]
        (map (fn [[k {:keys [kind]}]] [k {:optional true} (kind-schema kind)]))
        (sort-by key dimensions)))

;; =============================================================================
;; Normalisation
;; =============================================================================

(defn- normalize-value
  [kind v]
  (case kind
    :set   (cond (or (= v :all) (= v "all")) :all
                 (coll? v)                   (into #{} (map #(if (keyword? %) (name %) (str %))) v)
                 :else                       v)
    :flag  v
    :bound (if (or (= v :unbounded) (= v "unbounded")) :unbounded v)))

(defn normalize
  "Full grant from a partial one: missing dimensions unrestricted, collection
   values as sets of strings. Unknown keys are dropped. nil -> unrestricted."
  [g]
  (reduce-kv (fn [acc k {:keys [kind]}]
               (if (contains? g k)
                 (assoc acc k (normalize-value kind (get g k)))
                 acc))
             unrestricted
             dimensions))

(defn unknown-dimensions
  "Keys of `g` that name no dimension. A request carrying one is a mistake
   the spawn boundary should refuse rather than silently drop."
  [g]
  (into (sorted-set) (remove (set (keys dimensions))) (keys g)))

;; =============================================================================
;; Order and meet, per kind
;; =============================================================================

(defn- set-beyond
  "Elements of `child` no element of `parent` covers; :all when child is :all
   and parent is not. Empty means child is within parent."
  [covers? parent child]
  (cond
    (= parent :all) #{}
    (= child :all)  :all
    :else (into (sorted-set) (remove (fn [c] (some #(covers? % c) parent))) child)))

(defn- bound-le? [a b]
  (cond (= b :unbounded) true
        (= a :unbounded) false
        :else (<= a b)))

(defn- dimension-excess
  "nil when `child` is within `parent` on dimension `k`, else a map naming
   how it is wider."
  [k parent child]
  (let [{:keys [kind covers?] :or {covers? =}} (dimensions k)]
    (case kind
      :set   (let [b (set-beyond covers? parent child)]
               (when (or (= b :all) (seq b))
                 {:dimension k :granted parent :requested child :beyond b}))
      :flag  (when (and child (not parent))
               {:dimension k :granted parent :requested child})
      :bound (when-not (bound-le? child parent)
               {:dimension k :granted parent :requested child}))))

(defn- meet-value
  [k a b]
  (let [{:keys [kind covers?] :or {covers? =}} (dimensions k)]
    (case kind
      :set   (cond (= a :all) b
                   (= b :all) a
                   :else (into (into #{} (filter (fn [x] (some #(covers? % x) b))) a)
                               (filter (fn [x] (some #(covers? % x) a)))
                               b))
      :flag  (and a b)
      :bound (if (bound-le? a b) a b))))

(defn excess
  "How `child` is wider than `parent`: a vector of per-dimension maps, empty
   when child is a subset. Both are normalised first."
  [parent child]
  (let [p (normalize parent) c (normalize child)]
    (into [] (keep #(dimension-excess % (p %) (c %))) (sort (keys dimensions)))))

(defn subset?
  "Is `child` a subset of (or equal to) `parent`?"
  [child parent]
  (empty? (excess parent child)))

(defn meet
  "The greatest grant within both `a` and `b`. `unrestricted` is its identity
   on either side."
  [a b]
  (let [a (normalize a) b (normalize b)]
    (into {} (map (fn [k] [k (meet-value k (a k) (b k))])) (keys dimensions))))

;; =============================================================================
;; Attenuation (spawn)
;; =============================================================================

(defn- render-value [v]
  (cond (set? v)     (str "[" (str/join ", " (sort v)) "]")
        (keyword? v) (name v)
        :else        (str v)))

(defn- render-excess [{:keys [dimension granted requested beyond]}]
  (str (name dimension) ": requested "
       (render-value (if (and beyond (not= beyond :all)) beyond requested))
       ", parent holds " (render-value granted)))

(defn widening-message
  "Human sentence naming every dimension a request was wider on."
  [wider]
  (str "Requested grant is wider than the parent's on "
       (str/join "; " (map render-excess wider))
       ". A child's grant must be a subset of its parent's; ask the parent "
       "with `hivemind ask` for anything it does not hold."))

(defn attenuate
  "The grant a child spawned by a holder of `parent` gets for `requested`.

   nil `requested` shares the parent's grant unchanged. A partial request
   narrows only the dimensions it names. A request wider than the parent on
   any dimension is refused as a whole, never clipped: a silently clipped
   grant would leave the child believing it holds what it does not.

   Returns a hive-dsl Result: (r/ok child-grant), or
   (r/err :grant/widening {:grant/wider [...] :message str}), or
   (r/err :grant/unknown-dimension {...}) for a key no dimension owns."
  [parent requested]
  (let [p (normalize parent)]
    (if (nil? requested)
      (r/ok p)
      (let [unknown (unknown-dimensions requested)]
        (if (seq unknown)
          (r/err :grant/unknown-dimension
                 {:grant/unknown (vec unknown)
                  :message (str "Unknown grant dimension(s): " (str/join ", " (map name unknown))
                                ". Known: " (str/join ", " (map name (sort (keys dimensions)))) ".")})
          (let [child (normalize (merge p requested))
                wider (excess p child)]
            (if (seq wider)
              (r/err :grant/widening {:grant/wider wider :message (widening-message wider)})
              (r/ok child))))))))

;; =============================================================================
;; Permission (tool dispatch)
;; =============================================================================

(defn tool-entry
  "The tool entry a call is checked as: \"tool\" or \"tool:command\"."
  [tool command]
  (if (str/blank? (some-> command str))
    (str tool)
    (str tool ":" (if (keyword? command) (name command) command))))

(def capabilities
  "How each capability request is read against a grant: the dimension it
   checks and the value the request asks for. Extend by adding an entry."
  {:tool         {:dimension :tools        :wanted (fn [{:keys [tool command]}] (tool-entry tool command))}
   :memory-read  {:dimension :memory-read  :wanted :scope}
   :memory-write {:dimension :memory-write :wanted :scope}
   :seal-kid     {:dimension :seal-kids    :wanted :kid}
   :enclave      {:dimension :enclaves     :wanted :enclave}
   :may-spawn    {:dimension :may-spawn?   :wanted (constantly true)}
   :depth        {:dimension :max-depth    :wanted :depth}
   :spend        {:dimension :budget-usd   :wanted :usd}})

(defn- held? [k held wanted]
  (let [{:keys [kind covers?] :or {covers? =}} (dimensions k)]
    (case kind
      :set   (or (= held :all) (boolean (some #(covers? % (str wanted)) held)))
      :flag  (or held (not wanted))
      :bound (and (some? wanted) (bound-le? wanted held)))))

(declare refusal)

(defn- spawn-refusal
  "A spawn asks two things: may this agent spawn, and may a child sit at the
   requested depth."
  [g {:keys [depth]}]
  (or (refusal g {:capability :may-spawn})
      (when (some? depth) (refusal g {:capability :depth :depth depth}))))

(defn refusal
  "nil when `grant` permits the capability `request`, else a reason map:
   {:grant/missing {:capability :dimension :wanted :held} :message str}.

   A request is {:capability <key of `capabilities`, or :spawn> ...}; a
   :spawn request may carry :depth (the child's lineage depth). An unknown
   capability is refused: the gate fails closed on what it cannot read."
  [grant {:keys [capability] :as request}]
  (let [g (normalize grant)]
    (if (= capability :spawn)
      (spawn-refusal g request)
      (if-let [{:keys [dimension wanted]} (capabilities capability)]
        (let [w (wanted request)
              h (g dimension)]
          (when-not (held? dimension h w)
            {:grant/missing {:capability capability :dimension dimension :wanted w :held h}
             :message (str "Grant does not permit " (name capability) " "
                           (render-value w) " (" (name dimension) " held: "
                           (render-value h) ").")}))
        {:grant/missing {:capability capability}
         :message (str "Unknown capability " (pr-str capability) ".")}))))

(defn permits?
  "True when `grant` permits `request`. `refusal` says why not."
  [grant request]
  (nil? (refusal grant request)))

;; =============================================================================
;; Wire form (JSON-safe: no sets, no keywords as values)
;; =============================================================================

(defn ->wire
  "A grant as JSON-safe data: sets become sorted vectors, keyword values
   strings."
  [g]
  (into (sorted-map)
        (map (fn [[k v]] [k (cond (set? v)     (vec (sort v))
                                  (keyword? v) (name v)
                                  :else        v)]))
        (normalize g)))

(defn- wire-key [k]
  (let [k (keyword (str/replace (name k) "_" "-"))]
    (if (and (not (contains? dimensions k))
             (contains? dimensions (keyword (str (name k) "?"))))
      (keyword (str (name k) "?"))
      k)))

(defn from-wire
  "A (partial) grant from JSON-decoded data: string or keyword keys
   (snake_case accepted, `may_spawn` for `may-spawn?`), \"all\" and
   \"unbounded\" accepted, collections as sets. Keeps unknown keys so
   `attenuate` can refuse them by name. nil -> nil (share)."
  [m]
  (when (some? m)
    (into {}
          (map (fn [[k v]]
                 (let [k (wire-key k)]
                   [k (if-let [{:keys [kind]} (dimensions k)] (normalize-value kind v) v)])))
          m)))
