;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.kinship
  "What one ling is to another, and what that lets it do, as hive-logic rules.

   One relation, parent(child, x), is asked from many ends: who hears a plea,
   who may lend turns, who may extend a lease, whose leases a caller reads.
   The rules below state it once; each question reads the facts they derive.

   Asserted (`facts`):
     [:kin/register {child parent}]   the recorded parents, as one term
     [:kin/runs {root [run ...]}]     the resumed runs, by the ling they continue
     [:kin/of id]                     an id the question is about
     [:kin/viewer id]                 the id relations are read from
     [:kin/lends kind]                a relative of this kind may lend turns
   Derived (`rules`):
     [:kin/parent child parent]
     [:kin/continued-by id later]     a resumed run of the same ling
     [:kin/under child over]          over is the parent, or a later run of it
     [:kin/above id ancestor]
     [:kin/is id viewer kind]
     [:kin/may-lend id viewer]  [:kin/may-extend viewer id]

   A ling that parks is resumed under a new name (hive-agent.loop.park-owner),
   while the children it had still name the old one. :kin/continued-by is what
   lets the later run hear them and answer for them.

   The register is read only for the ids in :kin/of, which the rules extend
   upwards, so the cost follows the depth of a lineage and not the size of the
   swarm registry.

   Pure. Ids are compared in the spelling of `canonical-id`."
  (:require [clojure.string :as str]
            [hive-agent.loop.park-owner :as park-owner]
            [hive-dsl.context.identity :as identity]
            [hive-logic.fixpoint :as fp]
            [hive-logic.rule :as rule]
            [malli.core :as m]))

;; =============================================================================
;; Facts
;; =============================================================================

(def lender-kinds
  "The relatives a ling may borrow turns from."
  #{:parent :child :sibling})

(defn canonical-id
  "The one spelling of an agent id, or nil when blank. A coordinator lane that
   names a session (a pid or eight hex digits) loses its `-<project>` suffix:
   `coordinator:7-hive` -> `coordinator:7`. Any other coordinator name is kept
   whole, dashes and all: `coordinator:hive-chess` and `coordinator:hive-mcp`
   are two. A ling id loses a transport session suffix (`ling-x:12345` ->
   `ling-x`)."
  [id]
  (let [s (some-> id str str/trim)]
    (when-not (str/blank? s)
      (if (str/starts-with? s "coordinator")
        (let [[_ lane session] (re-find #"^(coordinator:([^-\s]+))-" s)]
          (if (identity/session-id-shape? session) lane s))
        (peek (identity/caller-id-lookup-keys s))))))

(defn- resumed-runs
  "{root [{:id :generation} ...]} of the resumed runs among the children of
   `parents`."
  [parents]
  (->> (keys parents)
       (filter #(str/includes? % "-w"))
       (map #(assoc (park-owner/root+generation %) :id %))
       (filter (comp pos? :generation))
       (group-by :root)))

(defn facts
  "The asserted facts for a question about `ids` under `parents` ({child
   parent}), read from `viewer` (nil when no relation is asked)."
  [parents viewer ids]
  (let [parents (or parents {})
        viewer  (canonical-id viewer)]
    (-> #{[:kin/register parents]
          [:kin/runs (resumed-runs parents)]}
        (into (map (fn [k] [:kin/lends k])) lender-kinds)
        (into (comp (keep canonical-id) (map (fn [id] [:kin/of id]))) (cons viewer ids))
        (cond-> viewer (conj [:kin/viewer viewer])))))

;; =============================================================================
;; Rules
;; =============================================================================

(defn- unify
  "`env` extended so that `pattern` reads as `fact`, or nil. A symbol of the
   pattern is a variable, anything else stands for itself."
  [env pattern fact]
  (reduce (fn [env [p v]]
            (let [known (if (symbol? p) (get env p ::free) p)]
              (cond (= ::free known) (assoc env p v)
                    (= known v)      env
                    :else            (reduced nil))))
          env
          (map vector pattern fact)))

(defn- join
  "The [env premises] pairs of `found` extended by every fact that reads as
   `pattern`. A first term already known is looked up, not scanned for."
  [index found [predicate term :as pattern]]
  (let [facts   (get index predicate)
        by-term (delay (group-by second facts))]
    (for [[env premises] found
          :let  [known (if (symbol? term) (get env term ::free) term)]
          fact  (if (= ::free known) facts (get @by-term known))
          :let  [env (unify env pattern fact)]
          :when env]
      [env (conj premises fact)])))

(defn- horn
  "The rule `head` <- `body`, both written as facts with symbols for variables.
   `distinct` names two variables that must differ."
  ([id head body] (horn id head body nil))
  ([id head body distinct]
   (rule/rule id (first head)
              (fn [facts]
                (for [[env premises] (reduce (partial join (group-by first facts)) [[{} []]] body)
                      :when (or (nil? distinct) (apply not= (map env distinct)))]
                  [(mapv #(get env % %) head) premises])))))

(def recorded-parent
  "The register names a parent for an id in question."
  (rule/rule
   :recorded-parent :kin/parent
   (fn [facts]
     (let [ix (group-by first facts)]
       (for [[_ register :as reg] (:kin/register ix)
             [_ child :as of]     (:kin/of ix)
             :let  [parent (canonical-id (get register child))]
             :when (and parent (not= parent child))]
         [[:kin/parent child parent] [reg of]])))))

(defn- one-lineage?
  "Do `a` and `b` have one recorded parent? An unknown parent contradicts none."
  [register a b]
  (let [known (into #{} (keep #(canonical-id (get register %))) [a b])]
    (<= (count known) 1)))

(def continued-by
  "A later run of the same ling: one root name, a later generation, and no other
   parent on record."
  (rule/rule
   :continued-by :kin/continued-by
   (fn [facts]
     (let [ix (group-by first facts)]
       (for [[_ register :as reg] (:kin/register ix)
             [_ runs :as rs]      (:kin/runs ix)
             [_ id :as of]        (:kin/of ix)
             :let  [{:keys [root generation]} (park-owner/root+generation id)]
             later (get runs root)
             :when (and (> (:generation later) generation)
                        (one-lineage? register id (:id later)))]
         [[:kin/continued-by id (:id later)] [reg rs of]])))))

(def rules
  "Every rule of this namespace, as one registry value."
  (rule/registry
   [recorded-parent
    continued-by
    (horn :ask-the-parent      '[:kin/of p]       '[[:kin/parent c p]])
    (horn :ask-the-later-run   '[:kin/of q]       '[[:kin/continued-by p q]])
    (horn :parent-is-over      '[:kin/under c p]  '[[:kin/parent c p]])
    (horn :later-run-is-over   '[:kin/under c q]  '[[:kin/under c p] [:kin/continued-by p q]] '[c q])
    (horn :later-run-tells-kin '[:kin/under p g]  '[[:kin/continued-by p q] [:kin/under q g]] '[p g])
    (horn :over-is-above       '[:kin/above c p]  '[[:kin/under c p]])
    (horn :further-above       '[:kin/above c a]  '[[:kin/above c p] [:kin/under p a]] '[c a])
    (horn :self       '[:kin/is v v :self]        '[[:kin/viewer v]])
    (horn :child      '[:kin/is c v :child]       '[[:kin/viewer v] [:kin/under c v]])
    (horn :descendant '[:kin/is d v :descendant]  '[[:kin/viewer v] [:kin/above d v]])
    (horn :parent     '[:kin/is p v :parent]      '[[:kin/viewer v] [:kin/under v p]])
    (horn :sibling    '[:kin/is s v :sibling]     '[[:kin/viewer v] [:kin/under v p] [:kin/under s p]] '[s v])
    (horn :kin-lend   '[:kin/may-lend k v]        '[[:kin/is k v kind] [:kin/lends kind]])
    (horn :ancestors-extend '[:kin/may-extend v d] '[[:kin/viewer v] [:kin/above d v]])]))

(defn fixpoint
  "The rules run over the facts of a question. Rounds are bounded by the size of
   the register: each level of a lineage takes a few."
  [parents viewer ids]
  (fp/run rules (facts parents viewer ids)
          {:max-rounds (+ 32 (* 8 (count parents)))}))

;; =============================================================================
;; Questions
;; =============================================================================

(def ^:private closest-first
  "Which kind names a relative that several rules reach."
  {:self 0 :child 1 :descendant 2 :parent 3 :sibling 4})

(defn relations
  "{id kind} of the `ids` that are kin to `viewer`: :self, :child, :descendant,
   :parent or :sibling. An id that is no kin is absent."
  [parents viewer ids]
  (let [asked (into #{} (keep canonical-id) ids)]
    (->> (fp/facts-of (fixpoint parents viewer ids) :kin/is)
         (filter (fn [[_ id]] (asked id)))
         (sort-by (fn [[_ _ _ kind]] (- (closest-first kind))))
         (into {} (map (fn [[_ id _ kind]] [id kind]))))))

(defn lenders
  "Those of `ids` whose turns `borrower` may borrow."
  [parents borrower ids]
  (let [asked (into #{} (keep canonical-id) ids)]
    (into #{} (comp (map second) (filter asked))
          (fp/facts-of (fixpoint parents borrower ids) :kin/may-lend))))

(defn may-extend?
  "May `supervisor` extend the lease of `id`? Only an ancestor may, or a later
   run of one."
  [parents supervisor id]
  (contains? (fp/facts-of (fixpoint parents supervisor [id]) :kin/may-extend)
             [:kin/may-extend (canonical-id supervisor) (canonical-id id)]))

(defn lineage
  "The ancestors of `id`, nearest level first: [[parent & its later runs]
   [grandparent ...] ...], a later run last in its level. The ids of a corrupt
   parent cycle share one level, and `id` is never its own ancestor."
  [parents id]
  (let [above (group-by second (fp/facts-of (fixpoint parents nil [id]) :kin/above))
        run   (juxt (comp :generation park-owner/root+generation) identity)]
    (->> (get above (canonical-id id))
         (map peek)
         (group-by #(count (get above %)))
         (sort-by (comp - key))
         (mapv (fn [[_ level]] (vec (sort-by run level)))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Parents
  "{child parent}, as hive-agent.sixth-sense.lineage reads it from a registry."
  [:maybe [:map-of :string :string]])

(def Id [:maybe :string])

(def Kind [:enum :self :child :descendant :parent :sibling])

(m/=> canonical-id [:=> [:cat :any] [:maybe :string]])
(m/=> facts [:=> [:cat Parents Id [:sequential Id]] [:set :any]])
(m/=> relations [:=> [:cat Parents Id [:sequential Id]] [:map-of :string Kind]])
(m/=> lenders [:=> [:cat Parents Id [:sequential Id]] [:set :string]])
(m/=> may-extend? [:=> [:cat Parents Id Id] :boolean])
(m/=> lineage [:=> [:cat Parents Id] [:vector [:vector :string]]])
