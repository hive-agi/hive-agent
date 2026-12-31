;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.lineage
  "Lineage of a receptor's `agents`: a reader that names agents hears them
   AND every ling they spawned, transitively (a ling's own child lings, e.g.
   vim-diff-walk under ga-flow-walk).

   Pure (L1). The parent chain is an INPUT, {child-id parent-id}, read at the
   boundary from wherever it is known: the host swarm registry, or the
   senses themselves (every sense names its parent). `expand` closes a
   receptor's :receptor/agents under that chain once per read; `core/admits?`
   then matches a sense whose agent, or whose parent, is in the closed set,
   so a child spawned after the read is still heard through its parent."
  (:require [malli.core :as m]))

(def default-max-depth
  "Bound on the descendant walk, so a corrupt parent chain cannot make a read
   unbounded."
  32)

(defn- id-str
  [v]
  (cond (string? v)  (let [s (.trim ^String v)] (when-not (= "" s) s))
        (keyword? v) (name v)
        (map? v)     (id-str (:slave/id v))
        (some? v)    (str v)
        :else nil))

(defn sense-parents
  "{agent parent} as `senses` record it: each sense names its agent and the
   agent's parent. Later senses win. Pure."
  [senses]
  (into {} (keep (fn [s]
                   (let [a (id-str (:sense/agent s)) p (id-str (:sense/parent s))]
                     (when (and a p (not= a p)) [a p]))))
        senses))

(defn slave-parents
  "{child parent} from host swarm-registry slave rows (:slave/id with
   :slave/parent-id or :slave/parent, the latter an id or a nested entity).
   Pure."
  [rows]
  (into {} (keep (fn [row]
                   (let [c (id-str (:slave/id row))
                         p (id-str (or (:slave/parent-id row) (:slave/parent row)))]
                     (when (and c p (not= c p)) [c p]))))
        rows))

(defn children-index
  "{parent #{child ...}} from {child parent}. Self-parented pairs are ignored.
   Pure."
  [parents]
  (reduce-kv (fn [idx c p]
               (let [c (id-str c) p (id-str p)]
                 (if (and c p (not= c p)) (update idx p (fnil conj #{}) c) idx)))
             {} (or parents {})))

(defn closure
  "`agents` and every descendant under `parents` ({child parent}), at most
   `max-depth` levels down. Cycle-safe. Pure."
  ([agents parents] (closure agents parents default-max-depth))
  ([agents parents max-depth]
   (let [kids (children-index parents)]
     (loop [seen     (set (keep id-str agents))
            frontier seen
            depth    0]
       (if (or (empty? frontier) (>= depth max-depth))
         seen
         (let [found (into #{} (comp (mapcat #(get kids %)) (remove seen)) frontier)]
           (recur (into seen found) found (inc depth))))))))

(defn expand
  "Core receptor `r` with :receptor/agents closed under `parents`. A
   receptor naming no agents is returned unchanged. Pure."
  [r parents]
  (if (seq (:receptor/agents r))
    (update r :receptor/agents closure parents)
    r))

(defn lineage-match?
  "Is a speaker `agent` whose parent is `parent` within `agents` (an
   already-closed set)? An empty set admits everyone. Pure."
  [agents agent parent]
  (or (empty? agents)
      (contains? agents agent)
      (contains? agents parent)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Id
  "An agent id as the boundary hands it over: id-str normalizes strings,
   keywords, entity maps and other scalars."
  [:or :string :keyword :int [:map [:slave/id {:optional true} [:maybe [:or :string :keyword]]]]])

(def IdStr
  "A normalized, non-blank agent id."
  [:and :string [:fn {:gen/schema [:string {:min 1}]} #(not= "" (.trim ^String %))]])

(def Parents
  "{child parent}, normalized."
  [:map-of IdStr IdStr])

(def RawParents
  "{child parent} as a caller may pass it."
  [:maybe [:map-of Id Id]])

(def Sense
  [:map [:sense/agent {:optional true} [:maybe Id]] [:sense/parent {:optional true} [:maybe Id]]])

(def SlaveRow
  [:map
   [:slave/id {:optional true} [:maybe Id]]
   [:slave/parent-id {:optional true} [:maybe Id]]
   [:slave/parent {:optional true} [:maybe Id]]])

(def Receptor
  [:map [:receptor/agents {:optional true} [:maybe [:or [:set Id] [:sequential Id]]]]])


(m/=> sense-parents [:=> [:cat [:maybe [:sequential Sense]]] Parents])
(m/=> slave-parents [:=> [:cat [:maybe [:sequential SlaveRow]]] Parents])
(m/=> children-index [:=> [:cat RawParents] [:map-of IdStr [:set IdStr]]])
(def Agents
  "The agents a receptor names: a set (core receptors) or a sequence."
  [:maybe [:or [:set Id] [:sequential Id]]])

(m/=> closure [:function
               [:=> [:cat Agents RawParents] [:set IdStr]]
               [:=> [:cat Agents RawParents [:int {:min 0}]] [:set IdStr]]])
(m/=> expand [:=> [:cat Receptor RawParents] Receptor])
(m/=> lineage-match? [:=> [:cat [:maybe [:set :any]] :any :any] :boolean])
