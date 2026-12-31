;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.core
  "Pure core of sixth-sense: shout x receptor -> Sense | nil.

   `perceive` classifies a hivemind shout against a class registry
   (hive-agent.sixth-sense.classes) and admits it through a receptor. A shout
   no class perceives (progress chatter) is nil, and so is one the receptor is
   not tuned to.

   The receptor is ALSO a pure filter over already-perceived senses
   (`admits?`), so a log can hold every sense once and each reader drains it
   through its own tuning.

   Stratum: Pure. The only inputs are values; the clock is a parameter."
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.detail :as detail]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.lineage :as lineage]))

;; =============================================================================
;; Receptor
;; =============================================================================

(def open-receptor
  "Tuned to everything."
  {})

(defn- admits-value?
  "An absent/nil/empty constraint admits everything."
  [allowed v]
  (or (empty? allowed) (contains? allowed v)))

(def opt-in-classes
  "Classes a receptor hears only when it NAMES them: a receptor with no
   :receptor/classes admits every class except these. :sense/commit (a
   ling's branch head moved, hive-agent.sixth-sense.git-progress) is
   progress, not a call for attention. :sense/host-pressure and
   :sense/orphan-jvm are about the host, not about any ling a reader
   follows, and a log restored from the snapshot holds dozens of them, so
   an unscoped `ss wait` replayed them all.
   A reader that wants the host's state names the class."
  #{:sense/commit :sense/host-pressure :sense/orphan-jvm})

(defn- admits-class?
  [allowed cls]
  (if (empty? allowed)
    (not (contains? opt-in-classes cls))
    (contains? allowed cls)))

(def host-wide-classes
  "Classes that concern the whole host, not one ling's lineage: no parent,
   agent or project scope hides them, only the receptor's classes do.
   :sense/host-pressure (hive-agent.sixth-sense.host-pressure) is spoken by
   agent \"host\" with no parent, so a parent-scoped drain (the default)
   would otherwise never hear the host running out of memory."
  #{:sense/host-pressure :sense/orphan-jvm})

(defn admits?
  "Does `receptor` let `sense` through? A receptor naming no classes admits
   every class but the `opt-in-classes`. :receptor/agents admits a sense
   whose agent or whose parent it lists; a reader closes it under the
   known parent chain first (hive-agent.sixth-sense.lineage/expand), so a
   listed agent's whole lineage is heard. A `host-wide-classes` sense is
   filtered by classes only."
  [receptor sense]
  (let [{:receptor/keys [parent projects classes agents]} receptor]
    (if (contains? host-wide-classes (:sense/class sense))
      (admits-class? classes (:sense/class sense))
      (and (or (str/blank? parent) (= parent (:sense/parent sense)))
           (lineage/lineage-match? agents (:sense/agent sense) (:sense/parent sense))
           (admits-value? projects (:sense/project sense))
           (admits-class? classes (:sense/class sense))))))

;; =============================================================================
;; Shout projections (defensive: the shout map is open and crosses JSON)
;; =============================================================================

(defn- some-str
  [& vs]
  (some (fn [v]
          (cond
            (and (string? v) (not (str/blank? v))) v
            (keyword? v) (name v)
            (and (some? v) (not (string? v)) (not (coll? v))) (str v)
            :else nil))
        vs))

(defn- shout-at
  [shout now]
  (let [t (or (:timestamp shout)
              (:hive-mcp.delivery.fanout/ts shout)
              now)]
    (if (number? t) (long t) 0)))

(defn- shout-text
  [shout]
  (or (some-str (:message shout)
                (:question shout)
                (:task shout)
                (get-in shout [:data :message])
                (:error shout))
      ""))

(defn- shout-id
  "The shout's own identity when it carries one. An ask is identified by its
   ask-id, so replying to the sense IS answering the ask."
  [shout agent at text]
  (or (some-str (:ask-id shout)
                (:shout-id shout)
                (:hive-mcp.delivery.fanout/id shout))
      (str agent "@" at "#" (Integer/toHexString (hash text)))))

;; =============================================================================
;; perceive
;; =============================================================================

(defn- shout-or-data
  "The first present spelling of an identity key on the shout, then in its
   :data (lings put :parent-id/:project-id there)."
  [shout & ks]
  (let [data (when (map? (:data shout)) (:data shout))]
    (apply some-str (concat (map #(get shout %) ks) (map #(get data %) ks)))))

(defn shout->sense
  "Project `shout` as a Sense of class `cls`. `now` stands in for a missing
   timestamp; `fields` is the detail whitelist (hive-agent.sixth-sense.detail;
   the 3-arity reads the live table). :sense/detail is present only when the
   whitelist found something. Pure in the 4-arity."
  ([cls shout now] (shout->sense cls shout now (detail/fields)))
  ([cls shout now fields]
   (let [agent (or (some-str (:agent-id shout) (:agent_id shout)) "unknown")
         at    (shout-at shout now)
         text  (shout-text shout)
         dtl   (detail/project fields shout)]
     (cond-> {:sense/id      (shout-id shout agent at text)
              :sense/class   cls
              :sense/agent   agent
              :sense/project (shout-or-data shout :project-id :project_id)
              :sense/parent  (shout-or-data shout :parent-id :parent_id)
              :sense/text    text
              :sense/at      at}
       (seq dtl) (assoc :sense/detail dtl)))))

(defn perceive
  "shout x receptor -> Sense | nil.

   3-arity is total over its inputs: the class registry and clock are
   parameters. The 2-arity perceives with the BUILT-IN classes only (still
   pure); a live process passes `(classes/registry)` explicitly. A sense
   perceived by a :terminal? registration carries :sense/terminal? true.
   A nil `receptor` admits every sense, the opt-in classes included (the
   log stores through it); a map receptor, even `open-receptor`, filters
   through `admits?`."
  ([shout receptor]
   (perceive classes/default-registry receptor shout 0))
  ([registry receptor shout]
   (perceive registry receptor shout 0))
  ([registry receptor shout now]
   (when (and (map? shout) (some? (or (:agent-id shout) (:agent_id shout))))
     (when-let [spec (classes/classify-spec registry shout)]
       (let [sense (cond-> (shout->sense (:sense/class spec) shout now)
                     (:terminal? spec) (assoc :sense/terminal? true))]
         (when (or (nil? receptor) (admits? receptor sense))
           sense))))))

;; =============================================================================
;; Wire projection (the JSON contract)
;; =============================================================================

(defn class->wire
  "`:sense/ask` -> \"ask\"."
  [cls]
  (name cls))

(defn wire->class
  "\"ask\" | \"sense/ask\" | :sense/ask -> :sense/ask."
  [x]
  (cond
    (keyword? x) (if (namespace x) x (keyword "sense" (name x)))
    (string? x)  (let [s (str/trim x)
                       s (if (str/starts-with? s ":") (subs s 1) s)]
                   (if (str/includes? s "/") (keyword s) (keyword "sense" s)))
    :else nil))

(defn sense->wire
  "A Sense as the JSON the receptor contract promises: keys id, class, agent,
   project, parent, text, at, and \"detail\" (wire-named, see
   hive-agent.sixth-sense.detail/->wire) only when the sense has one."
  [sense]
  (cond-> {"id"      (:sense/id sense)
           "class"   (class->wire (:sense/class sense))
           "agent"   (:sense/agent sense)
           "project" (:sense/project sense)
           "parent"  (:sense/parent sense)
           "text"    (:sense/text sense)
           "at"      (:sense/at sense)}
    (some? (:sense/seq sense))
    (assoc "seq" (:sense/seq sense))

    (seq (:sense/detail sense))
    (assoc "detail" (detail/->wire (detail/fields) (:sense/detail sense)))))

(defn ->receptor
  "Coerce loose input (MCP args, EDN over nREPL, nil) into a Receptor.
   Accepts namespaced or bare keys and string or keyword classes. Returns
   nil for nil input."
  [m]
  (when (map? m)
    (let [g        (fn [k] (or (get m (keyword "receptor" k)) (get m (keyword k)) (get m k)))
          parent   (g "parent")
          projects (g "projects")
          cls      (g "classes")
          agents   (g "agents")
          as-set   (fn [v] (cond (nil? v) nil
                                 (string? v) #{v}
                                 (keyword? v) #{v}
                                 :else (set v)))
          ids      (fn [v] (set (keep #(some-str %) (as-set v))))]
      (cond-> {}
        (and (string? parent) (not (str/blank? parent))) (assoc :receptor/parent parent)
        (seq (as-set projects)) (assoc :receptor/projects (set (map str (as-set projects))))
        (seq (ids agents)) (assoc :receptor/agents (ids agents))
        (seq (as-set cls)) (assoc :receptor/classes (set (keep wire->class (as-set cls))))))))

(defn receptor?
  [r]
  (schema/valid-receptor? r))
