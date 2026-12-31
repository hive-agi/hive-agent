;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.resume.sections
  "Registry of `project resume` sections. A later slice adds a section by
   calling `register-section!` from its own namespace; run.clj and tool.clj
   never change for it.

   Section spec (contract version 2, an earlier design decision):
     :id         keyword, unique; the registry identity, never a report key
     :read       (fn [ctx] {provided-key data}); ctx is
                 {:parent :plan :budget :format :ports}
     :provides   {report-key key-spec}; key-spec is {:schema malli :cap {:rows
                 :row-chars} :never-drop? :drop-rank :render (fn [row] line)
                 :rest-call s}, every field optional
     :timeout-ms per-section bound, at most 12000 (default 4000)
     :order      submit order, and render order of keys budget.clj does not
                 know (default 100)
     :header?    true lets the spec provide :receptor or :sense-log

   Example:
     (register-section!
      {:id :swarm :order 10 :timeout-ms 3000
       :provides {:running {:schema [:sequential [:map [:agent :string]]]
                            :cap {:rows 7 :row-chars 110} :rest-call \"swarm ss pulse\"}
                  :ended   {:schema [:sequential [:map [:agent :string]]]
                            :drop-rank 2}}
       :read (fn [ctx] {:running [...] :ended [...]})})"
  (:require [malli.core :as m]))

(def reserved-keys
  "Report keys the verb itself fills: no section id and no provided key may
   be one of them."
  #{:resume/parent :plan :at :budget :chars :unavailable :dropped :rest
    :over-budget? :budget-clamped})

(def header-keys
  "Header keys a section may provide only when its spec says :header? true."
  #{:receptor :sense-log})

(def max-timeout-ms
  "The whole-call bound of `project resume`; no section timeout exceeds it."
  12000)

(def max-rows
  "The row ceiling of any provided key."
  200)

(def KeySpec
  "What a section declares about one report key it provides. Every field is
   optional; budget.clj fills a missing one from its built-in table, else
   from the generic defaults."
  [:map {:closed true}
   [:schema {:optional true} :any]
   [:cap {:optional true}
    [:map {:closed true}
     [:rows {:optional true} [:int {:min 0 :max 200}]]
     [:row-chars {:optional true} [:int {:min 10 :max 2000}]]]]
   [:never-drop? {:optional true} :boolean]
   [:drop-rank {:optional true} :int]
   [:render {:optional true} ifn?]
   [:rest-call {:optional true} :string]])

(def Section
  "A resume section spec, contract version 2 (decision 20261203230152)."
  [:map {:closed true}
   [:id :keyword]
   [:read ifn?]
   [:provides [:map-of {:min 1} :keyword KeySpec]]
   [:order {:optional true} :int]
   [:timeout-ms {:optional true} [:int {:min 1 :max 12000}]]
   [:header? {:optional true} :boolean]])

(defonce ^:private registry (atom {}))

(defn- refuse [msg spec data]
  (throw (ex-info (str "resume section refused: " msg)
                  (merge {:section (if (map? spec) (dissoc spec :read) spec)} data))))

(defn- bad-schemas
  "Provided keys whose :schema malli cannot build."
  [provides]
  (keep (fn [[k {:keys [schema] :as ks}]]
          (when (contains? ks :schema)
            (try (m/schema schema) nil (catch Throwable _ k))))
        provides))

(defn check-section
  "Nil when SPEC may be registered next to the sections in REG (a map id ->
   spec), else throws ex-info naming the reason."
  [spec reg]
  (when-not (map? spec) (refuse "a section spec is a map" spec {}))
  (when-not (contains? spec :provides)
    (refuse (str "the spec has no :provides; contract version 2 needs :provides "
                 "{report-key key-spec} and a :read returning a map of those keys "
                 "(the old shape {:id :read :timeout-ms :order} is gone)")
            spec {}))
  (when-not (m/validate Section spec)
    (refuse "the spec does not fit hive-agent.resume.sections/Section" spec
            {:errors (:errors (m/explain Section spec))}))
  (let [{:keys [id provides header?]} spec
        pkeys (set (keys provides))]
    (when (contains? reserved-keys id)
      (refuse (str "id " id " is a reserved report key") spec {:reserved reserved-keys}))
    (when-let [r (seq (filter reserved-keys pkeys))]
      (refuse (str "provides reserved report keys " (vec r)) spec {:reserved reserved-keys}))
    (when-let [h (and (not header?) (seq (filter header-keys pkeys)))]
      (refuse (str "provides header keys " (vec h) " without :header? true") spec {}))
    (when-let [b (seq (bad-schemas provides))]
      (refuse (str "the :schema of " (vec b) " is not a malli schema") spec {}))
    (when-let [dup (seq (for [[oid o] reg
                              :when (not= oid id)
                              k (keys (:provides o))
                              :when (contains? pkeys k)]
                          [k oid]))]
      (refuse (str "provided keys already provided by another section: " (vec dup)) spec {})))
  nil)

(defn register-section!
  "Add or replace (idempotent by :id) the section SPEC (see `Section`).
   Returns its id. Throws ex-info, registering nothing, when the spec does
   not fit `Section`, uses a reserved key, provides a header key without
   :header? true, or provides a key another section provides."
  [spec]
  (swap! registry (fn [reg] (check-section spec reg) (assoc reg (:id spec) spec)))
  (:id spec))

(defn unregister-section!
  "Remove the section with ID. Returns ID."
  [id]
  (swap! registry dissoc id)
  id)

(defn sections
  "Every registered section, sorted by :order then :id."
  []
  (sort-by (juxt #(:order % 100) (comp str :id)) (vals @registry)))

(defn clear!
  "Remove every section. The addon's shutdown calls it, so a section of an
   unloaded namespace does not survive a remount."
  []
  (reset! registry {})
  nil)
