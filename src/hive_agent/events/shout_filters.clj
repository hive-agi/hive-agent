(ns hive-agent.events.shout-filters
  "Open registries of shout filters and swarm-row filters, the routing fold
   that applies them, and the boundary helpers every shout exit calls.

   A shout filter is `(fn [{:keys [agent-id event-type message data]}] -> Result)`
   whose ok value is a Route:
     {:route :pass}                     try the next filter (all pass -> sent)
     {:route :drop}                     the shout is not sent anywhere
     {:route :divert :to (fn [shout])}  the shout goes to `:to` instead

   Filters apply in registration order; the first non-:pass route wins.
   A filter that throws, returns a non-Result, an err, or an ok value that
   is not a Route DROPS the shout (fail closed). Only the agent-id and the
   filter id are logged, never the shout's text.

   A row filter is `(fn [{:keys [ling-id attrs]}] -> Result<attrs>)`, applied
   where hive-agent writes a ling's swarm registry row, so an addon can
   replace identifying attrs (task text, cwd, project-id, kanban link) with
   opaque values. Row filters chain in registration order. A filter that
   throws or answers anything but (r/ok map) reduces the row to
   `row-safe-keys` (fail closed). With no filters the row is unchanged.

   Requiring this namespace has no side effects."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Value objects
;; =============================================================================

(def FilterId
  "Registry key of one filter."
  :keyword)

(def Shout
  "What a shout filter is handed, and what a divert target receives."
  [:map
   [:agent-id [:maybe :string]]
   [:event-type :any]
   [:message {:optional true} :any]
   [:data {:optional true} [:maybe :map]]])

(def Route
  "One filter's routing verdict."
  [:multi {:dispatch :route}
   [:pass   [:map [:route [:= :pass]]]]
   [:drop   [:map [:route [:= :drop]]]]
   [:divert [:map [:route [:= :divert]] [:to ifn?]]]])

(def Decision
  "The fold's verdict. :filter names the filter that decided (absent on a
   pass); :cause is set when the drop was a fail-closed one."
  [:map
   [:route [:enum :pass :drop :divert]]
   [:filter {:optional true} FilterId]
   [:to {:optional true} ifn?]
   [:cause {:optional true} :keyword]])

(def row-safe-keys
  "Row attrs a fail-closed row filter keeps: what routing and liveness need,
   nothing that names the work."
  #{:status :depth :parent})

;; =============================================================================
;; Registries (boundary: two atoms)
;; =============================================================================

(defonce ^:private shout-filters* (atom []))
(defonce ^:private row-filters* (atom []))

(defn- upsert [regs id f]
  (if (some #(= id (first %)) regs)
    (mapv (fn [[k g]] (if (= k id) [k f] [k g])) regs)
    (conj regs [id f])))

(defn register-shout-filter!
  "Register shout filter `f` under keyword `id`. Re-registering an id
   replaces it in place, keeping its position. Returns `id`."
  [id f]
  {:pre [(keyword? id) (ifn? f)]}
  (swap! shout-filters* upsert id f)
  id)

(defn unregister-shout-filter!
  "Remove the shout filter registered under `id`. Returns nil."
  [id]
  (swap! shout-filters* (fn [regs] (filterv #(not= id (first %)) regs)))
  nil)

(defn shout-filters
  "Registered shout filters as an ordered vector of [id f]."
  []
  @shout-filters*)

(defn list-shout-filters
  "Registered shout filter ids, in application order."
  []
  (mapv first @shout-filters*))

(defn register-row-filter!
  "Register swarm-row filter `f` under keyword `id`. Re-registering an id
   replaces it in place, keeping its position. Returns `id`."
  [id f]
  {:pre [(keyword? id) (ifn? f)]}
  (swap! row-filters* upsert id f)
  id)

(defn unregister-row-filter!
  "Remove the row filter registered under `id`. Returns nil."
  [id]
  (swap! row-filters* (fn [regs] (filterv #(not= id (first %)) regs)))
  nil)

(defn row-filters
  "Registered row filters as an ordered vector of [id f]."
  []
  @row-filters*)

(defn list-row-filters
  "Registered row filter ids, in application order."
  []
  (mapv first @row-filters*))

;; =============================================================================
;; Pure folds
;; =============================================================================

(defn- result? [x]
  (and (map? x) (or (contains? x :ok) (contains? x :error))))

(def ^:private valid-route? (m/validator Route))

(defn- verdict
  "One filter's answer, normalised: a Route, or a fail-closed drop."
  [id f shout]
  (let [called (r/try-effect* :shout-filter/threw (f shout))
        res    (if (r/ok? called) (:ok called) called)]
    (cond
      (r/err? called)               {:route :drop :filter id :cause :shout-filter/threw}
      (not (result? res))           {:route :drop :filter id :cause :shout-filter/non-result}
      (r/err? res)                  {:route :drop :filter id :cause :shout-filter/err}
      (not (valid-route? (:ok res))) {:route :drop :filter id :cause :shout-filter/bad-route}
      :else                         (assoc (select-keys (:ok res) [:route :to]) :filter id))))

(defn route-shout
  "Fold `filters` ([id f] pairs, in order) over `shout`. Returns a Decision:
   {:route :pass} when every filter passes, else the first non-:pass verdict
   ({:route :drop|:divert :filter id ...}). Later filters are not called
   once one decides."
  [filters shout]
  (reduce (fn [acc [id f]]
            (let [v (verdict id f shout)]
              (if (= :pass (:route v)) acc (reduced v))))
          {:route :pass}
          filters))

(m/=> route-shout [:=> [:cat [:sequential [:tuple FilterId ifn?]] Shout] Decision])

(defn filter-row
  "Chain `filters` ([id f] pairs, in order) over `attrs` of `ling-id`'s row.
   Returns the final attrs. A filter that throws or answers anything but
   (r/ok map) ends the chain with attrs reduced to `row-safe-keys`."
  [filters ling-id attrs]
  (reduce (fn [acc [id f]]
            (let [called (r/try-effect* :row-filter/threw (f {:ling-id ling-id :attrs acc}))
                  res    (if (r/ok? called) (:ok called) called)]
              (if (and (r/ok? called) (result? res) (r/ok? res) (map? (:ok res)))
                (:ok res)
                (do (log/warn "[shout-filters] row filter failed closed"
                              {:ling-id ling-id :filter id})
                    (reduced (select-keys attrs row-safe-keys))))))
          attrs
          filters))

(m/=> filter-row [:=> [:cat [:sequential [:tuple FilterId ifn?]] :any :map] :map])

;; =============================================================================
;; Boundary helpers
;; =============================================================================

(defn shout!
  "Route `shout` through the registered filters, then act: :pass calls
   `(send! shout)` and returns its value, :divert calls the filter's
   `(:to shout)`, :drop calls nothing; both return nil. A divert target that
   throws is logged by agent-id and filter id only, never rethrown. `send!`
   is the caller's own exit and keeps its own error handling."
  [shout send!]
  (let [{:keys [route to cause] :as d} (route-shout @shout-filters* shout)
        id (:filter d)]
    (case route
      :pass   (send! shout)
      :divert (let [res (r/try-effect* :shout-filter/divert-threw (to shout))]
                (when (r/err? res)
                  (log/warn "[shout-filters] divert target threw"
                            {:agent-id (:agent-id shout) :filter id}))
                nil)
      :drop   (do (when cause
                    (log/warn "[shout-filters] shout dropped, filter failed closed"
                              {:agent-id (:agent-id shout) :filter id :cause cause}))
                  nil))))

(defn row!
  "`attrs` of `ling-id`'s swarm row after the registered row filters."
  [ling-id attrs]
  (filter-row @row-filters* ling-id attrs))
