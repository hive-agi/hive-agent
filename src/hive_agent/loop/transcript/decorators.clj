(ns hive-agent.loop.transcript.decorators
  "Open registry of ITranscriptStore decorators, the fold that applies them,
   and the set of agents whose transcript was refused.

   A decorator is `(fn [{:keys [agent-id project-id store]}] -> Result)`:
     (r/ok nil)        not applicable, the store passes through unchanged
     (r/ok store')     store' replaces the store for the rest of the fold
     (r/err ...)       REFUSAL: this agent must not get a plain store

   Decorators apply in registration order. Re-registering an id replaces the
   decorator in place, keeping its position. A decorator that throws, or
   returns anything that is not a Result, counts as a refusal (fail closed).

   Refused agents are recorded here so every exit path (the ensure-store
   effect, the entry-recorded handler, the bb loop's record-exchange!) can
   drop the agent's exchange without persisting it. Requiring this namespace
   has no side effects."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Value objects
;; =============================================================================

(def DecoratorId
  "Registry key of one decorator."
  :keyword)

(def DecoratorCtx
  "What a decorator is handed."
  [:map
   [:agent-id :string]
   [:project-id {:optional true} [:maybe :string]]
   [:store :any]])

(def Refusal
  "Error payload of a refused fold. Never carries entry content or keys."
  [:map
   [:error :keyword]
   [:decorator DecoratorId]
   [:agent-id :string]
   [:cause {:optional true} [:maybe :keyword]]])

;; =============================================================================
;; Registry (boundary: one atom)
;; =============================================================================

(defonce ^:private registry* (atom []))

(defn register-store-decorator!
  "Register decorator fn `f` under keyword `id`. Re-registering an id replaces
   it in place (registration order is kept). Returns `id`."
  [id f]
  {:pre [(keyword? id) (ifn? f)]}
  (swap! registry*
         (fn [regs]
           (if (some #(= id (first %)) regs)
             (mapv (fn [[k g]] (if (= k id) [k f] [k g])) regs)
             (conj regs [id f]))))
  id)

(defn unregister-store-decorator!
  "Remove the decorator registered under `id`. Returns nil."
  [id]
  (swap! registry* (fn [regs] (filterv #(not= id (first %)) regs)))
  nil)

(defn store-decorators
  "Registered decorators as an ordered vector of [id f]."
  []
  @registry*)

(defn list-store-decorators
  "Registered decorator ids, in application order."
  []
  (mapv first @registry*))

;; =============================================================================
;; Fold
;; =============================================================================

(defn- result? [x]
  (and (map? x) (or (contains? x :ok) (contains? x :error))))

(defn- refusal
  [id agent-id cause]
  (r/err :transcript/decorator-refused
         {:decorator id :agent-id agent-id :cause cause}))

(defn- step
  "Apply one decorator to the store carried in `acc` (a Result). A throw or a
   non-Result return is a refusal."
  [ctx acc [id f]]
  (r/bind acc
          (fn [store]
            (let [wrapped (r/try-effect* :transcript/decorator-threw
                            (f (assoc ctx :store store)))
                  res     (if (r/ok? wrapped) (:ok wrapped) wrapped)]
              (cond
                (not (result? res)) (refusal id (:agent-id ctx) :transcript/decorator-non-result)
                (r/err? res)        (refusal id (:agent-id ctx) (:error res))
                (nil? (:ok res))    (r/ok store)
                :else               (r/ok (:ok res)))))))

(defn apply-store-decorators
  "Fold `decorators` ([id f] pairs, in order) over `(:store ctx)`.
   Returns (r/ok store) with the possibly wrapped store, or the first refusal
   as (r/err :transcript/decorator-refused {:decorator id :agent-id .. :cause ..}).
   Later decorators are not called after a refusal."
  [decorators {:keys [store] :as ctx}]
  (reduce (fn [acc d]
            (let [acc' (step ctx acc d)]
              (if (r/err? acc') (reduced acc') acc')))
          (r/ok store)
          decorators))

(m/=> apply-store-decorators
      [:=> [:cat [:sequential [:tuple DecoratorId ifn?]] DecoratorCtx] :map])

;; =============================================================================
;; Refusal set
;; =============================================================================

(defonce ^:private refused* (atom #{}))

(defn mark-refused!
  "Record that `agent-id`'s transcript was refused. Returns nil."
  [agent-id]
  (when agent-id (swap! refused* conj agent-id))
  nil)

(defn clear-refused!
  "Forget a refusal (the agent's session ended). Returns nil."
  [agent-id]
  (swap! refused* disj agent-id)
  nil)

(defn refused?
  "True when `agent-id`'s transcript was refused by a decorator."
  [agent-id]
  (contains? @refused* agent-id))
