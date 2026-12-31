(ns hive-agent.persona
  "Persona aggregate ADT + pure spawn / merge-back functions (T5).

   A Persona is the loop-local identity that wraps an AgentState plus the
   budget and parent-pointer metadata needed to fork sub-personas and
   reconcile their work. This namespace is the pure data layer — wiring
   to the Spawner / Merger ports (hive-agent.ports.*) and the real fork
   implementation (T11) happens elsewhere.

   Contents:
     - Persona       — root / child variants
     - PersonaConfig — spawn input record
     - MergeResult   — merge-back input record
     - spawn         — Parent x PersonaConfig x ChildId -> Result<ChildPersona>
     - merge-back    — Parent x ChildPersona x MergeResult -> Result<Parent>

   Design rules (short):
     - spawn refuses to run when the parent carries a terminal AgentState
       (see hive-agent.state/terminal?). Otherwise the child's :parent
       is set to (:id parent) and the child's :budget is a *clone* of the
       configured budget (no proportional deduction — sharing/splitting
       is the Spawner implementation's concern, not the aggregate's).
     - merge-back on :merge/ok folds (:payload result) into the parent's
       :state via the caller-supplied merge-fn (default: `merge` when
       state is a map, else `(fn [s _] s)` — identity on non-map states).
     - merge-back on :merge/err returns an err Result with category
       :persona/merge-failed carrying the child id and failure detail.
     - Neither function throws; both return Results.

   This ns is intentionally free of hive-mcp dependencies.

   Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
   SPDX-License-Identifier: LicenseRef-MITNC-1.1"
  (:require [hive-dsl.adt    :as adt :refer [defadt adt-case]]
            [hive-dsl.result :as r]
            [hive-agent.state :as state]
            [malli.core :as m]))

;; =============================================================================
;; Persona ADT — loop-local identity wrapping an AgentState
;; =============================================================================

(defadt Persona
  "Loop-local persona record.

   Variants:
     :persona/root   — top-level persona (no parent)
     :persona/child  — a spawned child carrying its own budget snapshot"
  [:persona/root  {:id any? :parent nil? :state any?}]
  [:persona/child {:id any? :parent any? :state any? :budget map?}])

(def all-personas
  "Set of all Persona variant keywords."
  (:variants Persona))

(defn root?
  "True if the persona is a :persona/root."
  [p]
  (= :persona/root (adt/adt-variant p)))

(m/=> root? [:=> [:cat :any] :boolean])

(defn child?
  "True if the persona is a :persona/child."
  [p]
  (= :persona/child (adt/adt-variant p)))

(m/=> child? [:=> [:cat :any] :boolean])

;; =============================================================================
;; PersonaConfig ADT — input record for spawn
;; =============================================================================

(defadt PersonaConfig
  "Configuration for spawning a child persona.

   Variants:
     :config/default — default template carrying a budget snapshot and a
                       strategy keyword for the child's initial loop mode."
  [:config/default {:budget map? :strategy keyword?}])

;; =============================================================================
;; MergeResult ADT — input record for merge-back
;; =============================================================================

(defadt MergeResult
  "Result envelope from a child persona, consumed by merge-back.

   Variants:
     :merge/ok   — child completed, :payload is folded into parent :state
     :merge/err  — child failed, :reason + :detail surface to the parent"
  [:merge/ok  {:payload any?}]
  [:merge/err {:reason keyword? :detail any?}])

;; =============================================================================
;; spawn — pure Parent x PersonaConfig x ChildId -> Result<ChildPersona>
;; =============================================================================

(defn- parent-is-terminal?
  "True if the parent's :state is an AgentState in a terminal variant."
  [parent]
  (let [s (:state parent)]
    (and (state/agent-state? s)
         (state/terminal? s))))

(defn spawn
  "Pure fork: derive a :persona/child from parent + cfg, stamped with child-id.

   Rejects spawning when the parent carries a terminal AgentState. The
   child's :budget is a plain clone of the configured budget (proportional
   deduction is the Spawner impl's concern, not the aggregate's).

   Never throws; returns a Result.

     ok  -> child persona
     err -> :persona/spawn-denied  {:from :terminal | :invalid-cfg, ...}"
  [parent cfg child-id]
  (cond
    (not (persona? parent))
    (r/err :persona/spawn-denied
           {:reason :invalid-parent :parent parent})

    (not (persona-config? cfg))
    (r/err :persona/spawn-denied
           {:reason :invalid-cfg :cfg cfg})

    (parent-is-terminal? parent)
    (r/err :persona/spawn-denied
           {:reason :terminal :parent-id (:id parent)})

    :else
    (adt-case PersonaConfig cfg
      :config/default
      (r/ok (persona :persona/child
                     {:id     child-id
                      :parent (:id parent)
                      :state  (:state parent)
                      :budget (into {} (:budget cfg))})))))

(def ^:private SpawnResult
  "What `spawn` returns: ok with the child persona, or :persona/spawn-denied."
  [:or
   [:map [:ok PersonaMalli]]
   [:map [:error [:= :persona/spawn-denied]] [:reason {:optional true} keyword?]]])

(m/=> spawn
  ;; Total: any argument is accepted and a non-persona is refused as an err
  ;; Result. Each [:or Schema :any] still GENERATES real personas and configs.
  [:=> [:cat [:or PersonaMalli :any] [:or PersonaConfigMalli :any] :any] SpawnResult])

;; =============================================================================
;; merge-back — pure Parent x ChildPersona x MergeResult -> Result<Parent>
;; =============================================================================

(defn- default-merge-fn
  "Merge child payload into parent state. Map-aware; identity otherwise."
  [parent-state payload]
  (cond
    (and (map? parent-state) (map? payload)) (merge parent-state payload)
    (map? parent-state)                      parent-state
    :else                                    parent-state))

(defn- rebuild-parent
  "Return a new Persona value of the same variant as `parent` with :state
   replaced by `new-state`. Preserves all other fields."
  [parent new-state]
  (adt-case Persona parent
    :persona/root  (persona :persona/root
                            {:id     (:id parent)
                             :parent nil
                             :state  new-state})
    :persona/child (persona :persona/child
                            {:id     (:id parent)
                             :parent (:parent parent)
                             :state  new-state
                             :budget (:budget parent)})))

(defn merge-back
  "Pure merge-back: fold a child's MergeResult into the parent's :state.

   On :merge/ok  -> ok Result carrying a parent persona with updated :state
                    (via merge-fn, defaulting to map-aware merge).
   On :merge/err -> err Result with category :persona/merge-failed and
                    {:child-id :reason :detail} payload.

   Never throws. Unknown / invalid arguments also return err Results."
  ([parent child result]
   (merge-back parent child result default-merge-fn))
  ([parent child result merge-fn]
   (cond
     (not (persona? parent))
     (r/err :persona/merge-failed
            {:reason :invalid-parent :parent parent})

     (not (persona? child))
     (r/err :persona/merge-failed
            {:reason :invalid-child :child child})

     (not (merge-result? result))
     (r/err :persona/merge-failed
            {:reason :invalid-result :result result})

     :else
     (adt-case MergeResult result
       :merge/ok  (r/ok (rebuild-parent
                         parent
                         (merge-fn (:state parent) (:payload result))))
       :merge/err (r/err :persona/merge-failed
                         {:child-id (:id child)
                          :reason   (:reason result)
                          :detail   (:detail result)})))))

(def ^:private MergeBackResult
  "What `merge-back` returns: ok with the parent persona, or :persona/merge-failed."
  [:or
   [:map [:ok PersonaMalli]]
   [:map [:error [:= :persona/merge-failed]]]])

(m/=> merge-back
  [:function
   [:=> [:cat [:or PersonaMalli :any] [:or PersonaMalli :any] [:or MergeResultMalli :any]]
    MergeBackResult]
   [:=> [:cat [:or PersonaMalli :any] [:or PersonaMalli :any] [:or MergeResultMalli :any]
         [:=> [:cat :any :any] :any]]
    MergeBackResult]])

;; =============================================================================
;; Convenience constructors
;; =============================================================================

(defn root
  "Convenience: build a :persona/root persona."
  [id parent-state]
  (persona :persona/root {:id id :parent nil :state parent-state}))

(m/=> root [:=> [:cat :any :any] PersonaMalli])
