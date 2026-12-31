(ns hive-agent.persona.convergence
  "Convergence detector + harvest for persona trees (T12).

   A persona-tree is a plain map (not an ADT) describing a parent persona
   and its fan-out of child personas, each with its latest MergeResult or
   nil if still pending:

     {:parent   <Persona>
      :children [{:child <Persona :persona/child> :result <MergeResult | nil>}
                 ...]}

   This namespace provides the convergence primitive the supervisor loop
   uses to decide whether the fan-out is complete and, if so, to fold
   every child's payload back into the parent's :state. Everything here
   is pure — no atoms, no I/O.

   Semantics:
     - converged? — true iff every child has a non-nil :merge/ok result.
                    Empty children => true (vacuously converged).
     - any-failed? — short-circuit signal: true if any child has a
                     :merge/err result.
     - progress   — diagnostic counts {:total :ok :err :pending}.
     - harvest    — on a converged tree, fold all children's payloads
                    into the parent's :state via persona/merge-back in a
                    deterministic order (sorted by child :id). Returns a
                    Result<Persona>.

   Tie-break on harvest ordering: children are processed in ascending
   order of (:id child) using `compare`. For map payloads under the
   default map-aware merge, last writer wins — the child with the
   *largest* sorted id overrides earlier children on colliding keys.
   This is documented on `harvest` and is the same policy Clojure's
   `merge` uses when folded in order.

   Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
   SPDX-License-Identifier: LicenseRef-MITNC-1.1"
  (:require [hive-agent.persona :as persona]
            [hive-dsl.result    :as r]))

;; =============================================================================
;; Shape predicate — persona-tree? is a minimal structural check
;; =============================================================================

(defn- child-entry?
  "True for a {:child <child Persona> :result <MergeResult | nil>} map."
  [entry]
  (and (map? entry)
       (contains? entry :child)
       (contains? entry :result)
       (persona/persona? (:child entry))
       (persona/child?   (:child entry))
       (let [res (:result entry)]
         (or (nil? res) (persona/merge-result? res)))))

(defn persona-tree?
  "True when tree is a minimally well-formed persona-tree:
     {:parent <Persona>
      :children [{:child <Persona :persona/child>
                  :result <MergeResult | nil>} ...]}.

   Does not validate relational invariants (e.g. child :parent pointing
   at the parent's :id) — those are enforced elsewhere; here we only
   check shape so the other fns can lean on it without re-checking."
  [tree]
  (and (map? tree)
       (contains? tree :parent)
       (contains? tree :children)
       (persona/persona? (:parent tree))
       (let [cs (:children tree)]
         (and (sequential? cs)
              (every? child-entry? cs)))))

;; =============================================================================
;; Classification helpers
;; =============================================================================

(defn- merge-ok?
  "True when result is a :merge/ok MergeResult."
  [result]
  (and (persona/merge-result? result)
       (= :merge/ok (:adt/variant result))))

(defn- merge-err?
  "True when result is a :merge/err MergeResult."
  [result]
  (and (persona/merge-result? result)
       (= :merge/err (:adt/variant result))))

;; =============================================================================
;; progress — diagnostic counts
;; =============================================================================

(defn progress
  "Return {:total N :ok K :err E :pending P} for `tree`.

   On a malformed tree, returns all-zero counts. Never throws."
  [tree]
  (if-not (persona-tree? tree)
    {:total 0 :ok 0 :err 0 :pending 0}
    (let [children (:children tree)
          total    (count children)]
      (reduce
        (fn [acc {:keys [result]}]
          (cond
            (nil? result)        (update acc :pending inc)
            (merge-ok?  result)  (update acc :ok      inc)
            (merge-err? result)  (update acc :err     inc)
            :else                (update acc :pending inc)))
        {:total total :ok 0 :err 0 :pending 0}
        children))))

;; =============================================================================
;; converged? / any-failed?
;; =============================================================================

(defn converged?
  "True iff every child has a non-nil :merge/ok result.

   Vacuously true for an empty children vector. False for a malformed
   tree — callers that need to distinguish malformed vs pending should
   call `persona-tree?` themselves."
  [tree]
  (and (persona-tree? tree)
       (every? #(merge-ok? (:result %)) (:children tree))))

(defn any-failed?
  "True if any child has a :merge/err result (short-circuit signal).

   False on an empty children vector or a malformed tree."
  [tree]
  (and (persona-tree? tree)
       (boolean (some #(merge-err? (:result %)) (:children tree)))))

;; =============================================================================
;; harvest — fold all children into parent via persona/merge-back
;; =============================================================================

(defn- sort-children
  "Sort children deterministically by (:id child). Uses `compare` on ids,
   so ids must be mutually comparable. Falls back to comparing the
   stringified id when `compare` throws (e.g. heterogeneous id types)."
  [children]
  (sort-by
    (fn [{:keys [child]}] (:id child))
    (fn [a b]
      (try (compare a b)
           (catch Throwable _
             (compare (str a) (str b)))))
    children))

(defn harvest
  "Pure fold: require (converged? tree); otherwise return
   `(err :harvest/not-converged)`.

   On a converged tree, fold each child's :merge/ok payload into the
   parent's :state via `persona/merge-back`, visiting children in
   ascending order of (:id child). The default merge-fn is the same
   map-aware merge used by `persona/merge-back`, so for map payloads
   the last child (by sorted id) wins on colliding keys.

   Returns a Result<Persona>. Never throws.

   Options:
     :merge-fn  — forwarded to persona/merge-back, overriding the
                  default map-aware merge.
     :combine   — :sequential (default). Reserved for future parallel
                  fan-in; accepted now for forward-compat. Any other
                  value yields (err :harvest/bad-opts)."
  ([tree] (harvest tree {}))
  ([tree opts]
   (let [combine  (get opts :combine :sequential)
         merge-fn (:merge-fn opts)]
     (cond
       (not (persona-tree? tree))
       (r/err :harvest/not-converged
              {:reason :malformed-tree})

       (not= combine :sequential)
       (r/err :harvest/bad-opts
              {:reason :unsupported-combine :combine combine})

       (any-failed? tree)
       (r/err :harvest/not-converged
              {:reason  :child-failed
               :failed  (into []
                              (comp (filter #(merge-err? (:result %)))
                                    (map #(:id (:child %))))
                              (:children tree))})

       (not (converged? tree))
       (r/err :harvest/not-converged
              {:reason  :pending
               :pending (into []
                              (comp (filter #(nil? (:result %)))
                                    (map #(:id (:child %))))
                              (:children tree))})

       :else
       (reduce
         (fn [acc {:keys [child result]}]
           (if (r/err? acc)
             acc
             (let [parent' (:ok acc)
                   step    (if merge-fn
                             (persona/merge-back parent' child result merge-fn)
                             (persona/merge-back parent' child result))]
               step)))
         (r/ok (:parent tree))
         (sort-children (:children tree)))))))
