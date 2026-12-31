(ns hive-agent.crdts.gset
  "G-Set (Grow-only Set) CRDT wrapper.

   Append-only set: adds accumulate, no removes. Merge is set union, which
   is trivially commutative, idempotent, and associative.

   Models findings accumulators and error logs in the swarm — an earlier design decision.

   State shape:
     {:elements #{...}}

   Stratification: pure values; no side-effects. All ops return a Result
   per hive-dsl.result — never throw."
  (:require [clojure.set]
            [hive-dsl.result :as r]
            [hive-agent.crdts.schema :as crdtschema]
            [malli.core :as m]))

(defn gset?
  "Predicate: x looks like a G-Set value."
  [x]
  (and (map? x) (set? (:elements x))))

(defn new-gset
  "Create a new empty G-Set. Returns a plain value (not a Result) — the
   constructor cannot fail."
  []
  {:elements #{}})

(defn add
  "Add an element to the G-Set. Idempotent.

   Returns: Result<gset>"
  [gset element]
  (r/try-effect*
   :crdt/gset-add
   (when-not (gset? gset)
     (throw (ex-info "not a g-set" {:got gset})))
   (update gset :elements conj element)))

(defn members
  "Return the current set of members.

   Returns: Result<set>"
  [gset]
  (r/try-effect*
   :crdt/gset-members
   (when-not (gset? gset)
     (throw (ex-info "not a g-set" {:got gset})))
   (:elements gset)))

(defn merge-states
  "Union merge. Commutative, idempotent, associative.

   Returns: Result<gset>"
  [a b]
  (r/try-effect*
   :crdt/gset-merge
   (when-not (and (gset? a) (gset? b))
     (throw (ex-info "not g-sets" {:a a :b b})))
   {:elements (clojure.set/union (:elements a) (:elements b))}))

;; Contracts — inert data until a scoped malli.instrument enables them.
;; Every op but the constructor returns a Result, so the return is :map rather
;; than GSet; the VALUE schema is what `gset?` and the property tests share.
(m/=> gset? [:=> [:cat :any] :boolean])
(m/=> new-gset [:=> [:cat] crdtschema/GSet])
(m/=> add [:=> [:cat :any :any] :map])
(m/=> members [:=> [:cat :any] :map])
(m/=> merge-states [:=> [:cat :any :any] :map])
