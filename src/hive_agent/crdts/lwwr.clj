(ns hive-agent.crdts.lwwr
  "LWWR (Last-Writer-Wins Register) CRDT wrapper.

   Scalar register whose merge keeps the write with the highest logical
   timestamp. Ties broken deterministically by node-id, then by value
   (compared via `compare` with str-fallback). Merge is commutative,
   idempotent, associative.

   Roles in the swarm:
     - budget register
     - convergence flag
     - benchmark winner

   State shape:
     {:value v :ts long :node node-id}

   Stratification: pure values; logical clock is internal and bumps on
   each write — wall-clock time is NOT consulted (per an earlier design decision, immutable values are inherently thread-safe;
   wall-clock would inject identity into a value)."
  (:refer-clojure :exclude [read])
  (:require [hive-dsl.result :as r]
            [hive-agent.crdts.schema :as crdtschema]
            [malli.core :as m]))

(defn lwwr?
  "Predicate: x looks like an LWWR value."
  [x]
  (and (map? x)
       (contains? x :value)
       (integer? (:ts x))
       (contains? x :node)))

(defn new-lwwr
  "Create a new LWWR with initial value, logical clock = 0, on the given
   node-id. Returns a plain value — constructor cannot fail."
  [node-id initial-value]
  {:value initial-value :ts 0 :node node-id})


(defn write
  "Write a new value; bumps logical timestamp by one. Returns Result<lwwr>."
  [lwwr value]
  (r/try-effect*
   :crdt/lwwr-write
   (when-not (lwwr? lwwr)
     (throw (ex-info "not an lwwr" {:got lwwr})))
   (-> lwwr
       (assoc :value value)
       (update :ts inc))))

(defn read
  "Read the current winning value. Returns Result<value>."
  [lwwr]
  (r/try-effect*
   :crdt/lwwr-read
   (when-not (lwwr? lwwr)
     (throw (ex-info "not an lwwr" {:got lwwr})))
   (:value lwwr)))

(defn- safe-compare
  "compare with str-fallback so heterogeneous values are still ordered."
  [x y]
  (try (compare x y)
       (catch ClassCastException _
         (compare (pr-str x) (pr-str y)))))

(defn- pick
  "Deterministic pick between two LWWRs. Order: ts desc, node asc, value asc.
   Ensures merge is commutative + idempotent + associative even when the
   generators concoct logically-impossible states (same node + same ts +
   different value)."
  [a b]
  (let [ta (:ts a) tb (:ts b)]
    (cond
      (> ta tb) a
      (< ta tb) b
      :else
      (let [cn (safe-compare (:node a) (:node b))]
        (cond
          (neg? cn) a
          (pos? cn) b
          :else
          (let [cv (safe-compare (:value a) (:value b))]
            (if (pos? cv) a b)))))))

(defn merge-states
  "LWW merge: higher logical timestamp wins; ties broken by node-id, then
   by value, deterministically. Returns Result<lwwr>."
  [a b]
  (r/try-effect*
   :crdt/lwwr-merge
   (when-not (and (lwwr? a) (lwwr? b))
     (throw (ex-info "not lwwrs" {:a a :b b})))
   (pick a b)))

;; Contracts — inert data until a scoped malli.instrument enables them.
(m/=> lwwr? [:=> [:cat :any] :boolean])
(m/=> new-lwwr [:=> [:cat :any :any] crdtschema/LwwRegister])
(m/=> write [:=> [:cat :any :any] :map])
(m/=> read [:=> [:cat :any] :map])
(m/=> merge-states [:=> [:cat :any :any] :map])
