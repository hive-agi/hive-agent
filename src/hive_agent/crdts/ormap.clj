(ns hive-agent.crdts.ormap
  "ORMap (Observed-Remove Map) CRDT wrapper.

   Each (key,value) write generates a fresh unique tag. Removal tombstones
   the *observed* tags for that key. Merge is union of tagged-pairs minus
   union of tombstones. Concurrent add vs remove of the same key: the add
   wins iff its tag was not yet observed by the remover.

   Roles:
     - :hive/presence (agent announcements)
     - task-claim map

   State shape:
     {:entries    {key #{[tag value]}}    ;; live tags per key
      :tombstones #{tag}}                 ;; removed tags

   Tags: random UUID strings — unique without coordination.

   Stratification: pure values. Tag generation uses java.util.UUID/randomUUID
   which is non-deterministic but only injected at the boundary of `assoc`;
   merge itself is pure and deterministic."
  (:refer-clojure :exclude [assoc dissoc])
  (:require [clojure.set]
            [hive-dsl.result :as r]
            [hive-agent.crdts.schema :as crdtschema]
            [malli.core :as m]))

(defn- ormap?
  "Predicate: x looks like an ORMap value."
  [x]
  (and (map? x)
       (map? (:entries x))
       (set? (:tombstones x))))

(defn new-ormap
  "Create a new empty ORMap. Returns a plain value."
  []
  {:entries {} :tombstones #{}})

(defn- fresh-tag
  []
  (str (java.util.UUID/randomUUID)))

(defn assoc
  "Observed-Remove associate: key -> value. Generates a fresh tag.
   Returns Result<ormap>."
  [orm key value]
  (r/try-effect*
   :crdt/ormap-assoc
   (when-not (ormap? orm)
     (throw (ex-info "not an ormap" {:got orm})))
   (update-in orm [:entries key]
              (fnil conj #{}) [(fresh-tag) value])))

(defn dissoc
  "Observed-Remove delete: tombstones every currently-observed tag for key.
   Concurrent assocs on a peer that never saw those tags will survive.
   Returns Result<ormap>."
  [orm key]
  (r/try-effect*
   :crdt/ormap-dissoc
   (when-not (ormap? orm)
     (throw (ex-info "not an ormap" {:got orm})))
   (let [observed-tags (set (map first (get-in orm [:entries key] #{})))]
     (-> orm
         (update :entries clojure.core/dissoc key)
         (update :tombstones into observed-tags)))))

(defn snapshot
  "Return the current observed state as a plain Clojure map.

   For each key, if multiple live tags exist (concurrent writes), the
   value chosen is deterministic: the one with the smallest tag string.
   This is a *read-side* tiebreak — internally all concurrent writes are
   preserved, so further merges remain correct.

   Returns: Result<map>"
  [orm]
  (r/try-effect*
   :crdt/ormap-snapshot
   (when-not (ormap? orm)
     (throw (ex-info "not an ormap" {:got orm})))
   (let [{:keys [entries tombstones]} orm]
     (into {}
           (keep (fn [[k tag-vals]]
                   (let [live (remove (fn [[t _]] (tombstones t)) tag-vals)]
                     (when (seq live)
                       [k (->> live (sort-by first) first second)]))))
           entries))))

(defn merge-states
  "Commutative, idempotent, associative merge of two ORMap states:
   union of tagged entries minus union of tombstones.

   Returns: Result<ormap>"
  [a b]
  (r/try-effect*
   :crdt/ormap-merge
   (when-not (and (ormap? a) (ormap? b))
     (throw (ex-info "not ormaps" {:a a :b b})))
   (let [tombs (clojure.set/union (:tombstones a) (:tombstones b))
         all-keys (clojure.set/union (set (keys (:entries a)))
                                     (set (keys (:entries b))))
         merged (reduce
                 (fn [acc k]
                   (let [tags (clojure.set/union
                               (get-in a [:entries k] #{})
                               (get-in b [:entries k] #{}))
                         live (into #{} (remove (fn [[t _]] (tombs t))) tags)]
                     (if (seq live)
                       (clojure.core/assoc acc k live)
                       acc)))
                 {} all-keys)]
     {:entries merged :tombstones tombs})))

;; Contracts — inert data until a scoped malli.instrument enables them.
;; assoc/dissoc shadow clojure.core here, hence the fully-qualified targets.
(m/=> new-ormap [:=> [:cat] crdtschema/OrMap])
(m/=> hive-agent.crdts.ormap/assoc [:=> [:cat :any :any :any] :map])
(m/=> hive-agent.crdts.ormap/dissoc [:=> [:cat :any :any] :map])
(m/=> snapshot [:=> [:cat :any] :map])
(m/=> merge-states [:=> [:cat :any :any] :map])
