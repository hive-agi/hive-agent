(ns hive-agent.crdts.ormap-property-test
  "Property-based tests for hive-agent.crdts.ormap.

   Properties (per task T7 exit criteria):
     1. commutativity:    merge(a,b) = merge(b,a)
     2. idempotence:      merge(a,a) = a
     3. associativity:    merge(merge(a,b),c) = merge(a,merge(b,c))
     4. observed-remove:  concurrent add (with new tag) survives a remove
                          that did not observe it
     5. assoc/dissoc-totality: never throw, always return Result
     6. 3-way convergence after random partitioned op-streams."
  (:require [clojure.test                     :refer [deftest is]]
            [clojure.test.check.clojure-test  :refer [defspec]]
            [clojure.test.check.generators    :as gen]
            [clojure.test.check.properties    :as prop]
            [hive-agent.crdts.ormap           :as o]
            [hive-dsl.result                  :as r]))

(defn- ok! [res]
  (if (r/ok? res) (:ok res) (throw (ex-info "err" res))))

(def gen-key   (gen/elements [:k1 :k2 :k3 :k4]))
(def gen-value (gen/one-of [gen/small-integer (gen/elements [:a :b :c])]))

(def gen-op
  ;; gen/let to allow dependent bindings (caveat)
  (gen/let [tag  (gen/elements [:assoc :dissoc])
            k    gen-key
            v    gen-value]
    (case tag
      :assoc  [:assoc k v]
      :dissoc [:dissoc k])))

(defn- apply-op [orm op]
  (case (first op)
    :assoc  (ok! (o/assoc orm (nth op 1) (nth op 2)))
    :dissoc (ok! (o/dissoc orm (nth op 1)))))

(def gen-ormap
  (gen/fmap
   (fn [ops] (reduce apply-op (o/new-ormap) ops))
   (gen/vector gen-op 0 20)))

(defspec commutativity 200
  (prop/for-all [a gen-ormap b gen-ormap]
    (= (ok! (o/merge-states a b))
       (ok! (o/merge-states b a)))))

(defspec idempotence 200
  (prop/for-all [a gen-ormap]
    (= (ok! (o/merge-states a a)) a)))

(defspec associativity 200
  (prop/for-all [a gen-ormap b gen-ormap c gen-ormap]
    (= (ok! (o/merge-states (ok! (o/merge-states a b)) c))
       (ok! (o/merge-states a (ok! (o/merge-states b c)))))))

(defspec observed-remove
  100
  (prop/for-all [k gen-key v1 gen-value v2 gen-value]
    ;; Peer A: assoc k=v1, then dissoc k.
    ;; Peer B (concurrent, never saw A's tag): assoc k=v2.
    ;; Merge: B's tag was not tombstoned -> k=v2 must survive.
    (let [a0 (ok! (o/assoc (o/new-ormap) k v1))
          a1 (ok! (o/dissoc a0 k))
          b  (ok! (o/assoc (o/new-ormap) k v2))
          m  (ok! (o/merge-states a1 b))
          snap (ok! (o/snapshot m))]
      (= v2 (get snap k)))))

(defspec assoc-is-total 200
  (prop/for-all [a gen-ormap k gen-key v gen-value]
    (let [res (try (o/assoc a k v) (catch Throwable t t))]
      (and (map? res) (or (r/ok? res) (r/err? res))))))

(defspec dissoc-is-total 200
  (prop/for-all [a gen-ormap k gen-key]
    (let [res (try (o/dissoc a k) (catch Throwable t t))]
      (and (map? res) (or (r/ok? res) (r/err? res))))))

(defspec three-way-convergence 50
  (prop/for-all [ops-a (gen/vector gen-op 0 10)
                 ops-b (gen/vector gen-op 0 10)
                 ops-c (gen/vector gen-op 0 10)]
    (let [apply-ops (fn [orm ops] (reduce apply-op orm ops))
          a (apply-ops (o/new-ormap) ops-a)
          b (apply-ops (o/new-ormap) ops-b)
          c (apply-ops (o/new-ormap) ops-c)
          abc  (ok! (o/merge-states (ok! (o/merge-states a b)) c))
          a-bc (ok! (o/merge-states a (ok! (o/merge-states b c))))
          ca-b (ok! (o/merge-states (ok! (o/merge-states c a)) b))]
      (= abc a-bc ca-b))))

(deftest sanity
  (let [m (ok! (o/assoc (o/new-ormap) :k :v))]
    (is (= {:k :v} (ok! (o/snapshot m))))
    (let [m2 (ok! (o/dissoc m :k))]
      (is (= {} (ok! (o/snapshot m2)))))))
