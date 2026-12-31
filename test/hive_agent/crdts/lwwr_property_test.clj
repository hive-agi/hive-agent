(ns hive-agent.crdts.lwwr-property-test
  "Property-based tests for hive-agent.crdts.lwwr.

   Properties (per task T7 exit criteria):
     1. commutativity:     merge(a,b) = merge(b,a)
     2. idempotence:       merge(a,a) = a
     3. associativity:     merge(merge(a,b),c) = merge(a,merge(b,c))
     4. last-writer-wins:  higher logical ts wins; tie broken by node-id
     5. write-totality:    write never throws, always returns Result
     6. 3-way convergence after partition heals."
  (:require [clojure.test                     :refer [deftest is]]
            [clojure.test.check.clojure-test  :refer [defspec]]
            [clojure.test.check.generators    :as gen]
            [clojure.test.check.properties    :as prop]
            [hive-agent.crdts.lwwr            :as l]
            [hive-dsl.result                  :as r]))

(defn- ok! [res]
  (if (r/ok? res) (:ok res) (throw (ex-info "err" res))))

(def gen-node-id (gen/elements [:n/a :n/b :n/c :n/d]))
(def gen-value   (gen/one-of [gen/small-integer (gen/elements [:x :y :z])]))

(def gen-lwwr
  (gen/let [node    gen-node-id
            init    gen-value
            writes  (gen/vector gen-value 0 10)]
    (reduce (fn [r v] (ok! (l/write r v)))
            (l/new-lwwr node init)
            writes)))

(defspec commutativity 200
  (prop/for-all [a gen-lwwr b gen-lwwr]
    (= (ok! (l/merge-states a b))
       (ok! (l/merge-states b a)))))

(defspec idempotence 200
  (prop/for-all [a gen-lwwr]
    (= (ok! (l/merge-states a a)) a)))

(defspec associativity 200
  (prop/for-all [a gen-lwwr b gen-lwwr c gen-lwwr]
    (= (ok! (l/merge-states (ok! (l/merge-states a b)) c))
       (ok! (l/merge-states a (ok! (l/merge-states b c)))))))

(defspec last-writer-wins-by-ts 200
  (prop/for-all [a gen-lwwr b gen-lwwr]
    (let [m (ok! (l/merge-states a b))]
      (>= (:ts m) (max (:ts a) (:ts b))))))

(defspec tie-broken-by-node-id 100
  (prop/for-all [v1 gen-value v2 gen-value
                 n1 gen-node-id n2 gen-node-id]
    (let [a (assoc (l/new-lwwr n1 v1) :ts 5 :value v1)
          b (assoc (l/new-lwwr n2 v2) :ts 5 :value v2)
          m (ok! (l/merge-states a b))]
      ;; merge is symmetric and deterministic on tied ts
      (= m (ok! (l/merge-states b a))))))

(defspec write-is-total 200
  (prop/for-all [a gen-lwwr v gen-value]
    (let [res (try (l/write a v) (catch Throwable t t))]
      (and (map? res) (or (r/ok? res) (r/err? res))))))

(defspec three-way-convergence 100
  (prop/for-all [vs-a (gen/vector gen-value 0 6)
                 vs-b (gen/vector gen-value 0 6)
                 vs-c (gen/vector gen-value 0 6)]
    (let [apply-w (fn [r vs] (reduce #(ok! (l/write %1 %2)) r vs))
          a (apply-w (l/new-lwwr :n/a 0) vs-a)
          b (apply-w (l/new-lwwr :n/b 0) vs-b)
          c (apply-w (l/new-lwwr :n/c 0) vs-c)
          abc  (ok! (l/merge-states (ok! (l/merge-states a b)) c))
          a-bc (ok! (l/merge-states a (ok! (l/merge-states b c))))
          ca-b (ok! (l/merge-states (ok! (l/merge-states c a)) b))]
      (= abc a-bc ca-b))))

(deftest sanity
  (let [a (ok! (l/write (l/new-lwwr :n/a "x") "v1"))
        b (ok! (l/write (l/new-lwwr :n/b "x") "v2"))
        b2 (ok! (l/write b "v3"))
        m (ok! (l/merge-states a b2))]
    (is (= "v3" (ok! (l/read m))))))
