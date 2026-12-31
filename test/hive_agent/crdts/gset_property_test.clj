(ns hive-agent.crdts.gset-property-test
  "Property-based tests for hive-agent.crdts.gset.

   Properties (per task T7 exit criteria):
     1. commutativity:    merge(a, b) = merge(b, a)
     2. idempotence:      merge(a, a) = a
     3. associativity:    merge(merge(a,b), c) = merge(a, merge(b,c))
     4. union:            members(merge(a,b)) = (union members(a) members(b))
     5. add-totality:     add never throws, always returns Result
     6. 3-way convergence: peers with random partitioned op-streams
                          converge to identical state after merging."
  (:require [clojure.test                     :refer [deftest is]]
            [clojure.test.check.clojure-test  :refer [defspec]]
            [clojure.test.check.generators    :as gen]
            [clojure.test.check.properties    :as prop]
            [hive-agent.crdts.gset            :as g]
            [hive-dsl.result                  :as r]))

(def gen-element
  (gen/one-of [gen/small-integer
               (gen/elements [:a :b :c :d :e])
               gen/string-alphanumeric]))

(defn- ok!
  "Unwrap a Result, throw if err — use only inside test bodies."
  [res]
  (if (r/ok? res) (:ok res) (throw (ex-info "err" res))))

(def gen-gset
  "Generate a G-Set by folding random adds over an empty G-Set."
  (gen/fmap
   (fn [els]
     (reduce (fn [g e] (ok! (g/add g e))) (g/new-gset) els))
   (gen/vector gen-element 0 30)))

(defspec commutativity 200
  (prop/for-all [a gen-gset b gen-gset]
    (= (ok! (g/merge-states a b))
       (ok! (g/merge-states b a)))))

(defspec idempotence 200
  (prop/for-all [a gen-gset]
    (= (ok! (g/merge-states a a)) a)))

(defspec associativity 200
  (prop/for-all [a gen-gset b gen-gset c gen-gset]
    (= (ok! (g/merge-states (ok! (g/merge-states a b)) c))
       (ok! (g/merge-states a (ok! (g/merge-states b c)))))))

(defspec union-property 200
  (prop/for-all [a gen-gset b gen-gset]
    (= (ok! (g/members (ok! (g/merge-states a b))))
       (clojure.set/union (ok! (g/members a)) (ok! (g/members b))))))

(defspec add-is-total 200
  (prop/for-all [a gen-gset e gen-element]
    (let [res (try (g/add a e) (catch Throwable t t))]
      (and (map? res) (or (r/ok? res) (r/err? res))))))

(defspec three-way-convergence 100
  (prop/for-all [ops-a (gen/vector gen-element 0 20)
                 ops-b (gen/vector gen-element 0 20)
                 ops-c (gen/vector gen-element 0 20)]
    (let [apply-ops (fn [g ops] (reduce #(ok! (g/add %1 %2)) g ops))
          a (apply-ops (g/new-gset) ops-a)
          b (apply-ops (g/new-gset) ops-b)
          c (apply-ops (g/new-gset) ops-c)
          ;; partition heals: each peer merges in different orders
          ab (ok! (g/merge-states a b))
          abc (ok! (g/merge-states ab c))
          bc (ok! (g/merge-states b c))
          a-bc (ok! (g/merge-states a bc))
          ca (ok! (g/merge-states c a))
          ca-b (ok! (g/merge-states ca b))]
      (= abc a-bc ca-b))))

(deftest sanity
  (is (r/ok? (g/add (g/new-gset) :x)))
  (is (= #{:x :y}
         (ok! (g/members
               (ok! (g/merge-states
                     (ok! (g/add (g/new-gset) :x))
                     (ok! (g/add (g/new-gset) :y)))))))))
