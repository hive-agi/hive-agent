(ns hive-agent.crdts.cdvcs-property-test
  "Property-based tests for hive-agent.crdts.cdvcs.

   Properties (per task T7 exit criteria):
     1. history-monotonicity: union-merge never drops commits
     2. branch-isolation:     committing on branch X does not change
                              heads of branch Y
     3. merge-produces-commit: merge yields a commit whose parents are
                               the prior heads
     4. 3-way convergence:     three peers with concurrent commits on
                               the same branch converge after gossip
     5. commit/branch/merge-totality: ops return Result, never throw
     6. merge-states is commutative + idempotent + associative."
  (:require [clojure.test                     :refer [deftest is]]
            [clojure.test.check.clojure-test  :refer [defspec]]
            [clojure.test.check.generators    :as gen]
            [clojure.test.check.properties    :as prop]
            [hive-agent.crdts.cdvcs           :as c]
            [hive-dsl.result                  :as r]))

(defn- ok! [res]
  (if (r/ok? res) (:ok res) (throw (ex-info "err" res))))

(def gen-payload (gen/elements [:p1 :p2 :p3 :p4 :p5]))
(def gen-branch  (gen/elements [:main :feature :bugfix]))

(defn- pick-parent [cdvcs branch]
  (or (first (get-in cdvcs [:branches branch] #{}))
      (:root cdvcs)))

(def gen-cdvcs
  "Generate a CDVCS by folding random commits over a fresh root."
  (gen/let [n    (gen/choose 0 8)
            ps   (gen/vector gen-payload n)
            bs   (gen/vector gen-branch n)]
    (reduce
     (fn [cd [pl br]]
       (:cdvcs (ok! (c/commit cd br [(pick-parent cd br)] pl))))
     (c/new-cdvcs)
     (map vector ps bs))))

(defspec history-monotonicity 100
  (prop/for-all [a gen-cdvcs b gen-cdvcs]
    (let [m (ok! (c/merge-states a b))
          all-ids (clojure.set/union (set (keys (:commits a)))
                                     (set (keys (:commits b))))]
      (= all-ids (set (keys (:commits m)))))))

(defspec branch-isolation 100
  (prop/for-all [cd     gen-cdvcs
                 pl     gen-payload]
    ;; Commit on :feature; :main heads must be unchanged.
    (let [main-before (get-in cd [:branches :main] #{})
          parent (pick-parent cd :feature)
          {cd2 :cdvcs} (ok! (c/commit cd :feature [parent] pl))
          main-after (get-in cd2 [:branches :main] #{})]
      (= main-before main-after))))

(defspec merge-produces-commit 100
  (prop/for-all [pa gen-payload pb gen-payload]
    (let [c0 (c/new-cdvcs)
          {ca :cdvcs ida :id} (ok! (c/commit c0 :main [(:root c0)] pa))
          c1 (ok! (c/branch ca :feature ida))
          {cb :cdvcs idb :id} (ok! (c/commit c1 :feature [ida] pb))
          {cm :cdvcs idm :id}
          (ok! (c/merge cb :main :feature (fn [pls] (vec pls))))
          parents (get-in cm [:commits idm :parents])]
      (and (contains? (:commits cm) idm)
           (= #{idm} (get-in cm [:branches :main]))
           ;; merge commit has both prior heads as parents
           (= #{ida idb} (set parents))))))

(defspec merge-states-commutative 100
  (prop/for-all [a gen-cdvcs b gen-cdvcs]
    (= (ok! (c/merge-states a b))
       (ok! (c/merge-states b a)))))

(defspec merge-states-idempotent 100
  (prop/for-all [a gen-cdvcs]
    (= (ok! (c/merge-states a a)) a)))

(defspec merge-states-associative 50
  (prop/for-all [a gen-cdvcs b gen-cdvcs cd gen-cdvcs]
    (= (ok! (c/merge-states (ok! (c/merge-states a b)) cd))
       (ok! (c/merge-states a (ok! (c/merge-states b cd)))))))

(defspec commit-is-total 100
  (prop/for-all [cd gen-cdvcs br gen-branch pl gen-payload]
    (let [parent (pick-parent cd br)
          res (try (c/commit cd br [parent] pl) (catch Throwable t t))]
      (and (map? res) (or (r/ok? res) (r/err? res))))))

(defspec three-way-convergence 30
  (prop/for-all [ops-a (gen/vector gen-payload 0 4)
                 ops-b (gen/vector gen-payload 0 4)
                 ops-c (gen/vector gen-payload 0 4)]
    (let [build (fn [pls]
                  (reduce
                   (fn [cd pl]
                     (:cdvcs (ok! (c/commit cd :main
                                            [(pick-parent cd :main)] pl))))
                   (c/new-cdvcs) pls))
          a (build ops-a) b (build ops-b) cd (build ops-c)
          abc  (ok! (c/merge-states (ok! (c/merge-states a b)) cd))
          a-bc (ok! (c/merge-states a (ok! (c/merge-states b cd))))
          ca-b (ok! (c/merge-states (ok! (c/merge-states cd a)) b))]
      (= abc a-bc ca-b))))

(deftest sanity
  (let [c0 (c/new-cdvcs)
        {c1 :cdvcs id1 :id} (ok! (c/commit c0 :main [(:root c0)] :hello))]
    (is (contains? (:commits c1) id1))
    (is (= #{id1} (get-in c1 [:branches :main])))))
