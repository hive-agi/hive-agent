(ns hive-agent.swarm.claim.schedule-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.claim.schedule :as schedule]
            [hive-agent.swarm.claim.span :as span]))

(def ^:private f "/repo/src/app/core.clj")
(def ^:private g "/repo/src/app/other.clj")

(def ^:private callers
  {"app.core/alpha" ["app.core/beta"]})

(defn- callers-fn [qn] (get callers qn []))

(defn- job
  ([id spans] (job id spans []))
  ([id spans deps] {:job/id id :job/spans spans :job/depends-on deps}))

(defn- body [qn] (span/form-span f qn :body))

;; =============================================================================
;; Golden
;; =============================================================================

(deftest two-forms-of-one-file-share-a-wave
  (let [p (schedule/plan [(job :a [(body "app.core/alpha")])
                          (job :b [(body "app.core/delta")])])]
    (is (= [[:a :b]] (:waves p)))
    (is (empty? (:collisions p)))
    (is (true? (:optimal? p)))))

(deftest the-same-form-splits-into-two-waves
  (let [p (schedule/plan [(job :a [(body "app.core/alpha")])
                          (job :b [(body "app.core/alpha")])])]
    (is (= [[:a] [:b]] (:waves p)))
    (is (= [{:jobs [:a :b] :reason :same-form}]
           (mapv #(select-keys % [:jobs :reason]) (:collisions p))))))

(deftest a-whole-file-job-excludes-every-form-in-that-file
  (is (= [[:a :c] [:b]]
         (:waves (schedule/plan [(job :a [f])
                                 (job :b [(body "app.core/alpha")])
                                 (job :c [g])])))))

(deftest a-signature-change-excludes-its-callers-only-with-a-graph
  (let [jobs [(job :sig [(span/form-span f "app.core/alpha" :signature)])
              (job :caller [(body "app.core/beta")])]]
    (is (= [[:sig] [:caller]]
           (:waves (schedule/plan jobs {:callers-fn callers-fn}))))
    (is (= [[:sig :caller]] (:waves (schedule/plan jobs))))))

(deftest dependencies-order-waves
  (is (= [[:a] [:b] [:c]]
         (:waves (schedule/plan [(job :c [] [:b])
                                 (job :b [] [:a])
                                 (job :a [])])))))

(deftest a-dependency-outside-the-manifest-counts-as-satisfied
  (is (= [[:a]] (:waves (schedule/plan [(job :a [] [:elsewhere])])))))

(deftest a-dependency-cycle-is-unplaced-with-everything-behind-it
  (let [p (schedule/plan [(job :a [] [:b])
                          (job :b [] [:a])
                          (job :c [] [:a])
                          (job :d [])])]
    (is (= [[:d]] (:waves p)))
    (is (= [:a :b :c] (:unplaced p)))))

(deftest exact-finds-fewer-waves-than-manifest-order-packing
  (testing "collisions 1-2, 2-3, 3-4 in manifest order 1 4 2 3"
    (let [jobs [(job 1 [(body "q/a")])
                (job 4 [(body "q/c")])
                (job 2 [(body "q/a") (body "q/b")])
                (job 3 [(body "q/b") (body "q/c")])]
          exact  (schedule/plan jobs)
          greedy (schedule/plan jobs {:exact-limit 0})]
      (is (= 2 (count (:waves exact))))
      (is (true? (:optimal? exact)))
      (is (= 3 (count (:waves greedy))))
      (is (false? (:optimal? greedy))))))

(deftest a-held-claim-blocks-a-job-and-defers-its-dependents
  (let [held [(assoc (body "app.core/alpha") :claim/slave "ling-9")]
        p    (schedule/plan [(job :a [(body "app.core/alpha")])
                             (job :b [] [:a])
                             (job :c [(body "app.core/delta")])]
                            {:held held})]
    (is (= [[:c]] (:waves p)))
    (is (= [:a] (mapv :job/id (:blocked p))))
    (is (= "ling-9" (-> p :blocked first :conflicts first :held-by)))
    (is (= [:b] (:deferred p)))
    (is (empty? (:unplaced p)))))

(deftest a-job-is-not-blocked-by-its-own-agent
  (let [held [(assoc (body "app.core/alpha") :claim/slave "ling-1")]]
    (is (= [[:a]]
           (:waves (schedule/plan [(assoc (job :a [(body "app.core/alpha")])
                                          :job/agent "ling-1")]
                                  {:held held}))))))

(deftest no-jobs-no-waves
  (is (= {:waves [] :optimal? true :collisions [] :blocked [] :deferred [] :unplaced []}
         (schedule/plan []))))

;; =============================================================================
;; Properties
;; =============================================================================

(def ^:private gen-span
  (gen/let [file (gen/elements ["/r/a.clj" "/r/b.clj"])
            qn   (gen/elements ["n/a" "n/b" "n/c" "n/d"])
            mode (gen/frequency [[6 (gen/return :body)]
                                 [2 (gen/return :signature)]
                                 [1 (gen/return :file)]])]
    (if (= :file mode)
      (span/file-span file)
      (span/form-span file qn mode))))

(def ^:private gen-jobs
  "Jobs whose dependencies point only at earlier ids, so they are acyclic."
  (gen/let [n     (gen/choose 0 9)
            spans (gen/vector (gen/vector gen-span 0 3) n)
            deps  (gen/vector (gen/vector (gen/choose 0 8) 0 2) n)]
    (mapv (fn [i ss ds] (job i ss (vec (distinct (filter #(< % i) ds)))))
          (range n) spans deps)))

(def ^:private gen-callers
  (gen/map (gen/elements ["n/a" "n/b" "n/c" "n/d"])
           (gen/vector (gen/elements ["n/a" "n/b" "n/c" "n/d"]) 0 2)))

(defn- valid-plan?
  [callers-fn jobs {:keys [waves]}]
  (let [by-id   (into {} (map (juxt :job/id identity)) jobs)
        wave-of (into {} (for [[k w] (map-indexed vector waves) id w] [id k]))]
    (and (= (sort (keys by-id)) (sort (mapcat identity waves)))
         (every? (fn [w]
                   (every? (fn [[a b]]
                             (or (= a b)
                                 (nil? (schedule/collision callers-fn (by-id a) (by-id b)))))
                           (for [a w b w] [a b])))
                 waves)
         (every? (fn [j]
                   (every? #(< (wave-of %) (wave-of (:job/id j))) (:job/depends-on j)))
                 jobs))))

(defspec every-plan-is-a-valid-schedule 150
  (prop/for-all [jobs gen-jobs
                 cs   gen-callers
                 lim  (gen/elements [0 16])]
    (let [callers-fn #(get cs % [])]
      (valid-plan? callers-fn jobs
                   (schedule/plan jobs {:callers-fn callers-fn :exact-limit lim})))))

(defspec exact-never-uses-more-waves-than-greedy 150
  (prop/for-all [jobs gen-jobs
                 cs   gen-callers]
    (let [opts {:callers-fn #(get cs % [])}]
      (<= (count (:waves (schedule/plan jobs opts)))
          (count (:waves (schedule/plan jobs (assoc opts :exact-limit 0))))))))

(defn- brute-minimum
  "Fewest waves by trying every assignment of jobs to at most n waves."
  [callers-fn jobs]
  (let [n     (count jobs)
        by-id (into {} (map (juxt :job/id identity)) jobs)
        ok?   (fn [assign]
                (and (every? (fn [j] (every? #(< (assign %) (assign (:job/id j)))
                                             (:job/depends-on j)))
                             jobs)
                     (every? (fn [[a b]]
                               (or (>= a b)
                                   (not= (assign a) (assign b))
                                   (nil? (schedule/collision callers-fn (by-id a) (by-id b)))))
                             (for [a (range n) b (range n)] [a b]))))
        assigns (fn assigns [i k]
                  (if (= i n)
                    [{}]
                    (for [m (assigns (inc i) k) w (range k)] (assoc m i w))))]
    (if (zero? n)
      0
      (first (filter (fn [k] (some ok? (assigns 0 k))) (range 1 (inc n)))))))

(def ^:private gen-few-jobs
  (gen/fmap #(vec (take 5 %)) gen-jobs))

(defspec exact-matches-brute-force 60
  (prop/for-all [jobs gen-few-jobs
                 cs   gen-callers]
    (let [callers-fn #(get cs % [])]
      (= (brute-minimum callers-fn jobs)
         (count (:waves (schedule/plan jobs {:callers-fn callers-fn})))))))

(deftest the-universe-of-the-properties-is-not-empty
  (let [plans (map schedule/plan (gen/sample gen-jobs 60))]
    (is (some #(seq (:collisions %)) plans))
    (is (some #(< 1 (count (:waves %))) plans))))
