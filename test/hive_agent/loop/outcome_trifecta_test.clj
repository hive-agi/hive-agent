;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.outcome-trifecta-test
  "Trifecta tests (unit/property/golden) for LoopOutcome ADT.

   Unit:    Construction, dispatch, backward-compat map shape
   Property: Totality, structural invariants, roundtrip
   Golden:  Snapshot of outcome->result-map for all variants"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-test.golden :as golden]
            [hive-agent.loop.core :as loop]
            [hive-dsl.adt :refer [adt-case adt-variant]]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-non-empty-string
  (gen/such-that (complement empty?) gen/string-alphanumeric))

(def gen-kg-path
  (gen/fmap #(str "/tmp/agent-" %) gen-non-empty-string))

(def gen-pos-int
  (gen/fmap #(int (Math/abs ^int %)) gen/small-integer))

(def gen-constraint-kw
  (gen/elements [:max-turns :budget-exceeded]))

(def gen-outcome-completed
  (gen/fmap (fn [[r t tc p]]
              (loop/loop-outcome :outcome/completed
                {:result r :turns (int t) :tool-calls-made (int tc) :kg-path p}))
            (gen/tuple gen-non-empty-string gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-aborted
  (gen/fmap (fn [[t tc p]]
              (loop/loop-outcome :outcome/aborted
                {:turns (int t) :tool-calls-made (int tc) :kg-path p}))
            (gen/tuple gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-error
  (gen/fmap (fn [[r t tc p]]
              (loop/loop-outcome :outcome/error
                {:result r :turns (int t) :tool-calls-made (int tc) :kg-path p}))
            (gen/tuple gen-non-empty-string gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-max-turns
  (gen/fmap (fn [[r t tc p]]
              (loop/loop-outcome :outcome/max-turns
                {:result r :turns (int t) :tool-calls-made (int tc) :kg-path p}))
            (gen/tuple gen-non-empty-string gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-constraint
  (gen/fmap (fn [[c t tc p]]
              (loop/loop-outcome :outcome/constraint-hit
                {:constraint c :turns (int t) :tool-calls-made (int tc)
                 :kg-path p :detail {:limit 1.0}}))
            (gen/tuple gen-constraint-kw gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-repeat
  (gen/fmap (fn [[r t tc p]]
              (loop/loop-outcome :outcome/repeat-break
                {:result r :turns (int t) :tool-calls-made (int tc) :kg-path p}))
            (gen/tuple gen-non-empty-string gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-empty-reply
  (gen/fmap (fn [[r t tc p]]
              (loop/loop-outcome :outcome/empty-reply
                {:result r :turns (int t) :tool-calls-made (int tc) :kg-path p}))
            (gen/tuple gen-non-empty-string gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-time-budget
  (gen/fmap (fn [[r t tc p]]
              (loop/loop-outcome :outcome/time-budget
                {:result r :turns (int t) :tool-calls-made (int tc) :kg-path p}))
            (gen/tuple gen-non-empty-string gen-pos-int gen-pos-int gen-kg-path)))

(def gen-outcome-parked
  (gen/fmap (fn [[r t tc p a]]
              (loop/loop-outcome :outcome/parked
                {:result r :turns (int t) :tool-calls-made (int tc) :kg-path p :awaiter-id a}))
            (gen/tuple gen-non-empty-string gen-pos-int gen-pos-int gen-kg-path gen-non-empty-string)))

(def gen-any-outcome
  (gen/one-of [gen-outcome-completed gen-outcome-aborted gen-outcome-error
               gen-outcome-max-turns gen-outcome-constraint gen-outcome-repeat
               gen-outcome-empty-reply gen-outcome-time-budget gen-outcome-parked]))

;; =============================================================================
;; Unit Tests
;; =============================================================================

(deftest adt-registered-test
  (testing "LoopOutcome ADT registered with 11 variants"
    (is (= #{:outcome/completed :outcome/aborted :outcome/error
             :outcome/max-turns :outcome/constraint-hit :outcome/repeat-break
             :outcome/empty-reply :outcome/time-budget :outcome/context-budget
             :outcome/truncated :outcome/parked}
           (:variants loop/LoopOutcome)))))

(deftest construction-shape-test
  (testing "Each variant has correct :adt/type and :adt/variant"
    (doseq [[v fields]
            [[:outcome/completed    {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}]
             [:outcome/aborted      {:turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}]
             [:outcome/error        {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}]
             [:outcome/max-turns    {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}]
             [:outcome/constraint-hit {:constraint :x :turns (int 1) :tool-calls-made (int 0) :kg-path "/t" :detail {}}]
             [:outcome/repeat-break {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}]
             [:outcome/empty-reply  {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}]
             [:outcome/time-budget  {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}]
             [:outcome/parked       {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t" :awaiter-id "a"}]]]
      (let [o (loop/loop-outcome v fields)]
        (is (= :LoopOutcome (:adt/type o)) (str "type for " v))
        (is (= v (:adt/variant o)) (str "variant for " v))
        (is (loop/loop-outcome? o) (str "predicate for " v))))))

(deftest backward-compat-flags-test
  (testing "outcome->result-map preserves legacy boolean flags"
    (let [m-aborted  (loop/outcome->result-map
                       (loop/loop-outcome :outcome/aborted
                         {:turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}))
          m-error    (loop/outcome->result-map
                       (loop/loop-outcome :outcome/error
                         {:result "err" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}))
          m-repeat   (loop/outcome->result-map
                       (loop/loop-outcome :outcome/repeat-break
                         {:result "r" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}))
          m-complete (loop/outcome->result-map
                       (loop/loop-outcome :outcome/completed
                         {:result "ok" :turns (int 1) :tool-calls-made (int 0) :kg-path "/t"}))]
      ;; Flags present on correct variants
      (is (true? (:aborted? m-aborted)))
      (is (true? (:error m-error)))
      (is (true? (:repeat-break? m-repeat)))
      ;; Flags absent on completed
      (is (nil? (:aborted? m-complete)))
      (is (nil? (:error m-complete)))
      (is (nil? (:repeat-break? m-complete))))))

(deftest constraint-result-format-test
  (testing "constraint-hit formats result string with constraint name"
    (let [m (loop/outcome->result-map
              (loop/loop-outcome :outcome/constraint-hit
                {:constraint :budget-exceeded :turns (int 5) :tool-calls-made (int 3)
                 :kg-path "/t" :detail {:cost 2.0 :limit 1.0}}))]
      (is (= :budget-exceeded (:constraint m)))
      (is (re-find #"CONSTRAINT.*budget-exceeded" (:result m))))))

;; =============================================================================
;; Property Tests
;; =============================================================================

(defspec outcome-always-has-adt-type 200
  (prop/for-all [o gen-any-outcome]
    (= :LoopOutcome (:adt/type o))))

(defspec outcome-predicate-consistent 200
  (prop/for-all [o gen-any-outcome]
    (loop/loop-outcome? o)))

(defspec result-map-always-has-required-keys 200
  (prop/for-all [o gen-any-outcome]
    (let [m (loop/outcome->result-map o)]
      (and (contains? m :result)
           (contains? m :turns)
           (contains? m :tool-calls-made)
           (contains? m :kg-path)))))

(defspec result-map-turns-non-negative 200
  (prop/for-all [o gen-any-outcome]
    (let [m (loop/outcome->result-map o)]
      (>= (:turns m) 0))))

(defspec result-map-tool-calls-non-negative 200
  (prop/for-all [o gen-any-outcome]
    (let [m (loop/outcome->result-map o)]
      (>= (:tool-calls-made m) 0))))

(defspec exhaustive-dispatch-never-throws 200
  (prop/for-all [o gen-any-outcome]
    (keyword?
      (adt-case loop/LoopOutcome o
        :outcome/completed      :completed
        :outcome/aborted        :aborted
        :outcome/error          :error
        :outcome/max-turns      :max-turns
        :outcome/constraint-hit :constraint
        :outcome/repeat-break   :repeat-break
        :outcome/empty-reply    :empty-reply
        :outcome/time-budget    :time-budget
        :outcome/context-budget :context-budget
        :outcome/truncated      :truncated
        :outcome/parked         :parked))))

(defspec parked-always-has-flag-and-awaiter 100
  (prop/for-all [o gen-outcome-parked]
    (let [m (loop/outcome->result-map o)]
      (and (true? (:parked? m))
           (= (:awaiter-id o) (:awaiter-id m))
           (nil? (:error m))))))

(defspec aborted-always-has-flag 100
  (prop/for-all [o gen-outcome-aborted]
    (true? (:aborted? (loop/outcome->result-map o)))))

(defspec error-always-has-flag 100
  (prop/for-all [o gen-outcome-error]
    (true? (:error (loop/outcome->result-map o)))))

(defspec repeat-always-has-flag 100
  (prop/for-all [o gen-outcome-repeat]
    (true? (:repeat-break? (loop/outcome->result-map o)))))

(defspec empty-reply-always-has-flag 100
  (prop/for-all [o gen-outcome-empty-reply]
    (true? (:empty-reply? (loop/outcome->result-map o)))))

(defspec time-budget-always-has-flag 100
  (prop/for-all [o gen-outcome-time-budget]
    (true? (:time-budget? (loop/outcome->result-map o)))))

;; =============================================================================
;; Golden Tests
;; =============================================================================

(deftest outcome-result-map-golden
  (golden/assert-golden
    "test/golden/outcome-result-map.edn"
    (let [make (fn [v fields] (loop/outcome->result-map (loop/loop-outcome v fields)))]
      {:completed      (make :outcome/completed
                         {:result "Done" :turns (int 3) :tool-calls-made (int 5) :kg-path "/tmp/d"})
       :aborted        (make :outcome/aborted
                         {:turns (int 2) :tool-calls-made (int 1) :kg-path "/tmp/d"})
       :error          (make :outcome/error
                         {:result "API fail" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/d"})
       :max-turns      (make :outcome/max-turns
                         {:result "warn" :turns (int 50) :tool-calls-made (int 49) :kg-path "/tmp/d"})
       :constraint-hit (make :outcome/constraint-hit
                         {:constraint :budget-exceeded :turns (int 5) :tool-calls-made (int 3)
                          :kg-path "/tmp/d" :detail {:cost 2.0 :limit 1.0}})
       :repeat-break   (make :outcome/repeat-break
                         {:result "stuck" :turns (int 4) :tool-calls-made (int 12) :kg-path "/tmp/d"})
       :empty-reply    (make :outcome/empty-reply
                         {:result "[EMPTY_REPLY] nothing" :turns (int 7) :tool-calls-made (int 2) :kg-path "/tmp/d"})
       :time-budget    (make :outcome/time-budget
                         {:result "report\n\n[TIME_BUDGET] wall-clock budget of 60000 ms exhausted"
                          :turns (int 9) :tool-calls-made (int 6) :kg-path "/tmp/d"})})))
