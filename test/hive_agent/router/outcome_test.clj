(ns hive-agent.router.outcome-test
  "Tests for hive-agent.router.outcome: pure validation, aggregation, and
   weight calculation. No fixtures, no with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.router.outcome :as sut]
            [malli.core :as m]))

(def valid-outcome
  {:run-id "run-1"
   :provider "venice"
   :model "deepseek-v4"
   :work-class :grunt
   :pool :cheap
   :strategy :round-robin
   :result :pass
   :turns 5
   :cost-usd 0.02
   :at 1700000000000})

(def outcomes-fixture
  "Six outcomes across two models (deepseek-v4, qwen) and two work classes
   (:grunt, :review). Used to verify report grouping and weights."
  [{:run-id "r1"  :provider "venice" :model "deepseek-v4" :work-class :grunt  :pool :cheap    :strategy :round-robin  :result :pass     :turns 5  :cost-usd 0.02  :at 1}
   {:run-id "r2"  :provider "venice" :model "deepseek-v4" :work-class :grunt  :pool :cheap    :strategy :round-robin  :result :pass     :turns 8  :cost-usd 0.03  :at 2}
   {:run-id "r3"  :provider "venice" :model "deepseek-v4" :work-class :review :pool :mid      :strategy :health-aware  :result :truncated :turns 3  :cost-usd 0.01  :at 3}
   {:run-id "r4"  :provider "openai"  :model "qwen"       :work-class :grunt  :pool :cheap    :strategy :weighted     :result :error     :turns 2  :cost-usd 0.005 :at 4}
   {:run-id "r5"  :provider "openai"  :model "qwen"       :work-class :review :pool :frontier :strategy :cheapest-first :result :pass     :turns 10 :cost-usd 0.125 :at 5}
   {:run-id "r6"  :provider "openai"  :model "qwen"       :work-class :review :pool :frontier :strategy :cheapest-first :result :killed   :turns 1  :cost-usd 0.125 :at 6}])

(deftest valid-map-passes-outcome-test
  (testing "a fully valid outcome map passes through unchanged"
    (is (= valid-outcome (sut/outcome valid-outcome))))
  (testing "an outcome with optional :reviewer still passes"
    (is (= {:run-id "r" :provider "a" :model "b" :work-class :x :pool :y
            :strategy :z :result :pass :turns 0 :cost-usd 0.0 :at 0
            :reviewer {:provider "c" :model "d"}}
           (sut/outcome {:run-id "r" :provider "a" :model "b" :work-class :x
                         :pool :y :strategy :z :result :pass :turns 0
                         :cost-usd 0.0 :at 0
                         :reviewer {:provider "c" :model "d"}})))))

(deftest invalid-result-throws-test
  (testing "an unknown :result keyword throws with :errors in ex-data"
    (try
      (sut/outcome (assoc valid-outcome :result :bogus))
      (is false "should have thrown")
      (catch clojure.lang.ExceptionInfo e
        (is (contains? (ex-data e) :errors))
        (is (= "invalid router outcome" (ex-message e)))))))

(deftest negative-cost-throws-test
  (testing "a negative :cost-usd throws with :errors in ex-data"
    (try
      (sut/outcome (assoc valid-outcome :cost-usd -1.0))
      (is false "should have thrown")
      (catch clojure.lang.ExceptionInfo e
        (is (contains? (ex-data e) :errors))))))

(deftest extra-key-throws-test
  (testing "an extra key throws because Outcome is a closed map"
    (try
      (sut/outcome (assoc valid-outcome :extra-key "nope"))
      (is false "should have thrown")
      (catch clojure.lang.ExceptionInfo e
        (is (contains? (ex-data e) :errors))))))

(deftest report-groups-and-sorts-test
  (testing "report groups by [provider model work-class] with hand-computed numbers"
    (let [rows (sut/report outcomes-fixture)]
      ;; Expected groups (sorted by provider, model, then name work-class):
      ;;   openai / qwen / grunt   — 1 run, 0 pass, rate=0.0,   turns-avg=2.0, cost-total=0.005,  per-pass=nil
      ;;   openai / qwen / review  — 2 runs, 1 pass, rate=0.5,  turns-avg=5.5, cost-total=0.25,   per-pass=0.25
      ;;   venice / deepseek-v4 / grunt   — 2 runs, 2 pass, rate=1.0,  turns-avg=6.5, cost-total=0.05,   per-pass=0.025
      ;;   venice / deepseek-v4 / review  — 1 run,  0 pass, rate=0.0,  turns-avg=3.0, cost-total=0.01,   per-pass=nil
      (is (= 4 (count rows)))
      (let [[r1 r2 r3 r4] rows]
        (testing "row 1: openai/qwen/grunt"
          (is (= "openai" (:provider r1)))
          (is (= "qwen" (:model r1)))
          (is (= :grunt (:work-class r1)))
          (is (= 1 (:runs r1)))
          (is (= 0 (:pass r1)))
          (is (= 0.0 (:pass-rate r1)))
          (is (= 2.0 (:turns-avg r1)))
          (is (= 0.005 (:cost-usd-total r1)))
          (is (nil? (:cost-usd-per-pass r1))))
        (testing "row 2: openai/qwen/review"
          (is (= "openai" (:provider r2)))
          (is (= "qwen" (:model r2)))
          (is (= :review (:work-class r2)))
          (is (= 2 (:runs r2)))
          (is (= 1 (:pass r2)))
          (is (= 0.5 (:pass-rate r2)))
          (is (= 5.5 (:turns-avg r2)))
          (is (= 0.25 (:cost-usd-total r2)))
          (is (= 0.25 (:cost-usd-per-pass r2))))
        (testing "row 3: venice/deepseek-v4/grunt"
          (is (= "venice" (:provider r3)))
          (is (= "deepseek-v4" (:model r3)))
          (is (= :grunt (:work-class r3)))
          (is (= 2 (:runs r3)))
          (is (= 2 (:pass r3)))
          (is (= 1.0 (:pass-rate r3)))
          (is (= 6.5 (:turns-avg r3)))
          (is (= 0.05 (:cost-usd-total r3)))
          (is (= 0.025 (:cost-usd-per-pass r3))))
        (testing "row 4: venice/deepseek-v4/review"
          (is (= "venice" (:provider r4)))
          (is (= "deepseek-v4" (:model r4)))
          (is (= :review (:work-class r4)))
          (is (= 1 (:runs r4)))
          (is (= 0 (:pass r4)))
          (is (= 0.0 (:pass-rate r4)))
          (is (= 3.0 (:turns-avg r4)))
          (is (= 0.01 (:cost-usd-total r4)))
          (is (nil? (:cost-usd-per-pass r4))))))))

(deftest report-empty-test
  (testing "report of [] returns []"
    (is (= [] (sut/report [])))))

(deftest weights-test
  (testing "weights from the fixture: deepseek-v4 has 2 pass / 3 total per pair check"
    (let [rows (sut/report outcomes-fixture)
          w (sut/weights {:floor 1 :scale 10} rows)]
      ;; deepseek-v4: grunt (2/2=1.0) + review (0/1=0.0) => total 2/3 ≈ 0.6667
      ;;   round(* 10 0.6667) = round(6.667) = 7, max(1,7)=7
      (is (= 7 (get w ["venice" "deepseek-v4"])))
      ;; qwen: grunt (0/1=0.0) + review (1/2=0.5) => total 1/3 ≈ 0.3333
      ;;   round(* 10 0.3333) = round(3.333) = 3, max(1,3)=3
      (is (= 3 (get w ["openai" "qwen"]))))))

(deftest weights-floor-test
  (testing "a model with all passes gets weight 10"
    (let [rows [{:provider "a" :model "all-pass" :work-class :grunt :runs 5 :pass 5
                 :pass-rate 1.0 :turns-avg 1.0 :cost-usd-total 0.05 :cost-usd-per-pass 0.01}]
          w (sut/weights {:floor 1 :scale 10} rows)]
      (is (= 10 (get w ["a" "all-pass"])))))
  (testing "a model with no passes gets weight = floor"
    (let [rows [{:provider "a" :model "no-pass" :work-class :grunt :runs 5 :pass 0
                 :pass-rate 0.0 :turns-avg 1.0 :cost-usd-total 0.05 :cost-usd-per-pass nil}]
          w (sut/weights {:floor 5 :scale 10} rows)]
      (is (= 5 (get w ["a" "no-pass"])))))
  (testing "a model with no runs gets weight = floor"
    (let [rows [{:provider "a" :model "no-runs" :work-class :grunt :runs 0 :pass 0
                 :pass-rate 0.0 :turns-avg 0.0 :cost-usd-total 0.0 :cost-usd-per-pass nil}]
          w (sut/weights {:floor 3 :scale 10} rows)]
      (is (= 3 (get w ["a" "no-runs"])))))
  (testing "a rounded intermediate value: 4 pass / 6 runs = 0.6667 → round(6.667)=7"
    (let [rows [{:provider "a" :model "mix" :work-class :grunt :runs 6 :pass 4
                 :pass-rate (/ 4.0 6.0) :turns-avg 1.0 :cost-usd-total 0.05 :cost-usd-per-pass 0.0125}]
          w (sut/weights {:floor 1 :scale 10} rows)]
      (is (= 7 (get w ["a" "mix"]))))))

(deftest outcome-validates-against-malli-schema-test
  (testing "the result of outcome validates against the Outcome schema"
    (is (m/validate sut/Outcome (sut/outcome valid-outcome)))))

(deftest report-rows-validate-against-report-row-schema-test
  (testing "each report row validates against ReportRow schema"
    (doseq [row (sut/report outcomes-fixture)]
      (is (m/validate sut/ReportRow row)
          (str "Row " row " fails ReportRow schema")))))
