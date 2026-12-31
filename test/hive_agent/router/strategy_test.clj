(ns hive-agent.router.strategy-test
  "Tests for hive-agent.router.strategy: pure multimethod choice functions.
   No fixtures, no with-redefs — every test constructs inputs and asserts
   outputs deterministically."
  (:require [clojure.test :refer [deftest is testing are]]
            [hive-agent.router.strategy :as sut]
            [hive-agent.router.pools :as pools]
            [malli.core :as m]))

(def cheap-members
  [{:provider "a" :model "a1" :weight 3}
   {:provider "b" :model "b1" :weight 1}
   {:provider "c" :model "c1" :weight 2}])

(deftest round-robin-cycles-through-members-test
  (testing "round-robin cycles through 3 members over cursors 0..5 and wraps"
    (are [cursor expected] (= expected (sut/choose-member :round-robin cheap-members {:cursor cursor}))
      0 {:provider "a" :model "a1" :weight 3}
      1 {:provider "b" :model "b1" :weight 1}
      2 {:provider "c" :model "c1" :weight 2}
      3 {:provider "a" :model "a1" :weight 3}
      4 {:provider "b" :model "b1" :weight 1}
      5 {:provider "c" :model "c1" :weight 2})))

(deftest round-robin-skips-unhealthy-test
  (testing "round-robin skips an unhealthy member"
    (is (= {:provider "b" :model "b1" :weight 1}
           (sut/choose-member :round-robin cheap-members
                              {:cursor 0 :unhealthy #{["a" "a1"]}})))
    (is (= {:provider "c" :model "c1" :weight 2}
           (sut/choose-member :round-robin cheap-members
                              {:cursor 1 :unhealthy #{["a" "a1"]}})))))

(deftest weighted-returns-deterministically-test
  (testing "weighted with weights 3 and 1 returns first for low rand values"
    (let [two-mems [{:provider "x" :model "x1" :weight 3}
                    {:provider "y" :model "y1" :weight 1}]]
      (is (= {:provider "x" :model "x1" :weight 3}
             (sut/choose-member :weighted two-mems {:rand 0.0}))
          "rand 0.0 picks first")
      (is (= {:provider "x" :model "x1" :weight 3}
             (sut/choose-member :weighted two-mems {:rand 0.5}))
          "rand 0.5 is within first weight of 3 (total=4, pick=2)")
      (is (= {:provider "x" :model "x1" :weight 3}
             (sut/choose-member :weighted two-mems {:rand 0.74}))
          "rand 0.74 -> pick=2.96, still in first member (weight 3)")
      (is (= {:provider "y" :model "y1" :weight 1}
             (sut/choose-member :weighted two-mems {:rand 0.75}))
          "rand 0.75 -> pick=3.0, exactly at second member boundary")
      (is (= {:provider "y" :model "y1" :weight 1}
             (sut/choose-member :weighted two-mems {:rand 0.99}))
          "rand 0.99 picks second"))))

(deftest cheapest-first-picks-lowest-cost-test
  (testing "cheapest-first picks the lowest cost"
    (is (= {:provider "a" :model "a1" :weight 3}
           (sut/choose-member :cheapest-first cheap-members
                              {:cost {["a" "a1"] 1 ["b" "b1"] 5 ["c" "c1"] 3}}))))
  (testing "a member with no cost entry sorts last"
    (is (= {:provider "c" :model "c1" :weight 2}
           (sut/choose-member :cheapest-first cheap-members
                              {:cost {["c" "c1"] 2}}))
        "the only priced member wins over the unpriced ones")
    (is (= {:provider "b" :model "b1" :weight 1}
           (sut/choose-member :cheapest-first cheap-members
                              {:cost {["a" "a1"] 9 ["b" "b1"] 4}}))
        "the unpriced member c is not chosen ahead of a priced one"))
  (testing "weighted survives a rand of 1.0"
    (is (= {:provider "c" :model "c1" :weight 2}
           (sut/choose-member :weighted cheap-members {:rand 1.0}))))
  (testing "ties keep pool order"
    (is (= {:provider "a" :model "a1" :weight 3}
           (sut/choose-member :cheapest-first cheap-members
                              {:cost {["a" "a1"] 1 ["b" "b1"] 1 ["c" "c1"] 1}})))))

(deftest least-loaded-picks-lowest-load-test
  (testing "least-loaded picks the lowest load"
    (is (= {:provider "b" :model "b1" :weight 1}
           (sut/choose-member :least-loaded cheap-members
                              {:load {["a" "a1"] 5 ["b" "b1"] 0 ["c" "c1"] 3}}))))
  (testing "missing load treated as 0"
    (is (= {:provider "a" :model "a1" :weight 3}
           (sut/choose-member :least-loaded cheap-members
                              {:load {["b" "b1"] 10}}))))
  (testing "ties keep pool order"
    (is (= {:provider "a" :model "a1" :weight 3}
           (sut/choose-member :least-loaded cheap-members
                              {:load {["a" "a1"] 1 ["b" "b1"] 1 ["c" "c1"] 1}})))))

(deftest health-aware-returns-first-healthy-test
  (testing "health-aware returns the first healthy member in pool order"
    (is (= {:provider "a" :model "a1" :weight 3}
           (sut/choose-member :health-aware cheap-members {})))
    (is (= {:provider "b" :model "b1" :weight 1}
           (sut/choose-member :health-aware cheap-members
                              {:unhealthy #{["a" "a1"]}})))
    (is (= {:provider "c" :model "c1" :weight 2}
           (sut/choose-member :health-aware cheap-members
                              {:unhealthy #{["a" "a1"] ["b" "b1"]}})))))

(deftest returns-nil-when-all-unhealthy-test
  (testing "every strategy returns nil when all members are unhealthy"
    (let [all-unhealthy (set (for [m cheap-members] [(:provider m) (:model m)]))]
      (is (nil? (sut/choose-member :round-robin cheap-members {:unhealthy all-unhealthy})))
      (is (nil? (sut/choose-member :weighted cheap-members {:unhealthy all-unhealthy})))
      (is (nil? (sut/choose-member :cheapest-first cheap-members {:unhealthy all-unhealthy})))
      (is (nil? (sut/choose-member :least-loaded cheap-members {:unhealthy all-unhealthy})))
      (is (nil? (sut/choose-member :health-aware cheap-members {:unhealthy all-unhealthy}))))))

(deftest returns-nil-when-members-empty-test
  (testing "every strategy returns nil when given empty members"
    (is (nil? (sut/choose-member :round-robin [] {})))
    (is (nil? (sut/choose-member :weighted [] {})))
    (is (nil? (sut/choose-member :cheapest-first [] {})))
    (is (nil? (sut/choose-member :least-loaded [] {})))
    (is (nil? (sut/choose-member :health-aware [] {})))))

(deftest unknown-strategy-throws-ex-info-test
  (testing "an unknown strategy throws ex-info with :strategy in ex-data"
    (try
      (sut/choose-member :bogus cheap-members {})
      (is false "should have thrown")
      (catch clojure.lang.ExceptionInfo e
        (is (= :bogus (:strategy (ex-data e))))
        (is (contains? (ex-data e) :known))))))

(deftest strategies-returns-registered-keywords-test
  (testing "(strategies) equals the sorted vector of known strategies"
    (is (= [:cheapest-first :health-aware :least-loaded :round-robin :weighted]
           (sut/strategies)))))

(deftest choose-member-validates-against-malli-contract-test
  (testing "choose-member returns a valid PoolMember (or nil) per its contract"
    (is (m/validate [:maybe pools/PoolMember]
                    (sut/choose-member :round-robin cheap-members {:cursor 0})))
    (is (m/validate [:maybe pools/PoolMember]
                    (sut/choose-member :cheapest-first [] {})))))

(deftest weighted-default-rand-uses-zero-test
  (testing "weighted with no :rand uses default 0.0, always picks first"
    (is (= {:provider "a" :model "a1" :weight 3}
           (sut/choose-member :weighted cheap-members {})))))
