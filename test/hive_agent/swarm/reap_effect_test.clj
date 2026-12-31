;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.swarm.reap-effect-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.swarm.reap-effect :as effect]
            [hive-agent.swarm.run-facts :as facts]
            [hive-agent.swarm.kill-tree :as tree]))

(deftest term-grace-kill-only-same-birth-and-once
  (let [run (str (random-uuid))
        birth (java.time.Instant/now)
        calls (atom [])
        polls (atom 0)
        ports {:process-table (fn [] (swap! polls inc)
                                [{:pid 42 :exe "/usr/bin/java" :argv ["-jar" "test.jar"] :cmd "java -jar test.jar"
                                  :started-at (if (< @polls 3) birth (.plusSeconds birth 1))}])
               :signal! (fn [pid start sig] (swap! calls conj [pid start sig]))
               :sleep! (fn [ms] (swap! calls conj [:sleep ms]))}]
    (facts/record-child! run 42 birth)
    (is (= [42] (mapv :pid (effect/reap-run! run ports 7))))
    (is (= [[42 birth :term] [:sleep 7]] @calls))
    (is (nil? (effect/reap-run! run ports 7)))))

(deftest recycled-between-selection-and-term-is-not-signalled
  (let [run (str (random-uuid))
        birth (java.time.Instant/now)
        polls (atom 0)
        signals (atom [])
        ports {:process-table (fn [] (swap! polls inc)
                                [{:pid 44 :started-at (if (= 1 @polls) birth
                                                        (.plusSeconds birth 1))
                                  :exe "/usr/bin/java" :cmd "java -jar foreign.jar"}])
               :signal! (fn [& args] (swap! signals conj args))
               :sleep! (fn [_] nil)}]
    (facts/record-child! run 44 birth)
    (effect/reap-run! run ports 1)
    (is (empty? @signals))))

(deftest surviving-owned-jvm-is-killed
  (let [run (str (random-uuid)) birth (java.time.Instant/now)
        signals (atom [])
        ports {:process-table (fn [] [{:pid 43 :started-at birth :exe "/usr/bin/java" :cmd "java -jar test.jar"}])
               :signal! (fn [pid start sig] (swap! signals conj [pid start sig]))
               :sleep! (fn [_] nil)}]
    (facts/record-child! run 43 birth)
    (effect/reap-run! run ports 1)
    (is (= [[43 birth :term] [43 birth :kill]] @signals))))

(deftest reaping-consumes-agent-association-even-without-a-child
  (let [agent (str (random-uuid)) run (str (random-uuid))
        ports {:process-table (fn [] []) :signal! (fn [& _] (throw (ex-info "unexpected signal" {})))
               :sleep! (fn [_] nil)}]
    (facts/register-run! agent run)
    (is (= run (facts/run-for-agent agent)))
    (effect/reap-run! run ports 1)
    (is (nil? (facts/run-for-agent agent)))))

(deftest an-old-run-cannot-release-a-new-agent-association
  (let [agent (str (random-uuid)) old (str (random-uuid)) new (str (random-uuid))
        ports {:process-table (fn [] []) :signal! (fn [& _] nil) :sleep! (fn [_] nil)}]
    (facts/register-run! agent old)
    (facts/register-run! agent new)
    (effect/reap-run! old ports 1)
    (is (= new (facts/run-for-agent agent)))
    (effect/reap-run! new ports 1)
    (is (nil? (facts/run-for-agent agent)))))

(deftest executable-change-between-signals-is-not-killed
  (let [run (str (random-uuid)) birth (java.time.Instant/now)
        polls (atom 0) signals (atom [])
        ports {:process-table (fn [] (swap! polls inc)
                                [{:pid 45 :started-at birth
                                  :exe (if (< @polls 3) "/usr/bin/java" "/usr/bin/python")
                                  :cmd "java -jar test.jar"}])
               :signal! (fn [pid start sig] (swap! signals conj [pid start sig]))
               :sleep! (fn [_] nil)}]
    (facts/record-child! run 45 birth)
    (effect/reap-run! run ports 1)
    (is (= [[45 birth :term]] @signals))))

(deftest jvm-leaves-precede-lings
  (is (= [{:kind :jvm :pid 4 :owner "child"}
          {:kind :ling :id "child"}
          {:kind :jvm :pid 5 :owner "root"}
          {:kind :ling :id "root"}]
         (tree/kill-plan-with-processes
          [{:slave/id "root"} {:slave/id "child" :slave/parent-id "root"}]
          "root" {"child" #{4} "root" #{5}}))))
