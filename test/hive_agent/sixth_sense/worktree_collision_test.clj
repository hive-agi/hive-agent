(ns hive-agent.sixth-sense.worktree-collision-test
  "S8 worktree collision against stub ports: scripted worktrees, lings and
   cider sessions; a recording sink; tests drive `tick!`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.detail :as detail]
            [hive-agent.sixth-sense.git-progress :as gp]
            [hive-agent.sixth-sense.host-pressure :as pressure]
            [hive-agent.sixth-sense.worktree-collision :as wc]
            [hive-agent.swarm.spawn-gate :as spawn-gate]))

(def swr "/home/alice/PP/hive-wt/swr-1114-java-invocation")

(def wt-swr #:worktree{:repo "/r/hive-carto" :path swr :branch "feat/swr-1114" :head "aaa"
                       :owner "coordinator:72216f39"})
(def wt-own #:worktree{:repo "/r/hive-carto" :path "/wt/own" :branch "feat/own" :head "bbb"})
(def wt-main #:worktree{:repo "/r/hive-carto" :path "/r/hive-carto" :branch "staging" :main? true})

(def lings
  [{:agent "cc-pccr-r1" :parent "coordinator:6fe2d4c2" :cwd (str swr "/src")}
   {:agent "swr-ling" :parent "coordinator:72216f39" :cwd swr}
   {:agent "own-a" :parent "coordinator:6fe2d4c2" :cwd "/wt/own"}
   {:agent "old" :parent "coordinator:1" :cwd "/wt/own" :status :terminated}])

(deftest the-real-case-collides
  (let [cs (wc/collisions (wc/units [wt-swr wt-own wt-main] lings []))]
    (is (= 1 (count cs)) "own-a is alone (the terminated ling is gone), the main checkout is never a unit")
    (is (= swr (:path (first cs))))
    (is (= #{["cc-pccr-r1" "coordinator:6fe2d4c2"]
             ["coordinator:72216f39" "swr-ling"]}
           (set (:owners (first cs)))))))

(deftest a-coordinator-and-its-own-lings-never-collide
  (is (empty? (wc/collisions (wc/units [wt-own]
                                       [{:agent "a" :parent "coordinator:x" :cwd "/wt/own"}
                                        {:agent "b" :parent "coordinator:x" :cwd "/wt/own/x"}]
                                       [{:name "s" :agent-id "coordinator:x" :project-dir "/wt/own"}]))))
  (testing "the hive-git default owner names nobody"
    (is (empty? (wc/collisions (wc/units [(assoc wt-own :worktree/owner "hive-git")]
                                         [{:agent "a" :parent "coordinator:x" :cwd "/wt/own"}] []))))))

(deftest a-foreign-cider-session-collides
  (let [cs (wc/collisions (wc/units [wt-own]
                                    [{:agent "a" :parent "coordinator:x" :cwd "/wt/own"}]
                                    [{:name "hc8" :agent-id "coordinator:y" :project-dir "/wt/own"}]))]
    (is (= 1 (count cs)))
    (is (some #(= :cider (:kind %)) (:occupants (first cs))))))

(deftest the-record-owner-is-an-occupant
  (is (= 1 (count (wc/collisions (wc/units [wt-swr]
                                           [{:agent "cc-pccr-r1" :parent "coordinator:6fe2d4c2" :cwd swr}]
                                           []))))
      "72216f39's record against 6fe2d4c2's ling"))

(defn- lister [wts] (reify gp/IWorktreeLister (list-worktrees [_ _] wts)))
(defn- cider [ss] (reify wc/ICiderSessions (sessions [_] ss)))

(deftest tick-shouts-each-collision-once
  (let [sunk (atom [])
        src  (wc/collision-source {:lister (lister [wt-swr wt-own]) :lings-fn (constantly lings)
                                   :cider (cider []) :interval-ms 0 :clock (constantly 42)})]
    (collect/attach! src #(swap! sunk conj %))
    (let [[s] (wc/tick! src)]
      (is (= :worktree-collision (:event-type s)))
      (is (str/includes? (:message s) "swr-1114-java-invocation"))
      (is (= :sense/worktree-collision (classes/classify (classes/registry) s)))
      (is (= swr (get-in (detail/project (detail/fields) s) [:worktree-collision :path]))))
    (is (empty? (wc/tick! src)) "an unchanged collision is not told again")
    (is (= 1 (count @sunk)))
    (collect/detach! src)))

(deftest the-resume-check-refuses-a-foreign-worktree
  (let [ports {:worktree-of (fn [dir] (when (str/starts-with? dir swr) wt-swr))
               :lings lings :cider (cider [])}]
    (testing "6fe2d4c2 resuming cc-pccr-r1 into 72216f39's worktree"
      (let [r (wc/check-resume {:cwd swr :agent "coordinator:6fe2d4c2" :ling "cc-pccr-r1"} ports)]
        (is (string? r))
        (is (str/includes? r "swr-ling of coordinator:72216f39"))))
    (testing "the owner resuming its own ling there"
      (is (nil? (wc/check-resume {:cwd swr :agent "coordinator:72216f39" :ling "swr-ling"}
                                 (assoc ports :lings (remove #(= "cc-pccr-r1" (:agent %)) lings))))))
    (testing "steal_claim after a hand-over, and a cwd that is no worktree"
      (is (nil? (wc/check-resume {:cwd swr :agent "coordinator:6fe2d4c2" :steal? true} ports)))
      (is (nil? (wc/check-resume {:cwd "/tmp" :agent "coordinator:6fe2d4c2"} ports))))))

(deftest the-spawn-gate-asks-only-for-a-resume-into-a-cwd
  (is (= {:cwd "/wt" :agent "coordinator:a" :parent nil :ling "l" :steal? false}
         (spawn-gate/resume-request :spawn {:resume {:run_id "r"} :cwd "/wt" :name "l"
                                            :_caller_id "coordinator:a"})))
  (is (nil? (spawn-gate/resume-request :spawn {:cwd "/wt"})))
  (is (nil? (spawn-gate/resume-request :spawn {:resume {:run_id "r"}})))
  (with-redefs [pressure/current (constantly {:state :ok :mem-available-gb 20.0})]
    (binding [spawn-gate/*check-resume* (fn [req] (str "refused " (:cwd req)))]
      (is (= "refused /wt" (spawn-gate/gate :spawn {:resume {:run_id "r"} :cwd "/wt" :type "ling" :parent "coordinator:a"})))
      (is (nil? (spawn-gate/gate :spawn {:cwd "/wt" :type "ling" :parent "coordinator:a"}))))))

(deftest the-duplicate-gate-class-is-built-in
  (is (= :sense/duplicate-gate (classes/classify (classes/registry) {:event-type :duplicate-gate :agent-id "c"}))))
