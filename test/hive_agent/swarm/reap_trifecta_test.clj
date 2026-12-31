;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.reap-trifecta-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.swarm.reap :as reap]))

(defn plan [{:keys [facts rows]}] (reap/plan facts rows))

(def cases
  {:descendant {:facts {:child-pids [11] :started-at {11 :shell}}
                :rows [{:pid 11 :ppid 1 :started-at :shell :exe "/bin/sh" :cmd "sh"}
                       {:pid 12 :ppid 11 :started-at :jvm :exe "/usr/bin/java" :argv ["-jar" "test.jar"] :cmd "/usr/bin/java -jar test.jar"}]}
   :in-process-sibling {:facts {:child-pids [30] :started-at {30 :owned}}
                        :rows [{:pid 12 :ppid 10 :started-at :other :exe "/usr/bin/java" :cmd "java -jar sibling.jar"}
                               {:pid 30 :ppid 10 :started-at :owned :exe "/usr/bin/java" :cmd "java -jar owned.jar"}]}
   :shared-checkout {:facts {:worktree "/home/shared" :worktree-owned? true}
                     :rows [{:pid 22 :cwd "/home/shared" :started-at :other :exe "/usr/bin/java" :cmd "java -jar user-repl.jar"}]}
   :deleted-worktree {:facts {:worktree "/tmp/ling" :worktree-owned? true}
                      :rows [{:pid 22 :cwd "/tmp/ling (deleted)" :started-at :other :exe "/usr/bin/java" :cmd "java -jar test.jar"}]}
   :recorded {:facts {:child-pids [30] :session-pids [31]
                      :started-at {30 :owned-a 31 :owned-b}}
              :rows [{:pid 30 :started-at :owned-a :exe "/usr/bin/java" :cmd "java -jar test.jar"}
                     {:pid 31 :started-at :owned-b :exe "/usr/bin/java" :cmd "java -jar cider.jar"}
                     {:pid 32 :started-at :foreign :exe "/usr/bin/java" :cmd "java -jar foreign.jar"}]}
   :recycled {:facts {:child-pids [30] :started-at {30 :old}}
              :rows [{:pid 30 :started-at :new :exe "/usr/bin/java" :cmd "java -jar foreign.jar"}]}
   :spoofed-command {:facts {:child-pids [40] :started-at {40 :owned}}
                     :rows [{:pid 40 :started-at :owned :exe "/usr/bin/python" :argv ["java" "-jar" "test.jar"] :cmd "java -jar test.jar"}]}
   :unrelated {:facts {:child-pids [50] :started-at {50 :owned}}
               :rows [{:pid 50 :started-at :owned :exe "/usr/bin/python" :cmd "python test.py"}
                      {:pid 51 :started-at :other :exe "/usr/bin/java" :cmd "java -jar other.jar"}]}})

(defn- reap-all [{:keys [rows]}] (mapv (fn [{:keys [pid]}] {:pid pid :signal :term :reason :recorded-child}) (filter reap/jvm? rows)))
(defn- no-descendants [{:keys [facts rows]}]
  (reap/plan (dissoc facts :child-pids) rows))
(defn- no-deleted [{:keys [facts rows]}]
  (reap/plan (dissoc facts :started-at) rows))

(deftrifecta reap-plan
  hive-agent.swarm.reap-trifecta-test/plan
  {:golden-path "test/golden/swarm/reap-plan.edn"
   :cases cases
   :gen (gen/let [pid (gen/choose 100 100000)]
          {:facts {:child-pids [pid] :started-at {pid :owned}}
           :rows [{:pid pid :started-at :owned :ppid 1 :exe "/usr/bin/java" :cmd "java -jar owned.jar"}
                  {:pid (inc pid) :started-at :foreign :ppid 1 :exe "/usr/bin/java" :cmd "java -jar unrelated.jar"}]})
   :pred (fn [out] (and (vector? out) (every? #(= :term (:signal %)) out)))
   :num-tests 100
   :mutations [["reap all" reap-all]
               ["ignore recorded child descent" no-descendants]
               ["ignore birth identity" no-deleted]]})

(defspec never-reap-an-untraceable-jvm 200
  (prop/for-all [pid (gen/choose 100 100000)]
    (let [rows [{:pid pid :ppid 10 :started-at :sibling :cwd "/home/shared" :exe "/usr/bin/java" :cmd "java -jar sibling.jar"}
                {:pid (inc pid) :ppid 10 :started-at :owned
                 :cwd "/home/shared" :exe "/usr/bin/java" :cmd "java -jar owned.jar"}]]
      (and (= [] (reap/plan {:ling-pid 10 :host-pid 10 :in-process? true
                             :worktree "/home/shared" :main-checkouts ["/home/shared"]} rows))
           (= [(inc pid)] (mapv :pid (reap/plan {:child-pids [(inc pid)]
                                                :started-at {(inc pid) :owned}} rows)))))))

(deftest boundaries
  (is (= [12] (mapv :pid (plan (:descendant cases)))))
  (is (= [] (plan (:deleted-worktree cases))))
  (is (= [30 31] (mapv :pid (plan (:recorded cases)))))
  (is (= [30] (mapv :pid (plan (:in-process-sibling cases)))))
  (is (= [] (plan (:recycled cases))))
  (is (= [] (plan (:shared-checkout cases))))
  (is (= [] (plan (:spoofed-command cases))))
  (is (= [] (plan (:unrelated cases)))))

(deftest executable-not-command-line-identifies-jvm
  (is (true? (reap/jvm? {:exe "/opt/jdk/bin/java17"})))
  (is (false? (reap/jvm? {:exe "/usr/bin/python" :cmd "python java -jar test.jar"})))
  (is (false? (reap/jvm? {:exe "/usr/bin/javac"})))
  (is (false? (reap/jvm? {:exe "/usr/bin/java17x"})))
  (is (false? (reap/jvm? {:cmd "java -jar test.jar"}))))
