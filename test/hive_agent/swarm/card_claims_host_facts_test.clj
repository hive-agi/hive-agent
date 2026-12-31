;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.card-claims-host-facts-test
  "The facts about hive-mcp's claim rules that hive-agent.swarm.card-claims is
   built on, read from its pure functions. Its kanban events are not covered:
   hive-mcp.tools.kanban.events does not load on this repo's :test classpath
   (netty-all 4.1.42 shadows the netty that aleph needs)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.kanban.claim :as claim]))

(def ^:private held {:owner "boss" :since "t0"})

(deftest lineage-is-judged-before-steal
  (testing "so neither a claim nor a steal by the holder's child takes the card"
    (doseq [steal? [false true]]
      (is (= :keep (claim/decide {:claim held :owner "lead-1" :steal? steal?
                                  :same-lineage? true :holder-live? true})))))
  (is (= {:claim held} (claim/apply-claim {:claim held} nil :keep "lead-1" "now"))
      "the parent stays the holder"))

(deftest a-child-of-the-holder-and-a-ling-spawned-for-the-card-are-its-lineage
  (let [slaves {"lead-1" {:slave/parent "boss"} "helper" {:slave/kanban-task-id "a"}}]
    (is (true? (claim/same-lineage? "lead-1" "boss" "a" slaves)))
    (is (true? (claim/same-lineage? "helper" "boss" "a" slaves)))
    (is (false? (claim/same-lineage? "helper" "boss" "b" slaves)))))

(deftest only-a-move-to-todo-or-done-clears-a-claim
  (doseq [status ["todo" "done"]]
    (is (= {} (claim/apply-claim {:claim held} status nil nil "now"))))
  (doseq [status ["doing" "review" nil]]
    (is (= {:claim held} (claim/apply-claim {:claim held} status :skip nil "now"))))
  (is (= :skip (claim/decide {:claim held :owner nil})) "a claim for nobody is no release"))
