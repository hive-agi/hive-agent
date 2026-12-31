;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.tools.agent.verbs-test
  "The owned `agent` verbs reach the host's verb registry, through a stub."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.tools.agent.kill :as kill]
            [hive-agent.swarm.tools.agent.verbs :as verbs]
            [hive-agent.swarm.card-claims :as card-claims]))

(defn- stub-registry
  "An in-memory registry with the host seam's contract: one owner per verb."
  []
  (let [reg (atom {})]
    {:reg reg
     :contribute-verb!
     (fn [root verb {:keys [owner] :as spec}]
       (let [existing (get-in @reg [root verb])]
         (if (and existing (not= owner (:owner existing)))
           {:ok? false :reason :verb/owned-by}
           (do (swap! reg assoc-in [root verb] spec) {:ok? true}))))
     :retract-owner!
     (fn [owner]
       (let [pairs (for [[root vs] @reg [v s] vs :when (= owner (:owner s))] [root v])]
         (doseq [[root v] pairs] (swap! reg update root dissoc v))
         (vec pairs)))}))

(deftest contributes-kill-and-kill-batch-under-agent
  (let [{:keys [reg] :as r} (stub-registry)
        out (verbs/contribute!* r)]
    (is (= {:kill {:ok? true} :kill-batch {:ok? true} :broadcast {:ok? true}
            :claim-cards {:ok? true} :owned-sessions {:ok? true}
            :spawn-queue {:ok? true} :spawn-intents {:ok? true}} out))
    (testing "filed under the root and owner core declares"
      (is (= #{:kill :kill-batch :broadcast :claim-cards :owned-sessions :spawn-queue :spawn-intents}
             (set (keys (get @reg "agent")))))
      (is (every? #(= "hive.agent" (:owner %)) (vals (get @reg "agent")))))
    (testing "handlers dispatch to the kill namespace's handlers, resolved per call"
      (with-redefs [kill/handle-kill       (fn [_] :kill)
                    kill/handle-kill-batch (fn [_] :kill-batch)]
        (is (= :kill ((get-in @reg ["agent" :kill :handler]) {})))
        (is (= :kill-batch ((get-in @reg ["agent" :kill-batch :handler]) {})))))
    (testing "the cascade param travels with the verb"
      (is (= "boolean" (get-in @reg ["agent" :kill :params "cascade" :type]))))
    (testing "broadcast advertises its opt-in audience"
      (is (= ["children" "session" "project" "all"]
             (get-in @reg ["agent" :broadcast :params "scope" :enum]))))
    (testing "claim-cards routes to its handler and names both params"
      (with-redefs [card-claims/handle-claim-cards (fn [_] :claim-cards)]
        (is (= :claim-cards ((get-in @reg ["agent" :claim-cards :handler]) {}))))
      (is (= #{"task_ids" "take_from_parent"}
             (set (keys (get-in @reg ["agent" :claim-cards :params]))))))))

(deftest a-refusal-is-reported-not-thrown
  (let [{:keys [reg] :as r} (stub-registry)]
    (swap! reg assoc-in ["agent" :kill] {:owner "hive.rogue"})
    (let [out (verbs/contribute!* r)]
      (is (false? (:ok? (:kill out))))
      (is (true? (:ok? (:kill-batch out)))))))

(deftest a-throwing-registry-is-contained
  (let [out (verbs/contribute!* {:contribute-verb! (fn [& _] (throw (ex-info "boom" {})))})]
    (is (= #{:verb/threw} (set (map :reason (vals out)))))))

(deftest retract-withdraws-only-ours
  (let [{:keys [reg] :as r} (stub-registry)]
    (swap! reg assoc-in ["agent" :spawn] {:owner "other"})
    (verbs/contribute!* r)
    (is (= (count verbs/contributions) (count (verbs/retract!* r))))
    (is (= #{:spawn} (set (keys (get @reg "agent")))))))

(deftest no-seam-on-the-host-contributes-nothing-and-does-not-throw
  (with-redefs [verbs/host-registry (constantly nil)]
    (is (nil? (verbs/contribute!)))
    (is (nil? (verbs/contribute!)) "second call: still nil, logged only once")
    (is (nil? (verbs/retract!)))))

(deftest host-registry-resolves-the-seam-vars-when-present
  (let [reg (verbs/host-registry)]
    (if (find-ns 'hive-mcp.dispatch.verbs)
      (is (= #{:contribute-verb! :retract-owner!} (set (keys reg))))
      (is (or (nil? reg) (map? reg))))))
