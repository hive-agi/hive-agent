;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wave-effort-test
  "A ling-wave's reasoning effort reaches every member's spawn ctx: the
   wave-level level is the default, a member's own wins, an unknown level is
   refused before any member spawns, and no level leaves the ctx unchanged.
   Driven through `handle-dispatch` over a recording IHeadlessBackend port."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.swarm.mcp-tool :as mt]
            [hive-agent.swarm.wave-params :as wp]
            [hive-spi.addon.headless :as headless]))

(defn- recording-backend
  "IHeadlessBackend that records every spawn ctx into SPAWNED."
  [spawned]
  (reify headless/IHeadlessBackend
    (headless-spawn! [_ ctx _opts] (swap! spawned conj ctx) {:spawned true :id (:id ctx)})
    (headless-dispatch! [_ _ctx _task-opts] {:dispatched true})))

(defn- dispatch
  "Run `handle-dispatch` with PARAMS over a fresh recording wave;
   [response spawned-ctxs]."
  [params]
  (let [spawned (atom [])
        wave    (lw/->ling-wave (recording-backend spawned))]
    (try
      (mt/set-wave! wave)
      [(mt/handle-dispatch params) @spawned]
      (finally
        (mt/set-wave! nil)
        (lw/dispose! wave)))))

(deftest wave-effort-defaults-and-a-member-effort-wins
  (let [[resp spawned] (dispatch {:task "job" :strategy "replicate" :effort "high"
                                  :providers [{"provider" "venice"}
                                              {"provider" "venice" "effort" "low"}]})]
    (is (not (:isError resp)) (:text resp))
    (is (= [:high :low] (mapv :effort spawned)))))

(deftest no-effort-leaves-the-member-ctx-unchanged
  (let [[resp spawned] (dispatch {:task "job" :providers [{"provider" "venice"}]})]
    (is (not (:isError resp)))
    (is (= 1 (count spawned)))
    (is (not (contains? (first spawned) :effort)))))

(deftest an-unknown-effort-spawns-no-member
  (doseq [params [{:task "job" :effort "extreme" :providers [{"provider" "venice"}]}
                  {:task "job" :providers [{"provider" "venice"}
                                           {"provider" "venice" "effort" "extreme"}]}]]
    (let [[resp spawned] (dispatch params)]
      (is (:isError resp) (pr-str params))
      (is (re-find #"reasoning/invalid-effort|effort" (str (:text resp))))
      (is (empty? spawned) "refused before any member is spawned"))))

(deftest the-wave-spec-refuses-an-unknown-level-by-error-key
  (let [e (try (wp/wave-spec-from-params {:task "t" :effort :extreme
                                          :providers [{"provider" "venice"}]})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :reasoning/invalid-effort (:error (ex-data e))))
    (is (= "effort" (:param (ex-data e))))))

(deftest the-tool-schema-reads-the-canonical-level-set
  (let [props    (get-in mt/tool-def [:inputSchema :properties])
        expected (mapv name reasoning/effort-order)]
    (is (= expected (get-in props ["effort" :enum])))
    (is (= expected (get-in props ["providers" :items :properties "effort" :enum])))))
