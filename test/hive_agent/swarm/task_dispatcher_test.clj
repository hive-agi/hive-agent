;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.task-dispatcher-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-dsl.result :as r]
            [hive-agent.swarm.task-dispatcher :as td]
            [hive-spi.swarm.dispatch :as port]))

(use-fixtures :each (fn [f] (port/reset-dispatchers!) (try (f) (finally (port/reset-dispatchers!)))))

(deftest register-installs-and-unregister-removes
  (td/register! (constantly true))
  (is (port/registered? :hive-agent-swarm))
  (is (= :hive-agent-swarm (:id (first (port/registered)))))
  (is (= td/priority (:priority (first (port/registered)))))
  (td/unregister!)
  (is (not (port/registered? :hive-agent-swarm))))

(deftest it-advertises-the-swarm-capabilities
  (is (= #{:budget :grant :park :recursive}
         (port/capabilities (td/->dispatcher (constantly true))))))

(deftest health-follows-the-addon-state
  (let [up (atom true)
        d  (td/->dispatcher (fn [] @up))]
    (is (r/ok? (port/health d)))
    (reset! up false)
    (let [h (port/health d)]
      (is (r/err? h))
      (is (= :unavailable (:error/kind h))))))

(deftest agent-opts-pin-the-hive-agent-backend
  (is (= {:cwd "/w" :spawn-mode :hive-agent}
         (td/agent-opts {:cwd "/w" :spawn-mode :headless}))))

(deftest without-the-host-ling-facade-dispatch-is-unavailable-not-a-throw
  (with-redefs [td/host-ling-id 'hive-agent.swarm.task-dispatcher-test/missing-ling-id
                td/host-create-ling-opts 'hive-agent.swarm.task-dispatcher-test/missing-ling-opts]
    (let [res (port/dispatch-task! (td/->dispatcher (constantly true)) {:task-id "t"} {})]
      (is (r/err? res))
      (is (= :unavailable (:error/kind res))))))

(deftest it-resolves-the-host-facade-where-hive-mcp-682-put-it
  ;; hive-mcp #682 (b23190e7) ships task dispatch as
  ;; hive-mcp.scheduler.task-dispatch; the frozen swarm.* name does not exist.
  (is (= 'hive-mcp.scheduler.task-dispatch (symbol (namespace td/host-ling-id))))
  (is (= 'hive-mcp.scheduler.task-dispatch (symbol (namespace td/host-create-ling-opts))))
  (is (= ['ling-id 'create-ling-opts]
         [(symbol (name td/host-ling-id)) (symbol (name td/host-create-ling-opts))])))

(deftest an-invalid-task-is-addressing
  (let [res (port/dispatch-task! (td/->dispatcher (constantly true)) {} {})]
    (is (= :addressing (:error/kind res)))))
