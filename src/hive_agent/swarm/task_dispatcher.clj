;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.task-dispatcher
  "The :hive-agent-swarm ITaskDispatcher: hive-agent's side of the open
   hive-spi.swarm.dispatch port.

   The addon registers it on initialize! and unregisters it on shutdown!, so
   the host's :task-dispatch chain prefers it while the addon is loaded and
   falls back to the open :local-headless dispatcher when it is not. Composition
   runs from hive-agent to hive-spi only; the host's ling facade is reached
   through requiring-resolve, never required."
  (:require [hive-dsl.result :as r]
            [hive-spi.swarm.dispatch :as port]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def dispatcher-id :hive-agent-swarm)

(def priority
  "Registry priority: below the open default's, so this one is preferred."
  10)

(def capabilities-set #{:budget :grant :park :recursive})

(def host-ling-id
  "The host's ling-id fn. hive-mcp #682 moved task dispatch out of the frozen
   hive-mcp.swarm.* prefix into hive-mcp.scheduler.task-dispatch; resolving
   the old swarm.* name always failed, so dispatch fell back every time."
  'hive-mcp.scheduler.task-dispatch/ling-id)

(def host-create-ling-opts
  "The host's create-ling-opts fn (see host-ling-id)."
  'hive-mcp.scheduler.task-dispatch/create-ling-opts)

(defn- resolve-fn
  [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn agent-opts
  "The host spawn opts for TASK/OPTS routed to the :hive-agent backend: the
   host's own opts for the task, with the spawn mode pinned to :hive-agent so
   grants, budgets and park/resume apply."
  [host-opts]
  (assoc host-opts :spawn-mode :hive-agent))

(defn- unavailable
  [message]
  (r/err :dispatch/hive-agent-unavailable
         {:error/kind :unavailable :message message}))

(defrecord HiveAgentDispatcher [healthy?-fn]
  port/ITaskDispatcher
  (dispatch-task! [_ task opts]
    (if-not (port/valid-task? task)
      (port/invalid-task task)
      (let [create!   (resolve-fn 'hive-mcp.agent.ling/create-ling!)
            ling-id   (resolve-fn host-ling-id)
            host-opts (resolve-fn host-create-ling-opts)]
        (if-not (and create! ling-id host-opts)
          (unavailable "host ling facade not loaded")
          (let [id (ling-id (:title task) (System/currentTimeMillis))]
            (try
              (create! id (agent-opts (host-opts task (dissoc opts :prefer-lightweight?))))
              (r/ok {:agent-id id :run-id (:run-id opts)})
              (catch Exception e
                (log/warn "hive-agent dispatch refused" (:task-id task) (ex-message e))
                (r/err :dag/spawn-failed
                       {:error/kind :addressing
                        :message    (ex-message e)
                        :agent-id   id}))))))))
  (capabilities [_] capabilities-set)

  port/IDispatcherHealth
  (health [_]
    (if (healthy?-fn)
      (r/ok {:backend :hive-agent})
      (unavailable "hive-agent addon is not initialized"))))

(defn ->dispatcher
  "A HiveAgentDispatcher whose health is HEALTHY?-FN (a no-arg fn)."
  [healthy?-fn]
  (->HiveAgentDispatcher healthy?-fn))

(defn register!
  "Register the dispatcher with the open registry. Idempotent. Answers the id."
  [healthy?-fn]
  (port/register-dispatcher! dispatcher-id (->dispatcher healthy?-fn) priority))

(defn unregister!
  "Remove the dispatcher from the open registry. Idempotent. Answers the id."
  []
  (port/unregister-dispatcher! dispatcher-id))

(m/=> agent-opts [:=> [:cat :map] :map])
(m/=> ->dispatcher [:=> [:cat ifn?] :any])
(m/=> register! [:=> [:cat ifn?] :keyword])
(m/=> unregister! [:=> [:cat] :keyword])
