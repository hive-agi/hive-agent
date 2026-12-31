;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.tools.agent.verbs
  "The `agent` verbs hive-agent OWNS, contributed into the host's `agent` verb
   root through hive-mcp.dispatch.verbs (the verb-level contribution seam).
   Core declares them as provided by \"hive.agent\" and keeps no entry, so this
   contribution is what routes `agent kill`, `agent kill-batch`, and `agent broadcast`
   (also through `swarm agent`).

   The registry is reached late (requiring-resolve), so hive-agent keeps no
   compile-time dependency on hive-mcp; every entry point has a starred twin
   taking the registry as a map of fns, which is the seam tests stub:

     {:contribute-verb! (fn [root verb spec]) -> {:ok? bool ...}
      :retract-owner!   (fn [owner])          -> [[root verb] ...]}"
  (:require [taoensso.timbre :as log]
            [hive-agent.swarm.tools.agent.kill :as kill]
            [hive-agent.swarm.tools.agent.broadcast :as broadcast]))

(def owner
  "The addon id the host's provided-by declaration names."
  "hive.agent")

(def root
  "The verb root the host files these verbs under."
  "agent")

(def ^:private kill-params
  {"cascade" {:type "boolean"
              :description "[kill/kill-batch] Also cancel the agent's descendants, leaves first, each reported aborted with killed-by naming the root (default: true). false kills only the named agents."}
   "agent_id" {:type "string"
               :description "Agent ID for status/kill/dispatch/claims"}
   "agent_ids" {:type "array"
                :items {:type "string"}
                :description "Array of agent IDs for kill-batch"}
   "directory" {:type "string"
                :description "Caller's working directory (for cross-project ownership check)"}
   "force_cross_project" {:type "boolean"
                          :description "HIL override: Allow killing agents from different projects (default: false). Required when target agent belongs to different project than caller."}})

(defn- live-handler
  "A handler that resolves the fully qualified `sym` AS IT IS AT CALL TIME.
   A Var captured at mount does not survive an in-place reload: clj-reload
   removes and recreates the handler's namespace, minting new Vars, and the
   host registry keeps the detached one."
  [sym]
  (fn [params] ((requiring-resolve sym) params)))

(def contributions
  "{verb spec} this addon contributes under `root`. Each handler resolves its
   function per call (`live-handler`), so a reload of the kill or broadcast
   namespace reaches dispatch without re-contributing."
  {:kill       {:handler     (live-handler `kill/handle-kill)
                :owner       owner
                :params      kill-params
                :description "terminate an agent (cascades to its descendants by default)"}
   :kill-batch {:handler     (live-handler `kill/handle-kill-batch)
                :owner       owner
                :params      kill-params
                :description "terminate several agents in one call"}
   :broadcast {:handler     (live-handler `broadcast/handle-broadcast)
               :owner       owner
               :params      {"scope" {:type "string"
                                      :enum ["children" "session" "project" "all"]
                                      :description "[broadcast] children (default): only lings parented to this caller; session: same session; project: lings in project_id; all: every registered live ling. Global delivery requires explicit all."}
                             "project_id" {:type "string"
                                           :description "[broadcast scope=project] Project ID whose lings receive the prompt."}}
               :description "send a prompt to the caller's own children by default; returns delivered recipient ids"}
   :claim-cards {:handler     (live-handler 'hive-agent.swarm.card-claims/handle-claim-cards)
                 :owner       owner
                 :params      {"task_ids" {:type "array"
                                           :items {:type "string"}
                                           :maxItems 50
                                           :description "[claim-cards] Kanban card ids to claim for the caller, all or none, at most 50"}
                               "take_from_parent" {:type "boolean"
                                                   :description "[claim-cards] true also takes over a card in todo held by the agent that spawned the caller (default false: refused)"}}
                 :description "claim several kanban cards for the caller, all or none; answers {ok, claimed, refused [{id holder since why}]}, plus restored / not_undone when a refused batch was not undone exactly"}
   :owned-sessions {:handler     (live-handler 'hive-agent.swarm.owned-sessions-effect/handle-owned-sessions)
                    :owner       owner
                    :params      {}
                    :description "read-only: CIDER sessions lings started and still own (owner, port, age-ms, pid, rss-kb, status); a ling's are stopped when its run ends"}
   :spawn-queue {:handler     (live-handler 'hive-agent.swarm.wip-queue/handle-spawn-queue)
                 :owner       owner
                 :params      {"cancel" {:type "string"
                                         :description "[spawn-queue] name of a waiting spawn to take out of the line; only an ancestor of it may"}}
                 :description "the spawns that wait for a place on this host, first to start first; cancel=<name> removes one. Used only when config.edn [:services :agent :swarm :admission] is on"}
   :spawn-intents {:handler     (live-handler 'hive-agent.swarm.spawn-intents/handle-spawn-intents)
                   :owner       owner
                   :params      {"reconcile" {:type "string" :enum ["true" "false"]
                                              :description "[spawn-intents] true also answers the claim/fence report for this host's persisted pre-effect intents. Read-only: never signals, kills or adopts."}}
                   :description "read-only: pre-effect owner intents for sessions a dead JVM asked for; reconcile=true reports what a boot may claim and what stays fenced"}})

(defn- rr [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn host-registry
  "The host's verb registry as a map of fns, or nil when the host carries no
   verb seam (an older hive-mcp)."
  []
  (let [c (rr 'hive-mcp.dispatch.verbs/contribute-verb!)
        r (rr 'hive-mcp.dispatch.verbs/retract-owner!)]
    (when (and c r)
      {:contribute-verb! c :retract-owner! r})))

(defn contribute!*
  "Contribute every verb in `contributions` through REGISTRY. Returns
   {verb result}; a refused verb is logged, never thrown."
  [registry]
  (into {}
        (for [[verb spec] contributions]
          (let [res (try ((:contribute-verb! registry) root verb spec)
                         (catch Throwable t
                           {:ok? false :reason :verb/threw :message (ex-message t)}))]
            (when-not (:ok? res)
              (log/warn "agent verb contribution refused" {:verb verb :result res}))
            [verb res]))))

(defn retract!*
  "Withdraw everything this addon contributed through REGISTRY."
  [registry]
  ((:retract-owner! registry) owner))

(defonce ^:private no-seam-logged? (atom false))

(defn contribute!
  "Contribute the owned `agent` verbs to the host. Returns {verb result}, or
   nil when the host has no verb seam (logged once per JVM, never thrown)."
  []
  (if-let [reg (host-registry)]
    (contribute!* reg)
    (when (compare-and-set! no-seam-logged? false true)
      (log/warn "host has no verb seam (hive-mcp.dispatch.verbs); agent kill is not routed")
      nil)))

(defn retract!
  "Withdraw the owned `agent` verbs from the host. Nil when it has no seam."
  []
  (when-let [reg (host-registry)]
    (retract!* reg)))
