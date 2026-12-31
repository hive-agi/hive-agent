;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.arm
  "The arm hint a spawn response carries: whoever spawns lings is told how to
   listen for them through sixth-sense.

   Measured 2026-10-03: coordinators spawned lings and never ran `ss tune`, so
   their first `ss drain` heard every swarm on the host (236K chars), or they
   never drained at all and idle-waited. The runbook says tune once with the spawn's `parent`, then
   drain between planning steps. This puts that line where the spawner will
   read it.

   Pure (L1) but for `spawn-block`. Two boundaries use it:
     - `hive-agent.swarm.mcp-tool/handle-dispatch` assoc'es `arm` onto the
       ling-wave dispatch response under :sixth-sense;
     - `spawn-block` is registered as the host's `:block/sixth-sense` response
       block (hive-mcp.channel.blocks), so core `agent spawn` / `batch-spawn`
       responses carry it while hive-mcp core stays sixth-sense-free."
  (:require [clojure.string :as str]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.sixth-sense.time-limits :as time-limits]
            [hive-agent.loop.run-bounds :as run-bounds]))

(def ^:const coordinator-prefix
  "Prefix every coordinator-lane caller id carries."
  "coordinator")

(defn caller-id
  "The caller id as a trimmed non-blank string, or nil. A coordinator lane
   counts only when it names a SESSION (`coordinator:<session>`, optionally
   `-<project>`). A lane spelled without one (`coordinator`,
   `coordinator-hive`) names every coordinator window, so a tune scoped to it
   would not be the caller's own. hive-mcp's `effective-parent` uses the same
   rule to attribute a spawn."
  [id]
  (let [s (some-> id str str/trim)]
    (when-not (str/blank? s)
      (if (str/starts-with? s coordinator-prefix)
        (when (re-find #"^coordinator:[^-\s]+" s) s)
        s))))

(defn hint
  "The one-line instruction for spawner ID (an already-known caller id)."
  [id]
  (str "run swarm ss tune parent=" id
       ", then between planning steps ss drain parent=" id " limit=20"))

(defn arm
  "Caller id -> {:hint str :parent id}, or nil when the caller is unknown
   (nil, blank, or a coordinator lane with no session)."
  [id]
  (when-let [parent (caller-id id)]
    {:hint (hint parent) :parent parent}))

(def spawn-tools
  "Tools whose spawn verbs earn the block."
  #{"agent" "swarm"})

(defn spawn-call?
  "True when the request ctx `{:tool-name :cues}` is a spawn or batch-spawn.
   The host passes only the call's task cues (hive-mcp.channel.task-signal),
   and those carry the :command words. `batch-spawn` also splits to `spawn`."
  [{:keys [tool-name cues]}]
  (boolean (and (contains? spawn-tools (some-> tool-name str))
                (some #{"spawn" "batch-spawn"} cues))))

(defn spawn-block
  "`:block/sixth-sense` emitter: for a spawn call by a known caller, the arm
   map, printed, with :minutes-left {agent-id minutes} of what it just started,
   and :held-grant {agent-id grant} of those that are limited: a ling that resumes
   a run may hold less than the grant its spawn named. nil otherwise, so no block
   renders. Boundary: reads the live leases and the host's registry."
  [{:keys [caller-id] :as ctx}]
  (when (spawn-call? ctx)
    (when-let [armed (arm caller-id)]
      (let [minutes (time-limits/just-spawned (ledger/entries) caller-id (System/currentTimeMillis))
            grants  (into {} (keep (fn [id] (when-let [held (run-bounds/limits id)] [id held])))
                          (keys minutes))]
        (pr-str (cond-> armed
                  minutes      (assoc :minutes-left minutes)
                  (seq grants) (assoc :held-grant grants)))))))
