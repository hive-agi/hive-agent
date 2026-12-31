;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.tools.agent.dag (hive-mcp).

(ns hive-agent.swarm.tools.agent.dag
  "DAG scheduler subcommand handlers (start, stop, status)."
  (:require [hive-agent.swarm.response :refer [mcp-error mcp-json]]
            [clojure.string :as str]
            [hive-spi.swarm.ports.events :as events-port]))

(defn- refusal-message
  "The operator-facing text for a DAG start the scheduler did not perform.
   The IDagWaveScheduler port never throws: a refused or unserved start
   comes back as a map carrying :reason."
  [{:keys [reason error]}]
  (or error
      (case reason
        :no-scheduler "no DAG scheduler is installed in this host"
        :already-active "a DAG plan is already active"
        (name reason))))

(defn- task-id-list
  "task_ids as a vector of non-blank strings: a JSON array, or one string of
   comma/space separated ids. nil when absent or empty."
  [task_ids]
  (let [ids (if (string? task_ids) (str/split task_ids #"[,\s]+") task_ids)]
    (not-empty (into [] (comp (map str) (map str/trim) (remove str/blank?)) ids))))

(defn- truthy? [x]
  (or (true? x) (= "true" x)))

(defn- rules-text
  "The `rules` param as one string: a string as given, an array joined one
   rule per line. nil when absent or blank."
  [rules]
  (let [s (if (sequential? rules)
            (str/join "\n" (keep #(some-> % str str/trim not-empty) rules))
            (some-> rules str str/trim))]
    (not-empty s)))

(defn start-opts
  "Scheduler opts for a dag start. The run is bounded to explicit task_ids,
   else to the plan's own cards (`:require-plan-scope?`, so a plan with no
   linked cards is refused); only board_wide=true opens the whole board.
   `rules` (a string, or an array of lines) is carried as :rules, which the
   scheduler puts at the head of every dispatched ling's brief: a card's
   brief is otherwise only its title and description, so plan-wide rules
   (own worktree, capped test heap, never edit main checkouts) never reached
   the lings."
  [{:keys [cwd max_slots presets project_id task_ids board_wide parent _caller_id rules]}]
  (let [ids (task-id-list task_ids)
        parent (some #(when-not (str/blank? (str %)) (str %)) [parent _caller_id])
        rules (rules-text rules)]
    (cond-> {:cwd cwd}
      parent              (assoc :parent parent)
      max_slots           (assoc :max-slots (if (string? max_slots)
                                              (parse-long max_slots)
                                              max_slots))
      presets             (assoc :presets (if (string? presets)
                                            [presets]
                                            (vec presets)))
      project_id          (assoc :project-id project_id)
      ids                 (assoc :task-ids ids)
      rules               (assoc :rules rules)
      (truthy? board_wide) (assoc :board-wide? true)
      (not (truthy? board_wide)) (assoc :require-plan-scope? true))))

(defn- host-honours?
  "False only when the host scheduler is reachable and does not declare CAP
   in its capabilities, i.e. would silently ignore the opt CAP stands for.
   Off-host (scheduler ns absent) the port answers for itself."
  [cap]
  (if-let [caps (try (some-> (requiring-resolve 'hive-mcp.scheduler.dag-waves/capabilities) deref)
                     (catch Throwable _scheduler-not-on-this-host nil))]
    (contains? caps cap)
    true))

(defn- host-honours-plan-scope?
  "False only when the host scheduler would ignore :require-plan-scope? and
   drain the board."
  []
  (host-honours? :plan-scope))

(defn- host-honours-rules?
  "False only when the host scheduler would drop :rules from the briefs."
  []
  (host-honours? :rules))

(defn- no-scheduler?
  "True when no events port is installed, so the Noop answers every start
   with :no-scheduler. Checked before the params are validated: otherwise
   the caller fixes plan_id and cwd for a start that can never run
."
  []
  (identical? events-port/noop (events-port/get-events)))

(def ^:private no-rules-hint
  (str "Each dispatched ling gets only its card (title, description, id). "
       "Pass rules=\"...\" (or an array of lines) to put plan-wide rules "
       "(own worktree, capped test heap, never edit main checkouts) at the head "
       "of every brief."))

(defn- start-refusal
  "The error message for a start that must not reach the scheduler, or nil.
   Checks run in order: the missing scheduler first, then the params, then
   what the host scheduler would ignore."
  [{:keys [plan_id cwd]} opts]
  (cond
    (no-scheduler?)
    (str "Failed to start DAG: " (refusal-message {:reason :no-scheduler})
         ". Nothing to validate: the host installs one when hive-mcp's events "
         "adapter is mounted (hive-mcp.swarm.adapters.events/install!).")

    (str/blank? plan_id) "plan_id is required for dag start"
    (str/blank? cwd) "cwd is required for dag start"

    (and (:require-plan-scope? opts) (not (:task-ids opts)) (not (host-honours-plan-scope?)))
    (str "Failed to start DAG: the host scheduler cannot scope a run to plan "
         plan_id "; pass task_ids (the plan's card ids), or board_wide=true")

    (and (:rules opts) (not (host-honours-rules?)))
    (str "Failed to start DAG: the host scheduler would not carry rules into "
         "the lings' briefs (it predates :rules); nothing was started. Put the "
         "rules in each card's description, or update hive-mcp.")))

(defn handle-dag-start
  "Start the DAG scheduler for a plan. A start the host refuses or cannot
   serve is reported as an MCP error, as the host's exception used to be.
   `rules` is refused, not dropped, on a host scheduler that would not put it
   in the briefs; a start without rules says how to add them."
  [{:keys [plan_id] :as params}]
  (let [opts (start-opts params)]
    (if-let [refusal (start-refusal params opts)]
      (mcp-error refusal)
      (let [result (events-port/start-dag! (events-port/get-events) plan_id opts)]
        (if (:reason result)
          (mcp-error (str "Failed to start DAG: " (refusal-message result)))
          (mcp-json (cond-> result
                      (not (:rules opts)) (assoc :brief-hint no-rules-hint))))))))

(defn handle-dag-stop
  "Stop the DAG scheduler and report its stop summary. A stop the host
   failed to perform is reported as an MCP error."
  [_params]
  (let [result (events-port/stop-dag! (events-port/get-events))]
    (if-let [error (:error result)]
      (mcp-error (str "Failed to stop DAG: " error))
      (mcp-json result))))

(defn handle-dag-status
  "Get current DAG scheduler status."
  [_params]
  (mcp-json (events-port/dag-status (events-port/get-events))))
