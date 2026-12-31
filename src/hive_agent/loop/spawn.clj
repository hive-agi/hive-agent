;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.spawn
  "Pure L1 helpers for headless spawn config + outcome classification.

   Stratified design: this namespace is calculations only —
   no I/O, no atoms, no logging, no nREPL/agentic effects. The
   headless adapter (L2 effectful shell) composes these helpers
   inside its `headless-spawn!` orchestration.

   See hive-agent.loop.headless-adapter for the L2 caller."
  (:require [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.llm.reasoning :as reasoning]))

(defn resolve-kg-compress
  "The spawn's explicit :kg-compress? choice: ctx > opts, nil when neither
   names one (a nil value counts as absent).

   There is no default here on purpose. An absent flag lets the legacy loop's
   hive-agent.loop.init/resolve-context-strategy fall through to config
   (:context-strategy \"raw\", :kg-compress false since 2026-09-14), which is
   the documented default. A `true` default here forced every spawn's config
   to say :kg, and genome readers labelled bb-loop runs (which never read the
   flag) as context-strategy \"kg\". Pure."
  [ctx opts]
  (cond
    (some? (:kg-compress? ctx))  (:kg-compress? ctx)
    (some? (:kg-compress? opts)) (:kg-compress? opts)
    :else                        nil))

(defn liveness-age-ms
  "Elapsed milliseconds since the last loop progress timestamp, or nil when
   the backend has not yet supplied one. Never reports a negative age if the
   clock moves backwards. Pure: the adapter supplies the clock instant."
  [now last-progress-at]
  (when (and (number? now) (number? last-progress-at))
    (max 0 (- now last-progress-at))))

(defn ling-scope
  "Who a ling answers to: {:parent-id :project-id}, read from the spawn ctx
   first (:parent-id, :parent, :slave/parent; :project-id) and then the
   spawn/dispatch opts, nil values dropped. Every shout the ling makes
   carries it, so the coordinator can route the shout without a slave
   lookup. Pure."
  [ctx opts]
  (let [parent  (some (fn [[m k]] (let [v (get m k)]
                                     (if (map? v) (:slave/id v) v)))
                      [[ctx :parent-id] [ctx :parent] [ctx :slave/parent]
                       [opts :parent-id] [opts :parent]])
        project (or (:project-id ctx) (:project-id opts))]
    (cond-> {}
      (some? parent)  (assoc :parent-id (str parent))
      (some? project) (assoc :project-id project))))

(defn task-ids
  "Which task a ling serves: {:task-id :kanban-task-id}, read from the spawn/
   dispatch opts first and then the spawn ctx, nil values dropped. A kanban
   task with no task id of its own is the task id. Pure."
  [ctx opts]
  (let [pick    (fn [k] (or (get opts k) (get ctx k)))
        kanban  (pick :kanban-task-id)
        task-id (or (pick :task-id) kanban)]
    (cond-> {}
      (some? task-id) (assoc :task-id task-id)
      (some? kanban)  (assoc :kanban-task-id kanban))))

(defn spawn-effort
  "The reasoning-effort level a spawn runs at, canonical, or nil: the spawn's
   own (ctx then opts), else the operator's default ling effort (passed by
   the adapter as :default-effort, from [:agent-defaults :ling :effort], so
   this namespace stays pure). An unknown level throws
   :reasoning/invalid-effort. Nil everywhere leaves the key out of the config
   and the request to the provider default ([:services :agent :reasoning
   <wire>]). Pure."
  [ctx opts]
  (let [e (or (:effort ctx) (:effort opts) (:default-effort opts))]
    (when (some? e) (reasoning/canonical-effort e))))

(defn spawn-task-id
  "The task id a spawn that carries a task serves, or nil for a spawn without
   one. It is the :task-id the spawn was given (opts, then ctx), else one
   minted in the host's own dispatch shape, task-<NOW>-<first 8 of LING-ID>,
   so the run a spawn starts can be collected by id like a dispatched one.
   A kanban id never stands in for it: every spawn for a card gets its own
   id, so a result an earlier attempt left under the card's id is not read
   as this attempt's. Pure: the caller supplies the clock."
  [ling-id ctx opts now]
  (when (:task opts)
    (or (:task-id opts)
        (:task-id ctx)
        (let [id (str ling-id)]
          (str "task-" now "-" (subs id 0 (min 8 (count id))))))))

(defn- effective-preset
  "The preset text a spawn sends: the opts' :system-prompt and :preset-content
   joined by a rule when both are set, else whichever is. Pure."
  [opts]
  (let [sys-prompt (:system-prompt opts)
        preset     (:preset-content opts)]
    (cond
      (and sys-prompt (seq preset)) (str sys-prompt "\n\n---\n\n" preset)
      sys-prompt sys-prompt
      :else preset)))

(defn- ctx-flag
  "K from CTX when CTX sets it to a non-nil value, else from OPTS. Pure."
  [ctx opts k]
  (if (some? (get ctx k)) (get ctx k) (get opts k)))

(defn- ctx-key
  "K from CTX when CTX holds the key at all (an explicit nil or false wins),
   else from OPTS. Pure."
  [ctx opts k]
  (if (contains? ctx k) (get ctx k) (get opts k)))

(defn build-spawn-config
  "Build the agentic-loop config map from spawn ctx + opts.

   Pure: no env access, no resolution side effects. The caller is
   responsible for resolving default-fallback-models (config/env
   lookup) and passing it in.

   :turn-budget (the lease spec, hive-agent.loop.budget) comes from the
   member ctx first (a wave member carries its own), then the dispatch opts.
   :token-budget follows the same precedence so cheap worker context bounds
   survive the headless adapter projection, and so does :time-budget-ms, the
   run's own wall-clock budget (absent, `with-time-lease` gives it the host's).

   :auth-mode (:oauth or :api-key) is the routed ctx's: it tells the LLM
   layer which credential the route bills. :api-key is the ctx's (a routed
   key route) or the opts', and is never carried under :auth-mode :oauth.

   :project-id is the ling's PROJECT SCOPE, and it is load bearing: the tool
   bridge builds its piggyback drain from [:agent-id :project-id], and a drain
   with no project reads the GLOBAL cursor alone. Dropping the key here is why
   a directed hivemind shout scoped to a project never reached a bb-ling.
   :parent-id (see ling-scope) is stamped on the ling's shouts so they route
   to the coordinator that spawned it; :task-id / :kanban-task-id (see
   task-ids) so they name the task it serves.
   :requested-model (the model name before alias or prefix resolution) and
   :available-models (the routed provider's served names) are the ctx's,
   unchanged; absent from the ctx, absent here, with no default invented.
   :tool-primer (hive-agent.context.primer): false/:off disables, a string is
   a role's own primer; absent = on, built at a fresh spawn.
   nil values are stripped so downstream merge semantics over the
   AgentLoopConfig defaults stay correct."
  [ctx opts default-fallback-models]
  (let [scope      (ling-scope ctx opts)
        ids        (task-ids ctx opts)
        auth-mode  (:auth-mode ctx)
        tool-out   (ctx-key ctx opts :tool-output)
        config {:task                (:task opts)
                :cwd                 (:cwd ctx)
                :model               (:model ctx)
                ;; The name the caller asked for and the provider's served
                ;; list, as hive-mcp sent them: a provider rejection names
                ;; them (hive-agent.llm.resilience/rejection-request).
                :requested-model     (:requested-model ctx)
                :available-models    (:available-models ctx)
                :provider            (:provider ctx)
                :effort              (spawn-effort ctx opts)
                :auth-mode           auth-mode
                :llm-cred            (:llm-cred ctx)
                :profile             (:profile ctx)
                :agent-id            (:id ctx)
                :project-id          (:project-id scope)
                :parent-id           (:parent-id scope)
                :task-id             (:task-id ids)
                :kanban-task-id      (:kanban-task-id ids)
                :preset-content      (effective-preset opts)
                ;; Per-spawn override of [:services :agent :send-presets?]
                ;; (hive-agent.loop.bb-agentic/send-presets?).
                :send-presets?       (ctx-flag ctx opts :send-presets?)
                :presets             (:presets ctx)
                :tool-primer         (ctx-key ctx opts :tool-primer)
                :preset-max-chars    (or (:preset-max-chars ctx) (:preset-max-chars opts))
                :max-turns           (:max-turns opts)
                :turn-budget         (or (:turn-budget ctx) (:turn-budget opts))
                :time-budget-ms      (or (:time-budget-ms ctx) (:time-budget-ms opts))
                ;; Chat points: continue (or branch) a recorded run's
                ;; conversation instead of starting from the task alone.
                :resume              (or (:resume ctx) (:resume opts))
                :chat-run-id         (or (:chat-run-id ctx) (:chat-run-id opts))
                :files               (:files opts)
                :kg-compress?        (resolve-kg-compress ctx opts)
                :sliding-window-size (:sliding-window-size ctx)
                :verbose?            (ctx-flag ctx opts :verbose?)
                :llm-retries         (or (:llm-retries ctx) (:llm-retries opts))
                :empty-reply-retries (or (:empty-reply-retries ctx) (:empty-reply-retries opts))
                :token-budget        (or (:token-budget ctx) (:token-budget opts))
                ;; Arrival-compression gene (hive-agent.compress.arrival):
                ;; a parameter map turns it on; absent or non-map, off.
                :tool-output         (when (map? tool-out) tool-out)
                :api-key             (when-not (= :oauth auth-mode)
                                       (or (:api-key ctx) (:api-key opts)))
                :mcp-servers         (:mcp-servers opts)
                :agents              (:agents opts)
                :env                 (:env-extra opts)
                :allowed-tools       (or (:allowed-tools ctx) (:allowed-tools opts))
                :disallowed-tools    (or (:disallowed-tools ctx) (:disallowed-tools opts))
                :sandbox             (ctx-flag ctx opts :sandbox)
                :eval-target         (or (:eval-target ctx) (:eval-target opts))
                :fallback-models     (or (:fallback-models ctx)
                                         (:fallback-models opts)
                                         default-fallback-models)}]
    (into {} (remove (comp nil? val) config))))

(defn with-time-lease
  "The spawn `config` on a time lease (hive-agent.loop.time-budget): its own
   :time-budget-ms, else `lease-ms`, and never past `ceiling-ms` whatever is
   granted. 0 names no time, exactly as an absent one does: every run has a
   clock. Pure."
  [config {:keys [lease-ms ceiling-ms]}]
  (assoc config
         :time-ceiling-ms ceiling-ms
         :time-budget-ms  (some tb/budget-ms [(:time-budget-ms config) lease-ms ceiling-ms])))

(defn classify-spawn-status
  "Map a spawn-task collect-response result to a DataScript slave-status
   keyword. Pure."
  [result]
  (cond
    (:error result)   :error
    (:timeout result) :error
    :else             :idle))

(defn failure-reason
  "The classified cause of a failed run for status and collect consumers.
   Project only diagnostic scalars from the provider error (never its body,
   credentials or request). Pure; the adapter writes this at the boundary.
   The message is the cause's own; :error-message is used only when there is
   no cause, because it may join the provider body onto the message."
  [result]
  (when (and (map? result) (or (:error result) (:timeout result)))
    (let [cause (:error-cause result)]
      (into {}
            (remove (comp nil? val))
            {:error/type (:error/type result)
             :recovery/rail (:recovery/rail cause)
             :provider (:provider cause)
             :status (:status cause)
             :message (xs/short-error (if (map? cause)
                                        (:message cause)
                                        (:error-message result)))}))))

(defn finished-run
  "What a ling's ended run leaves behind for a later dispatch to name:
   {:run-id :parent-id :cwd :termination :killed-by :error/type}. :run-id is
   the run's chat-point id (what `agent spawn resume={run_id}` takes), else
   its loop run id, else the wave run id. :killed-by and :error/type are the
   result's, so `end-class` judges the record exactly as the exit shout
   judged the run. nil values dropped. Pure."
  [result ids cwd]
  (into {}
        (remove (comp nil? val))
        {:run-id      (or (get-in result [:chat-point :run-id])
                          (:ling-run-id result)
                          (:run-id ids))
         :parent-id   (:parent-id ids)
         :cwd         cwd
         :termination (when (map? result) (xs/result->termination result))
         :killed-by   (when (map? result) (:killed-by result))
         :error/type  (when (map? result) (:error/type result))
         :awaiter-id  (when (map? result) (:awaiter-id result))}))

(def ^:private unsuccessful-events
  "Exit events announced on the :spawn/failed path: failures, and runs that
   were killed (a killed task did not complete)."
  (conj xs/failure-events :aborted))

(defn- deliberate-kill-exit?
  "True when EXIT (a LingExit map) is a run a named deliberate killer
   (exit-signal/deliberate-killers) killed. An abort that names no killer is
   not counted as a deliberate kill here. Pure."
  [exit]
  (and (some? (:killed-by exit))
       (xs/deliberate-kill? exit)))

(defn end-class
  "How a run ended, as one of four classes, read from EXIT (a LingExit map
   {:termination :killed-by :error/type}, e.g. a finished-run record). It is
   derived from the exit shout's own classification (exit-signal/exit-event)
   and the deliberate-kill rule `killed?` uses, so the two cannot drift:

     :killed  a deliberate killer ended it. The killer owns the ling.
     :failed  any other end announced on the :spawn/failed path: an exit
              event in exit-signal/failure-events (:error, :timeout,
              :empty-reply, :empty-final-reply, a context death, an
              unregistered termination) or an :aborted no deliberate killer
              caused (a session-registry eviction, a self-abort).
     :parked  the run ended on purpose to wait for an event (announced
              :parked). Neither a failure nor a finish: it is never
              recycled or retried, and a resume continues it at its tip.
     :clean   every other end, announced :completed or :truncated:
              :completed, :max-turns, :constraint-hit, :budget,
              :repeat-break, :time-budget.

   nil when EXIT names no termination. Pure."
  [exit]
  (when (some? (:termination exit))
    (cond
      (deliberate-kill-exit? exit)                         :killed
      (contains? unsuccessful-events (xs/exit-event exit)) :failed
      (= :parked (xs/exit-event exit))                     :parked
      :else                                                :clean)))

(defn recyclable-end?
  "True when FINISHED (a finished-run record) ended involuntarily
   (`end-class` :failed): a dispatch restarts such a ling with a new run built
   from its own config. A clean end or a deliberate kill is finished, and a
   dispatch to it is refused. Pure."
  [finished]
  (= :failed (end-class finished)))

(defn ended-slave-status
  "The slave status a refused dispatch writes back to the ling's row, from
   its finished run's `end-class`: :error for a failed end, :idle for a clean
   end or a run with no recorded termination, and nil for a deliberate kill,
   whose killer owns the row (the refusal writes nothing). Pure."
  [finished]
  (case (end-class finished)
    :failed :error
    :killed nil
    :parked :idle
    :idle))

(defn finished-run-refusal
  "The refusal a dispatch to LING-ID answers when its run FINISHED ended
   cleanly or was deliberately killed (not `recyclable-end?`) and no run of
   it is live: a message to such a ling never starts a new run under its
   name. Names the finished run, the coordinator that spawned it and the
   explicit resume path. :slave-status is the status the ling's registry row
   should keep (`ended-slave-status`), since a host that marked the row
   :working before dispatching has nothing else to restore it from. It is
   absent after a deliberate kill: the killer owns the row, so the refusal
   writes no status. {:message :data}. Pure."
  [ling-id {:keys [run-id parent-id cwd termination killed-by] :as finished}]
  {:message (str "Ling " ling-id " has finished its run"
                 (when run-id (str " " run-id))
                 (when termination (str " (" (name termination) ")"))
                 "; a message does not restart it."
                 (when parent-id (str " Its parent coordinator is " parent-id "."))
                 " To continue that run, its spawning parent calls `agent spawn` with resume={run_id: "
                 (or run-id "<run_id>") "} under a new name.")
   :data    (into {}
                  (remove (comp nil? val))
                  {:error        :ling/run-finished
                   :ling-id      ling-id
                   :run-id       run-id
                   :parent-id    parent-id
                   :cwd          cwd
                   :termination  termination
                   :killed-by    killed-by
                   :slave-status (ended-slave-status finished)
                   :resume       {:run_id run-id}})})

(defn run-finalizing-refusal
  "The refusal a dispatch to LING-ID answers when its run is ending but its
   end is not known yet (no record of the run, no last result) after the
   bounded wait for it: the run cannot be judged clean or failed, so nothing
   is started and the dispatch is RETRYABLE. Unlike `finished-run-refusal`
   it never steers the caller to resume under a new name and carries no
   :slave-status: the run's own end writes the row once it is recorded.
   RUN names the run when known (its run token). {:message :data}. Pure."
  [ling-id {:keys [run parent-id cwd wait-ms]}]
  {:message (str "Ling " ling-id " is finishing its run"
                 (when run (str " " run))
                 "; its end is not recorded yet"
                 (when wait-ms (str " after " wait-ms " ms"))
                 ", so the message was not delivered and nothing was started."
                 " Send it again in a moment: a failed end is then recycled, a clean end refused.")
   :data    (into {}
                  (remove (comp nil? val))
                  {:error      :ling/run-finalizing
                   :retryable? true
                   :ling-id    ling-id
                   :run        run
                   :parent-id  parent-id
                   :cwd        cwd
                   :wait-ms    wait-ms})})

(defn respawn-refusal
  "nil, or the refusal a spawn under LING-ID answers. A live run under the
   name is never shadowed (LIVE?), and a name whose run FINISHED under a
   parent coordinator is spawned again only by that parent (SPAWNER-ID).
   {:message :data}. Pure."
  [ling-id live? finished spawner-id]
  (cond
    live?
    {:message (str "Ling " ling-id " has a live run; a second run under its name is refused.")
     :data    {:error :ling/name-live :ling-id ling-id}}

    (and finished
         (some? (:parent-id finished))
         (not= (:parent-id finished) (some-> spawner-id str)))
    {:message (str "Ling " ling-id " belongs to coordinator " (:parent-id finished)
                   (when-let [cwd (:cwd finished)] (str " and its worktree " cwd))
                   "; only that coordinator may run it again. Spawn under a new name"
                   (when-let [r (:run-id finished)] (str ", with resume={run_id: " r "} to continue its run"))
                   ".")
     :data    (into {}
                    (remove (comp nil? val))
                    {:error     :ling/name-owned
                     :ling-id   ling-id
                     :parent-id (:parent-id finished)
                     :spawner   spawner-id
                     :cwd       (:cwd finished)
                     :run-id    (:run-id finished)})}

    :else nil))

(defn first-turn-refusal
  "nil, or the refusal a spawn returns instead of its ling id when the run it
   started has already failed. RESULT is the run's last result, read without
   consuming it. Over {:message :data}: the message names the cause the way
   `failure-reason` classifies it, so a caller that prints only the message
   still sees the type, provider, status and provider message. The data
   carries :error :ling/first-turn-failed and the reason. Pure."
  [ling-id result]
  (when-let [reason (failure-reason result)]
    (let [named (cond-> (select-keys reason [:error/type :provider :status])
                  (:status reason) (-> (dissoc :status) (assoc :status-code (:status reason))))]
      {:message (str "Ling " ling-id " failed its first turn: "
                     (or (some-> (:error/type reason) name) "error")
                     (when (seq named) (str " " (pr-str named)))
                     (when-let [m (:message reason)] (str " - " m)))
       :data    (merge named
                       {:error   :ling/first-turn-failed
                        :ling-id ling-id
                        :reason  reason})})))

(defn dispatch-failure
  "A failed dispatch step as a failed collect result. Preserve the exception
   message that try-effect captured; never replace it with an opaque dispatch
   slogan. A classified provider error already has its own result path. Pure."
  [step]
  (let [message (or (:message step)
                    (when (string? (:error step)) (:error step))
                    "Dispatch failed")]
    {:error true
     :error/type :dispatch-failed
     :error-message message
     :result message
     :error-cause (merge (select-keys step [:status :provider])
                         {:message message})}))

(defn retryable-abort?
  "True when a loop aborted by itself before making a tool call. Retrying
   this narrow class is safe: no tool side effect was issued, and the adapter
   can recycle the terminal session before trying the same task once. A run
   someone KILLED (:killed-by) is never retried: that would undo the kill."
  [result]
  (and (map? result)
       (true? (:aborted? result))
       (nil? (:killed-by result))
       (zero? (long (or (:tool-calls-made result) 0)))))

(defn killed?
  "True when the result is a run a deliberate killer (exit-signal/
   deliberate-killers) killed. That killer owns the ling's slave row, so the
   adapter leaves its status alone; any other kill (a registry eviction) is
   a failure the adapter records. Pure."
  [result]
  (and (map? result)
       (deliberate-kill-exit? {:termination (xs/result->termination result)
                               :killed-by   (:killed-by result)})))

(defn with-live-counts
  "A timed-out collect result carries no counts; fill :turns and
   :tool-calls-made from the loop's `cost` map. Other results pass through.
   Pure."
  [result cost]
  (if (:timeout result)
    (assoc result
           :turns           (or (:turns cost) 0)
           :tool-calls-made (or (:tool-calls cost) 0))
    result))

(defn timeout-message
  "The words of a timed-out run. Pure."
  [turns]
  (str "Loop timed out after " (or turns 0) " turns"))

(defn settle-timeout
  "The one result a timed-out collect announces, once the loop was ended with
   a :timeout cause. `counted` is the collect's timeout result with live
   counts; `delivered` is the result the loop actually delivered (the abort
   answer's :result). A loop that finished on its own in the same instant the
   collect gave up made the abort a no-op, so `delivered` is that real ending
   and it is announced instead: one run, one terminal sense. Otherwise the
   timeout stands, carrying the loop's run id so both shouts name one run.
   Pure."
  [counted delivered]
  (cond
    (and (map? delivered)
         (some? (:outcome-variant delivered))
         (not= :timeout (xs/result->termination delivered)))
    delivered

    (:ling-run-id delivered)
    (merge counted (select-keys delivered [:ling-run-id :handover :result]))

    :else counted))

(def ^:private failure-message-by-termination
  "How each unsuccessful termination words itself when the result carries no
   :error-message of its own. Register a new ending here."
  {:timeout (fn [turns _result] (timeout-message turns))
   :aborted (fn [_turns result]
              (str "Killed by " (name (or (:killed-by result) :coordinator))))})

(defn- failure-message
  [termination turns result]
  (or (:error-message result)
      (when-let [f (get failure-message-by-termination termination)]
        (f turns result))
      (when (string? (:result result)) (:result result))
      "Loop failed without details"))

(defn spawn-event-payload
  "Build the event-data map for spawn-completed / spawn-failed events.

   Pure: classifies the result and extracts canonical fields.
   `ids` (optional) {:run-id :task-id :kanban-task-id :parent-id :project-id}
   are assoc'd into :payload when present so the completion event carries
   the wave coordinates, the task it served and the ling's routing scope.
   :termination names why the loop stopped (hive-agent.loop.exit-signal/
   result->termination: :error :timeout :aborted :max-turns :constraint-hit
   :repeat-break :empty-reply :time-budget or :completed), so a truncated run stays distinguishable
   from a clean one on the :spawn/completed path. :error/type, :killed-by and
   :ling-run-id (the loop's own run id, shared with its exit shout) ride
   along from the result when present.
   An :error, :timeout or :aborted result is a :spawn/failed event.
   Returns {:event-type :spawn/completed | :spawn/failed
            :payload    {:agent-id :turns :tool-calls :result :termination
                         [:run-id :task-id :kanban-task-id :parent-id :project-id
                          :error/type :killed-by :ling-run-id :error-message]}}."
  ([ling-id result] (spawn-event-payload ling-id result nil))
  ([ling-id result {:keys [run-id task-id kanban-task-id parent-id project-id]}]
   (let [termination (xs/result->termination result)
         turns (or (:turns result) 0)
         base (cond-> {:agent-id    ling-id
                       :turns       turns
                       :tool-calls  (or (:tool-calls-made result) 0)
                       :result      result
                       :termination termination}
                run-id                (assoc :run-id run-id)
                task-id               (assoc :task-id task-id)
                kanban-task-id        (assoc :kanban-task-id kanban-task-id)
                parent-id             (assoc :parent-id parent-id)
                project-id            (assoc :project-id project-id)
                (:error/type result)  (assoc :error/type (:error/type result))
                (:killed-by result)   (assoc :killed-by (:killed-by result))
                (:ling-run-id result) (assoc :ling-run-id (:ling-run-id result))
                (:awaiter-id result)  (assoc :awaiter-id (:awaiter-id result)))
         exit {:termination termination
               :error/type  (:error/type result)
               :killed-by   (:killed-by result)}]
     (if (contains? unsuccessful-events (xs/exit-event exit))
       {:event-type :spawn/failed
        :payload    (assoc base :error-message (failure-message termination turns result))}
       {:event-type :spawn/completed
        :payload    base}))))
