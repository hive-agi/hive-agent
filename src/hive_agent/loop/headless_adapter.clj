;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.headless-adapter
  "Generic adapter: IAgenticLoop -> IHeadlessBackend.

   Wraps ANY IAgenticLoop implementation into the 6-method IHeadlessBackend
   interface for registry compatibility. Existing headless-registry, headless-
   addon-strategy, and ling lifecycle are unchanged.

   DDD boundaries:
   - Domain     : IAgenticLoop state machine transitions (step-agentic-loop!)
   - Application: async fire-and-forget dispatch orchestration (headless-dispatch!)
   - Infra      : event-journal/NATS/hivemind writes via registered hive-events fx
                  handlers (see hive-agent.events.fx). Adapter only emits
                  :headless/spawn-completed | spawn-failed | dispatch-completed |
                  dispatch-failed verbs through `loop-events`.

   Architecture:
     IAgenticLoop (rich, in hive-mcp)
         │
         v (this adapter)
     IHeadlessBackend (6-method, in hive-mcp)
         │
         v (headless-addon-strategy)
     ILingStrategy (ling lifecycle)

   Usage:
     (def backend (make-agentic-loop-backend
                    (fn [ling-id config] (make-transparent-loop config))
                    :hive-agent
                    #{:cap/transparent}))
     (register-headless! :hive-agent backend)"
  (:require [hive-spi.addon.headless :as headless]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-agent.config :as config]
            [hive-agent.loop.events.bridge :as loop-events]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.lifecycle.resources :as resources]
            [hive-agent.loop.session-registry :as sreg]
            [hive-agent.loop.delivery-evidence :as dev]
            [hive-agent.loop.spawn-budget :as spawn-budget]
            [hive-agent.loop.worked-trees :as worked]
            [hive-agent.loop.result-snapshot :as snapshot]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.loop.hard-limit :as hard-limit]
            [hive-agent.loop.liveness :as liveness]
            [hive-agent.loop.nats-inbox :as nats-inbox]
            [hive-agent.loop.session-registries :as session-registries]
            [hive-agent.loop.inbox-order :as inbox-order]
            [hive-agent.loop.observe :as observe]
            [hive-agent.loop.run-bounds :as run-bounds]
            [hive-agent.loop.run-context :as run-context]))

;; =============================================================================
;; Domain helpers — each has one reason to change (SRP)
;; =============================================================================

(defn- register-spawn-task!
  "Boundary: record TASK-ID, the task a spawn starts LING-ID on, with the
   host BEFORE the run starts, the way the host's own dispatch does: in the
   dispatched-task registry (collect by task_id waits on it instead of
   answering unknown id, and finds LING-ID there once its row is gone) and as LING-ID's task row (collect by agent_id finds
   it). Each write is independent and fail-soft: a host without the swarm
   layer leaves the spawn unchanged. Answers TASK-ID."
  [ling-id task-id prompt]
  (when task-id
    (r/rescue nil
      (when-let [record! (requiring-resolve 'hive-mcp.tools.swarm.channel/record-dispatched-task!)]
        (try (record! task-id (str ling-id))
             ;; a host from before the registry named the ling
             (catch clojure.lang.ArityException _ (record! task-id)))))
    (r/rescue nil
      (when-let [add-task! (requiring-resolve 'hive-mcp.swarm.datascript.lings/add-task!)]
        (add-task! (str task-id) (str ling-id) {:status :dispatched :prompt prompt}))))
  task-id)

(defn- fail-spawn-task!
  "Boundary: the start of the run TASK-ID was registered for threw E, so no
   monitor will end it. Records the terminal failed outcome under TASK-ID in
   the host's event journal, so a collect of the registered id answers at
   once instead of polling to its timeout, and marks LING-ID's task row
   failed. Each write is independent and fail-soft, like
   `register-spawn-task!`. Answers nil."
  [ling-id task-id e]
  (when task-id
    (let [message (str "Spawn failed: run did not start: "
                       (or (ex-message e) (.getName (class e))))]
      (r/rescue nil
        (when-let [record! (requiring-resolve 'hive-mcp.tools.swarm.channel/record-task-result!)]
          (record! task-id {:status    "failed"
                            :error     message
                            :result    message
                            :slave-id  (str ling-id)
                            :timestamp (System/currentTimeMillis)})))
      (r/rescue nil
        (when-let [fail! (requiring-resolve 'hive-mcp.swarm.datascript.lings/fail-task!)]
          (fail! (str task-id) :error)))))
  nil)

(defn- start-config
  "What a dispatch hands start!: its task, and the task ids it serves so the
   loop's own shouts name them (spawn/task-ids)."
  [task-opts]
  (merge {:task (:task task-opts)} (spawn/task-ids nil task-opts)))

(defn- run-record
  "The finished run of LOOP, LING-ID's terminal loop: the finished-run record
   of LOOP's own run (finished/lookup-run; a record a previous run left
   before LOOP was recycled into a new one is not read), else (before the
   record is written) one read from LOOP's own last result
   (IResultSnapshot), else nil. nil means the run's end is not known yet:
   the result is delivered after the session turns terminal."
  [ling-id loop]
  (or (finished/lookup-run ling-id loop)
      (when (and loop (satisfies? snapshot/IResultSnapshot loop))
        (when-let [r (snapshot/last-result loop)]
          (spawn/finished-run r nil nil)))))

(defn- start-refusal?
  "True when E, thrown by LOOP's start! as a run of LING-ID, is a refused
   start: its :error/type is :loop/already-running, or another loop holds
   LING-ID's live claim (run-guard). Any other failure (missing credentials,
   a broken config) is a failed start."
  [ling-id loop e]
  (or (= :loop/already-running (:error/type (ex-data e)))
      (let [live (run-guard/live ling-id)]
        (boolean (and live (not (identical? live loop)))))))

(defn- start-run!
  "Start LOOP as a new run of LING-ID with CONFIG: the record any previous
   run left is dropped and LOOP is given its own run token, so the record
   this run leaves is LOOP's (finished/start-run!). Returns start!'s answer.

   A start that throws began no run: the token and the record are rolled
   back (finished/start-run!) and the exception is rethrown carrying
   ::start-refused, so the dispatch announces the refusal without recording
   an end or writing a status over the run that is live.
   Only a refused start (`start-refusal?`) carries ::start-refused; any
   other start failure is rethrown as it is, so the dispatch records it as
   a failed run and writes the :error status."
  [ling-id loop config]
  (try
    (finished/start-run! ling-id loop #(agentic/start! loop config))
    (catch Exception e
      (if (start-refusal? ling-id loop e)
        (throw (ex-info (or (ex-message e) "start refused")
                        (assoc (or (ex-data e) {}) ::start-refused true)
                        e))
        (throw e)))))

(defn- with-run-loop
  "RESULT (a collect answer) tagged, in its metadata, with LOOP, the loop
   whose run produced it, so the run's end is recorded as that loop's
   (`run-loop-of`). A non-map RESULT passes untagged."
  [result loop]
  (if (map? result) (vary-meta result assoc ::run-loop loop) result))

(defn- run-loop-of
  "The loop `with-run-loop` tagged RESULT with, else DEFAULT."
  [result default]
  (or (::run-loop (meta result)) default))

(def ^:private default-run-end-wait-ms
  "How long a dispatch to a ling whose run is ending, but whose end is not
   recorded yet, waits for that end before it is refused as retryable
   (:ling/run-finalizing). It covers bb-agentic's finish-run! window: from
   send-message! answering :not-running, through closing the inbox and the
   sandbox, reaping child JVMs and the exit shout, to the delivered result."
  2000)

(defn- run-end-wait-ms
  "The run-end wait a dispatch's TASK-OPTS ask for (:run-end-wait-ms), else
   `default-run-end-wait-ms`."
  [task-opts]
  (or (:run-end-wait-ms task-opts) default-run-end-wait-ms))

(defn- await-run-record
  "LOOP's `run-record` once LING-ID's run end is known, polling up to WAIT-MS
   for it to be recorded or delivered. nil when it is still unknown then."
  [ling-id loop wait-ms]
  (let [deadline (+ (System/currentTimeMillis) wait-ms)]
    (clojure.core/loop []
      (or (run-record ling-id loop)
          (when (< (System/currentTimeMillis) deadline)
            (Thread/sleep 20)
            (recur))))))

(defn- await-token-record
  "LING-ID's finished-run record of the run TOKEN names
   (finished/lookup-token), polling up to WAIT-MS for it. nil when TOKEN is
   nil or the record is still missing then. Never holds the run lock, so
   the run's own end can be recorded meanwhile."
  [ling-id token wait-ms]
  (when (some? token)
    (let [deadline (+ (System/currentTimeMillis) wait-ms)]
      (clojure.core/loop []
        (or (finished/lookup-token ling-id token)
            (when (< (System/currentTimeMillis) deadline)
              (Thread/sleep 20)
              (recur)))))))

(defn- live-run
  "The loop running LING-ID's live run, other than EXCLUDE: the run-guard
   claim holder, else the loop SESSIONS has registered for LING-ID while it
   is running. nil when no run is live."
  [sessions ling-id exclude]
  (or (let [l (run-guard/live ling-id)]
        (when-not (identical? l exclude) l))
      (let [l (sreg/find-session sessions ling-id)]
        (when (and l (not (identical? l exclude))
                   (= :session/running (:adt/variant (agentic/session-state l))))
          l))))

(defn- release-step-hand-off!
  "Mark the task in STEP handed off to its ling's loop."
  [{:keys [ling-id task-opts]}]
  (inbox-order/release! ling-id task-opts))

(defn- send-step-message!
  "Send STEP's task to L, releasing its ling sequence only when queued."
  [{:keys [task-opts] :as step} l]
  (let [sent (agentic/send-message! l (:task task-opts))]
    (when (:queued? sent) (release-step-hand-off! step))
    sent))

(defn- finalizing-step
  "The retryable answer for a run whose end is not recorded yet."
  [{:keys [task-opts]} token]
  {:finalizing {:run token :wait-ms (run-end-wait-ms task-opts)}})

(defn- deliver-to-live-run!
  "Deliver STEP to LIVE, or answer finalizing when its inbox refused it."
  [step live]
  (let [sent (send-step-message! step live)]
    (if (:queued? sent)
      {:queued true}
      (finalizing-step step (finished/run-of live)))))

(defn- start-recycled-run!
  "Build and start STEP's replacement loop, then register the started run."
  [{:keys [ling-id task-opts sessions loop-factory-fn config-fn] :as step}]
  (let [new-loop (loop-factory-fn ling-id
                                  (merge (config-fn) (start-config task-opts)))]
    (start-run! ling-id new-loop {})
    (release-step-hand-off! step)
    (sreg/register! sessions ling-id new-loop)
    {::started new-loop}))

(defn- start-idle-run!
  "Start STEP's existing idle loop with the dispatch's task config."
  [{:keys [loop ling-id task-opts] :as step}]
  (start-run! ling-id loop (start-config task-opts))
  (release-step-hand-off! step)
  {::started loop})

(defn- decide-run-transition!
  "Decide and execute STEP's next transition while holding its run lock."
  [{:keys [sessions ling-id seen-token] :as step} exclude unchanged-start]
  (let [cur (finished/current-run ling-id)]
    (if-let [live (live-run sessions ling-id exclude)]
      (deliver-to-live-run! step live)
      (if (= cur seen-token)
        (unchanged-start)
        (let [rec (finished/lookup-token ling-id cur)]
          (cond
            (nil? rec)                  {::pending cur}
            (spawn/recyclable-end? rec) (start-recycled-run! step)
            :else                       {:refused rec}))))))

(defn- start-or-join-run!
  "Start STEP's selected loop, join a concurrent live run, or await its end."
  [{:keys [ling-id task-opts timeout-ms] :as step} exclude unchanged-start]
  (clojure.core/loop [waited? false]
    (let [d (finished/with-run-lock ling-id
              #(decide-run-transition! step exclude unchanged-start))]
      (cond
        (::started d)
        (let [l (::started d)]
          (with-run-loop (agentic/collect-response! l {:timeout-ms timeout-ms}) l))

        (contains? d ::pending)
        (if waited?
          (finalizing-step step (::pending d))
          (do (await-token-record ling-id (::pending d) (run-end-wait-ms task-opts))
              (recur true)))

        :else d))))

(defn- recycle-and-start-run!
  "Replace STEP's ended loop, never joining that loop's lingering claim."
  [{:keys [loop] :as step}]
  ;; LOOP is the ended run being replaced: its claim may not be released
  ;; yet, so it is never the live run joined.
  (start-or-join-run! step loop #(start-recycled-run! step)))

(defn- ended-run-record
  "STEP loop's own finished record, waiting unless its state is idle."
  [{:keys [retry? ling-id loop task-opts]}]
  (when-not retry?
    (or (run-record ling-id loop)
        (when-not (= :session/idle (:adt/variant (agentic/session-state loop)))
          (await-run-record ling-id loop (run-end-wait-ms task-opts))))))

(defn- ended-step-answer
  "Refuse STEP with REC, or report its still-finalizing run when REC is nil."
  [{:keys [loop] :as step} rec]
  (if rec
    {:refused rec}
    (finalizing-step step (finished/run-of loop))))

(defn- step-after-end!
  "Apply STEP's recycling policy after its loop may have ended."
  [{:keys [retry? loop] :as step}]
  (let [rec (ended-run-record step)]
    (if (or retry? (spawn/recyclable-end? rec))
      (recycle-and-start-run! step)
      (adt-case ss/AgentSessionState (agentic/session-state loop)
        :session/idle    (recycle-and-start-run! step)
        :session/running (ended-step-answer step rec)
        :session/done    (ended-step-answer step rec)
        :session/errored (recycle-and-start-run! step)
        :session/aborted (ended-step-answer step rec)))))

(defn- step-running-loop!
  "Queue STEP into its running loop, falling back to the legacy collect."
  [{:keys [loop timeout-ms] :as step}]
  (let [sent (send-step-message! step loop)]
    (cond
      (:queued? sent)               {:queued true}
      (= :not-running (:reason sent)) (step-after-end! step)
      ;; A loop with no inbox of its own: the legacy in-loop delivery.
      :else (do (release-step-hand-off! step)
                (with-run-loop (agentic/collect-response! loop {:timeout-ms timeout-ms})
                               loop)))))

(defn- step-agentic-loop!
  "Transition the agentic loop based on current session state and collect result.
   Returns the collect-response! value, or throws on unrecoverable error.

   A RUNNING loop is never forked: the task goes into its inbox
   (send-message!) and is answered at its next turn boundary; the answer is
   {:queued true}, and the run's own monitor announces its exit. Only a
   loop that is idle or whose run ended involuntarily is (re)started.

   A loop whose run ENDED (done, or aborted) between the dispatch's own check
   and this step, or a running loop that refused the message because it just
   finished, is restarted only when that run ended involuntarily
   (:session/errored, or spawn/recyclable-end? of its `run-record`: a crash,
   a timeout, empty replies, a session-registry eviction, a self-abort), or
   on the deliberate retry of a self-abort with no tool side effects
   (RETRY?). A run that ended cleanly or by a deliberate kill is not
   restarted: the step answers {:refused <finished run>}.

   A run that is ending but whose end is not known yet (no record of its own
   run, no last result: bb-agentic's finish-run! window, before deliver) is
   waited for, up to `run-end-wait-ms` of TASK-OPTS, and then judged as
   above. When its end is still unknown after that, nothing is started and
   the step answers {:finalizing {:run <run token> :wait-ms ms}}, refused as
   the retryable :ling/run-finalizing: its end may have been clean, and a
   run started after a clean end cannot be taken back, while a refused
   message can be sent again.

   Every run started here begins through `start-run!`, so the record a
   recycled loop's predecessor left is dropped and never judges the new run,
   and a start that is refused leaves the token and the record as they were.
   Recycling is decided under the ling's run lock (finished/with-run-lock),
   one dispatch at a time: a dispatch that finds a run already live (another
   dispatch recycled the ling first) delivers its task into that run's inbox
   ({:queued true}) instead of starting a second one; when that run refuses
   the message (it is ending), the step answers {:finalizing ...}.
   Every collect answer is tagged with the loop that ran it
   (`with-run-loop`), so the dispatch records that run's end, and reads its
   costs, from that loop and never from one a later dispatch registered
   under the ling's id since.

   SEEN-TOKEN is the ling's current run token (finished/current-run) when
   the dispatch judged it, before any check. Every start, the recycle of an
   ended loop and the start of an idle one alike, is decided under the run
   lock against it: when the current token is still SEEN-TOKEN no run began
   since the judgment, and the start goes ahead (or the task joins a run
   live in another loop). When a run began since (another dispatch started
   or recycled the ling first), that run is judged instead: its task is
   queued into it while it is live; after its clean or deliberate end the
   step answers {:refused <its record>}; only after its involuntary end is
   the ling recycled. A run that ended but whose record is not written yet
   is waited for outside the lock, up to `run-end-wait-ms`, and judged
   again; still unknown, the step answers {:finalizing ...}.

   A recycled loop is built from (CONFIG-FN), the config the ling's own
   dispatch ctx builds (its routed :model, :provider, :auth-mode, :cwd), so
   a restarted ling keeps the model and provider it was spawned with. The
   ended loop is not read for it: a bb loop is a reify with no :config, and
   reading one gave the new run a bare {:task} config that fell through to
   the host's default provider.

   The task's ling sequence (TASK-OPTS :ling-seq, hive-agent.loop.inbox-order)
   is marked handed off the moment the task reaches a loop (queued into its
   inbox, or a run started on it), not when that run ends, so a message
   waiting behind it on the NATS route is released at once.

   SLAP: operates at agentic-loop domain level only.
   Sessions registry and loop-factory-fn are passed explicitly (DIP)."
  [loop task-opts timeout-ms sessions ling-id loop-factory-fn config-fn retry? seen-token]
  (let [step {:loop loop :task-opts task-opts :timeout-ms timeout-ms
              :sessions sessions :ling-id ling-id :loop-factory-fn loop-factory-fn
              :config-fn config-fn :retry? retry? :seen-token seen-token}]
    (adt-case ss/AgentSessionState (agentic/session-state loop)
      :session/idle    (start-or-join-run! step nil #(start-idle-run! step))
      :session/running (step-running-loop! step)
      :session/done    (step-after-end! step)
      :session/errored (recycle-and-start-run! step)
      :session/aborted (step-after-end! step))))

(defn- try-step
  "Run a dispatch step (thunk F) as a Result. Unlike r/try-effect, the Err
   keeps the exception's diagnostic ex-data scalars (:status, :provider),
   so spawn/dispatch-failure can name the cause, and the mark of a start
   that was refused (`start-run!`'s ::start-refused). Never the body."
  [f]
  (try
    (r/ok (f))
    (catch Exception e
      (r/err :effect/exception
             (merge (select-keys (ex-data e) [:status :provider ::start-refused])
                    {:class (str (type e)) :message (ex-message e)})))))

(defn- ordered-step
  "Run the dispatch step thunk F of LING-ID's task TASK-OPTS in its ling
   sequence order (hive-agent.loop.inbox-order): first wait until the
   message sent before it was handed off, whichever route carried it (the
   NATS inbox during a blip's recovery), then run F. The task's own seq is
   marked handed off when it reaches a loop (step-agentic-loop!), and in any
   case once F returns or throws, so a refused or failed dispatch never holds
   back the message sent after it. An unstamped task waits for nothing."
  [ling-id task-opts f]
  (try
    (inbox-order/await-turn! ling-id task-opts)
    (f)
    (finally
      (inbox-order/release! ling-id task-opts))))

(defn- update-slave-status!
  "Emit :headless/status-changed; the registered handler triggers
   `:datascript/update-slave` fx, which performs the DataScript write via
   requiring-resolve. Non-fatal — fx handler failures degrade silently.
   Classified failure diagnostics are included on error transitions."
  ([ling-id status] (update-slave-status! ling-id status nil))
  ([ling-id status result]
   (let [reason (spawn/failure-reason result)]
     (loop-events/headless-status-changed!
      (merge {:agent-id ling-id :status status :backend :hive-agent}
             (dissoc reason :status)
             (when-let [http-status (:status reason)]
               {:http-status http-status}))))))

;; =============================================================================
;; Adapter Constructor
;; =============================================================================

(defn- end-loop!
  "End LOOP with CAUSE (hive-agent.loop.exit-signal/ICausedAbort) when it can
   carry one, else plain abort!. Returns the abort's answer."
  [loop cause]
  (if (satisfies? xs/ICausedAbort loop)
    (xs/abort-with! loop cause)
    (agentic/abort! loop)))

(defn- settle-timeout!
  "On a timed-out collect, end LOOP as timed out (its own exit shout then
   says :error, the same as this adapter's) and answer what the run really
   delivered (spawn/settle-timeout): the timeout with the loop's live counts
   and run id, or, when the loop finished in the same instant and the abort
   was a no-op, that real result. Other results pass through."
  [loop result]
  (if (:timeout result)
    (let [counted (spawn/with-live-counts result (agentic/cost loop))
          ended   (end-loop! loop {:termination :timeout
                                   :error       (spawn/timeout-message (:turns counted))})]
      (spawn/settle-timeout counted (:result ended)))
    result))

(defn- with-delivery
  "A :spawn/completed `payload` with delivery evidence of the ling's written
   worktrees (falling back to `cwd`) and any :no-deliverable verdict. Any
   other payload passes. Never throws."
  [ling-id cwd payload]
  (let [dirs (worked/take! ling-id)]
    (dev/attach (dev/git-evidence) cwd payload dirs)))

(defn- announce-exit!
  "Emit the canonical completion/failure event for RESULT, the end of LOOP's
   run, through EMIT-COMPLETED! / EMIT-FAILED!, and update the slave status
   unless the run was killed (the killer owns the slave row). The finished
   run is recorded as LOOP's (finished/record-run!). A completion carries the
   delivery evidence of the ling's :cwd (in IDS). Returns the event type.
   Failed exits also carry the classified reason into the status transition."
  [ling-id loop result ids emit-completed! emit-failed!]
  (let [{:keys [event-type payload]} (spawn/spawn-event-payload ling-id result ids)]
    (finished/record-run! ling-id loop (spawn/finished-run result ids (:cwd ids)))
    (case event-type
      :spawn/failed    (do (worked/forget! ling-id) (emit-failed! payload))
      :spawn/completed (emit-completed! (with-delivery ling-id (:cwd ids) payload)))
    (when-not (spawn/killed? result)
      (update-slave-status! ling-id (if (= :spawn/failed event-type)
                                      :error
                                      (spawn/classify-spawn-status result)) result))
    event-type))

(defn- monitor-spawn-completion!
  "Effectful (L2) shell: collect the agentic-loop response, classify the
   outcome via `spawn/spawn-event-payload` (pure), emit the canonical
   spawn-completed / spawn-failed event, and update the slave status in
   DataScript. Runs in a future — caller does not block.

   Without this, spawn+task headless lings would stay :working forever
   because nobody reads result-promise or updates DS status (the
   dispatch! path has its own monitor).

   A run ends itself at the end of its time lease. It is cut from here only
   past its hard limit (hive-agent.loop.hard-limit; `time-limits`).

   On every terminal path (completed, failed, exception) eagerly deregisters
   the now-finished session from `sessions` so its transcript/result and
   captured llm-fn/tool closures are released immediately, instead of
   lingering until the 5m grace reconcile! or the 2h TTL backstop."
  [ling-id loop limits sessions ids]
  (future
    (try
      (let [result (settle-timeout! loop (hard-limit/collect! loop limits))
            event  (announce-exit! ling-id loop result ids
                                   loop-events/spawn-completed! loop-events/spawn-failed!)]
        (log/info "[adapter] Spawn+task loop ended"
                  {:ling-id    ling-id
                   :event      event
                   :turns      (:turns result)
                   :tool-calls (:tool-calls-made result)
                   :error      (:error-message result)}))
      (catch Throwable t
        (let [err-msg (str "Monitor exception: " (ex-message t))]
          (finished/record-run! ling-id loop (spawn/finished-run {:error true} ids (:cwd ids)))
          (worked/forget! ling-id)
          (log/error t "[adapter] Spawn+task completion monitor failed"
                     {:ling-id ling-id})
          (loop-events/spawn-failed!
           (:payload (spawn/spawn-event-payload
                      ling-id {:error true :error/type :monitor-failed
                               :error-message err-msg :result err-msg} ids)))
          (update-slave-status! ling-id :error)))
      ;; Eager reclaim: a completed/failed loop is already terminal, so drop it
      ;; from the registry now (plain dissoc — no abort, the loop is not live)
      ;; rather than waiting for reconcile!/TTL. Runs on completed, failed, AND
      ;; exception paths via finally.
      (finally
        (when (and (liveness/await-exit! loop liveness/default-exit-wait-ms)
                   (identical? loop (sreg/find-session sessions ling-id)))
          (sreg/deregister! sessions ling-id))))))

(def default-first-turn-grace-ms
  "How long a spawn that carries a task waits for its first LLM call to be
   refused before it reports the ling as spawned. A spawn ctx or opts
   :first-turn-grace-ms overrides it; 0 turns the watch off."
  3000)

(defn- first-turn-failure
  "Watch a just-started LOOP for at most GRACE-MS and return the
   `spawn/first-turn-refusal` of a run that already failed, else nil. Stops
   early once the loop is terminal or has finished its first turn. Reads
   session-state and the IResultSnapshot (never the consuming collect port),
   so the completion monitor still collects the same result. A GRACE-MS of
   zero or less skips the watch."
  [ling-id loop grace-ms]
  (when (and (number? grace-ms) (pos? grace-ms))
    (let [deadline (+ (System/currentTimeMillis) (long grace-ms))
          result   (fn [] (when (satisfies? snapshot/IResultSnapshot loop)
                            (snapshot/last-result loop)))]
      (clojure.core/loop []
        (let [state (adt-case ss/AgentSessionState (agentic/session-state loop)
                      :session/idle    :live
                      :session/running :live
                      :session/done    :done
                      :session/errored :errored
                      :session/aborted :done)
              late? (>= (System/currentTimeMillis) deadline)]
          (cond
            ;; A permanent-rail refusal (404 model) can end the session as
            ;; :done rather than :errored, so every terminal state consults
            ;; the result; first-turn-refusal is nil for a healthy result.
            ;; The session can turn terminal a moment before its result is
            ;; delivered, so a terminal session with no result yet is
            ;; re-read until the deadline.
            (#{:errored :done} state)
            (if-let [r (result)]
              (spawn/first-turn-refusal ling-id r)
              (when-not late? (Thread/sleep 20) (recur)))

            ;; A second turn means the first LLM call answered.
            (or (> (long (or (:turns (agentic/cost loop)) 0)) 1)
                late?)
            nil

            :else (do (Thread/sleep 20) (recur))))))))

(defn- terminal-loop?
  "True when LOOP's session has ended (done, errored or aborted)."
  [loop]
  (adt-case ss/AgentSessionState (agentic/session-state loop)
    :session/idle    false
    :session/running false
    :session/done    true
    :session/errored true
    :session/aborted true))

(defn- ended-run
  "The finished run a dispatch to LING-ID is refused for, else nil. nil while
   a run of the ling is live anywhere in the process (run-guard) or its
   registered loop OWN is idle or running. A run that ended cleanly
   (completed or stopped by a limit) or by a deliberate kill is refused; a
   run that ended involuntarily (spawn/recyclable-end?: a crash, a timeout,
   empty replies, a session-registry eviction, a self-abort) is not, and
   neither is an errored OWN: a dispatch restarts those. The run is read
   from its finished-run record, else from a terminal OWN's last result
   (`run-record`). A done or aborted OWN with neither is waited for, up to
   WAIT-MS, and judged once its end is known; when it is still unknown the
   answer is {:finalizing {:run <run token> :wait-ms WAIT-MS}}, refused as
   the retryable :ling/run-finalizing."
  [ling-id own wait-ms]
  (when-not (run-guard/live ling-id)
    (let [own-ended? (and own (terminal-loop? own))
          errored?   (and own-ended?
                          (= :session/errored (:adt/variant (agentic/session-state own))))
          rec        (cond
                       (not own-ended?) (finished/lookup ling-id)
                       errored?         (run-record ling-id own)
                       :else            (await-run-record ling-id own wait-ms))]
      (cond
        rec (when-not (spawn/recyclable-end? rec) rec)
        (and own-ended? (not errored?)) {:finalizing {:run     (finished/run-of own)
                                                      :wait-ms wait-ms}}
        :else nil))))

(defn- dispatch-refusal
  "The finished-run refusal of a dispatch to LING-ID whose run ENDED, with
   the parent the dispatch IDS name, the spawner recorded at spawn
   (finished/owner) and CWD filled in where the record lacks them.
   {:message :data}."
  [ling-id ended ids cwd]
  (spawn/finished-run-refusal
   ling-id (merge {:parent-id (or (:parent-id ids) (finished/owner ling-id))
                   :cwd       cwd}
                  (into {} (remove (comp nil? val)) ended))))

(defn- restore-ended-status!
  "Set LING-ID's slave row back to the status a refused dispatch's DATA
   names (spawn/ended-slave-status): :error after a failed end, :idle after
   a clean one. After a deliberate kill DATA names none and nothing is
   written: the killer owns the row."
  [ling-id data]
  (when-some [status (:slave-status data)]
    (update-slave-status! ling-id status)))

(defn- refused-late!
  "A dispatch whose check passed but whose loop ended before it was stepped
   (step-agentic-loop! answered {:refused ENDED}): nothing was started. The
   caller already had {:dispatched true}, so the refusal is announced as a
   failed dispatch carrying the refusal text, and the slave row is set back
   to the ended run's status (`restore-ended-status!`). The finished-run
   record is left as it is."
  [ling-id ended ids cwd]
  (let [{:keys [message data]} (dispatch-refusal ling-id ended ids cwd)]
    (log/warn "[adapter] Dispatch refused: run ended before it was stepped"
              {:ling-id ling-id :run-id (:run-id data)})
    (loop-events/dispatch-failed!
     (:payload (spawn/spawn-event-payload
                ling-id {:error true :error/type :ling/run-finished
                         :error-message message :result message}
                ids)))
    (restore-ended-status! ling-id data)))

(defn- finalizing-refusal
  "The retryable :ling/run-finalizing refusal of a dispatch to LING-ID whose
   run's end was still unknown after the bounded wait. FINALIZING is
   {:run :wait-ms}. {:message :data}."
  [ling-id finalizing ids cwd]
  (spawn/run-finalizing-refusal
   ling-id (assoc finalizing
                  :parent-id (or (:parent-id ids) (finished/owner ling-id))
                  :cwd       cwd)))

(defn- finalizing-late!
  "A dispatch whose check passed but whose loop was ending, with its end
   still unknown after the bounded wait (step-agentic-loop! answered
   {:finalizing ...}): nothing was started. Announced as a failed dispatch
   of :error/type :ling/run-finalizing, which the caller may retry. No slave
   status is written: the ending run's own end announces and writes it."
  [ling-id finalizing ids cwd]
  (let [{:keys [message data]} (finalizing-refusal ling-id finalizing ids cwd)]
    (log/warn "[adapter] Dispatch refused: run still finalizing"
              {:ling-id ling-id :run (:run data)})
    (loop-events/dispatch-failed!
     (:payload (spawn/spawn-event-payload
                ling-id {:error true :error/type :ling/run-finalizing
                         :retryable? true
                         :error-message message :result message}
                ids)))))

(defn- terminal-session?
  "Whether LOOP's session may be reclaimed by the registry."
  [loop]
  (adt-case ss/AgentSessionState (agentic/session-state loop)
    :session/idle    false
    :session/running false
    :session/done    true
    :session/errored true
    :session/aborted (not (liveness/still-running? loop))))

(defn- backend-session-registry
  "Build the bounded session registry owned by one backend."
  [backend-id shared-sessions?]
  ((if shared-sessions?
     (partial session-registries/shared-session-registry backend-id)
     sreg/make-session-registry)
   {:terminal?-fn terminal-session?
    ;; Registry owns teardown of evicted NON-terminal loops:
    ;; abort! cancels the per-ling future, release closes its
    ;; channels (registered via make-transparent-loop-factory).
    ;; :session-registry is not a deliberate killer
    ;; (exit-signal/deliberate-killers): the eviction is
    ;; announced as an :error (:error/type :evicted), so the
    ;; coordinator hears its ling died.
    :abort-fn   (fn [loop] (end-loop! loop {:killed-by :session-registry}))
    :release-fn (fn [ling-id] (resources/release-ling-resources! ling-id))
    :name (name backend-id)}))

(defn- reject-respawn!
  "Refuse CTX's spawn when its name is live or has a terminal run."
  [backend-id ctx opts]
  (when-let [{:keys [message data]}
             (spawn/respawn-refusal (:id ctx)
                                    (some? (run-guard/live (:id ctx)))
                                    (finished/lookup (:id ctx))
                                    (:parent-id (spawn/ling-scope ctx opts)))]
    (log/warn "[adapter] Spawn refused: name in use" {:backend backend-id :ling-id (:id ctx)
                                                       :error (:error data)})
    (throw (ex-info message (assoc data :backend backend-id)))))

(defn- with-default-effort
  "OPTS with the operator's default ling effort ([:agent-defaults :ling
   :effort]) attached as :default-effort when neither the spawn ctx nor the
   spawn opts names a level. A spawn that names an effort keeps it; with no
   config key OPTS is unchanged, so the provider default
   ([:services :agent :reasoning <wire>]) still decides."
  [ctx opts]
  (if (or (some? (:effort ctx)) (some? (:effort opts)))
    opts
    (if-let [e (config/resolve-agent-default-effort)]
      (assoc opts :default-effort e)
      opts)))

(defn- time-limits
  "The host's time lease for a run that names none, and the ceiling of any run
   (spawn/with-time-lease, hard-limit/collect!)."
  []
  {:lease-ms   (config/resolve-headless-spawn-timeout-ms)
   :ceiling-ms (config/resolve-ling-time-ceiling-ms)})

(defn- spawn-config
  "The config a run of CTX with OPTS starts on, time lease included."
  [ctx opts]
  (spawn/with-time-lease
   (spawn/build-spawn-config ctx (with-default-effort ctx opts)
                             (config/resolve-default-fallback-models))
   (time-limits)))

(defn- spawn-session-plan
  "Resolve the session, task and config a spawn will use."
  [loop-factory-fn ctx opts]
  (let [ling-id (:id ctx)
        ;; A spawn that carries a task starts a run with no host
        ;; dispatch, so nothing recorded its task id: collect answered
        ;; unknown id while it ran and after. The id is minted and
        ;; registered BEFORE the run starts, and rides in the config
        ;; and the monitor ids so the completion is journaled under it.
        task-id (spawn/spawn-task-id ling-id ctx opts (System/currentTimeMillis))
        opts    (cond-> opts task-id (assoc :task-id task-id))
        config  (spawn-config ctx opts)]
    ;; Each run's genome (lease, context, :tool-output, presets, card) reaches
    ;; any host sink before the run mints its run-id.
    (observe/notify-spawn! {:agent-id ling-id :config config})
    {:ling-id ling-id :task-id task-id :ctx ctx :opts opts :config config
     :loop (loop-factory-fn ling-id config)}))

(defn- reject-failed-first-turn!
  "Fail loudly when a spawned task's first model call is refused."
  [backend-id ling-id loop ctx opts]
  ;; Fail loudly: a run whose first LLM call was already refused
  ;; (unknown model, 404 route, 401 token) refuses the spawn with
  ;; its classified cause instead of reporting a live ling. The
  ;; monitor above still announces the failure on the event rail.
  (when-let [{:keys [message data]}
             (first-turn-failure ling-id loop
                                 (or (:first-turn-grace-ms opts)
                                     (:first-turn-grace-ms ctx)
                                     default-first-turn-grace-ms))]
    (log/warn "[adapter] Spawn refused: first turn failed"
              {:backend backend-id :ling-id ling-id
               :error/type (:error/type data)})
    (throw (ex-info message (assoc data :backend backend-id)))))

(defn- start-spawn-task!
  "Start and monitor a spawn that carries its first task."
  [{:keys [backend-id ling-id task-id ctx opts config loop]} sessions]
  (register-spawn-task! ling-id task-id (:task config))
  ;; The registration stands only with a started run: a start
  ;; that throws leaves no monitor to end the id.
  (try
    (start-run! ling-id loop {})
    (catch Throwable e
      ;; A refused start means another run is live and may
      ;; serve this id: its own end reports it.
      (when-not (::start-refused (ex-data e))
        (fail-spawn-task! ling-id task-id e))
      (throw e)))
  (monitor-spawn-completion!
   ling-id loop (time-limits) sessions
   (merge (spawn/ling-scope ctx opts)
          (spawn/task-ids ctx opts)
          {:run-id (:run-id opts) :cwd (:cwd config)}))
  (reject-failed-first-turn! backend-id ling-id loop ctx opts))

(defn- hold-to-continued-run!
  "Before the loop of a spawn that resumes a run is built: refuse a run that no
   longer fits its model (hive-agent.loop.run-context), and hold the spawn to the
   bounds the run recorded. Throws when it cannot be (hive-agent.loop.run-bounds);
   the row the host wrote for the ling is then removed, or it would count as a
   live child of its parent."
  [ctx opts]
  (let [resume (or (:resume ctx) (:resume opts))]
    (when (:run-id resume)
      (try
        (let [store (config/resolve-chat-point-store)]
          (run-context/refuse-full! store resume (select-keys ctx [:model :provider])
                                    (config/resolve-resume-max-context-share))
          (run-bounds/hold-successor! (:id ctx) store resume))
        (catch Throwable refused
          (run-bounds/drop-row! (:id ctx))
          (throw refused))))))

(defn- spawn-session!
  "Create and register a session, starting its initial task when present."
  [{:keys [backend-id loop-factory-fn sessions]} ctx opts]
  (spawn-budget/check! (config/resolve-spawn-budget))
  (reject-respawn! backend-id ctx opts)
  (hold-to-continued-run! ctx opts)
  (finished/forget! (:id ctx))
  ;; The host's dispatch paths carry no parent, so the spawner is kept
  ;; here for the record a dispatched run leaves when it ends.
  (finished/own! (:id ctx) (:parent-id (spawn/ling-scope ctx opts)))
  (let [{:keys [ling-id config] :as plan}
        (spawn-session-plan loop-factory-fn ctx opts)]
    (when (:task config)
      (start-spawn-task! (assoc plan :backend-id backend-id) sessions))
    (sreg/register! sessions ling-id (:loop plan))
    (log/info "[adapter] Spawned agentic loop"
              {:backend backend-id :ling-id ling-id})
    ling-id))

(defn- backend-session-status
  "Project LOOP's session state onto the headless status vocabulary."
  [loop]
  (adt-case ss/AgentSessionState (agentic/session-state loop)
    :session/idle :idle
    :session/running :running
    :session/done :done
    :session/errored :error
    :session/aborted (if (liveness/still-running? loop) :aborting :killed)))

(defn- session-failure-details
  "Read the terminal error snapshot, projecting its HTTP status separately."
  [loop status]
  (when (and (= :error status) (satisfies? snapshot/IResultSnapshot loop))
    (when-let [reason (spawn/failure-reason (snapshot/last-result loop))]
      (cond-> (dissoc reason :status)
        (:status reason) (assoc :status-code (:status reason))))))

(defn- session-status-snapshot
  "Build the externally visible status of one registered session."
  [backend-id ling-id loop]
  (let [{:keys [total-cost-usd turns last-progress-at effort]} (agentic/cost loop)
        status (backend-session-status loop)]
    (merge {:slave/id ling-id :slave/status status
            :cost-usd total-cost-usd :turns turns :backend backend-id
            :liveness-age-ms (spawn/liveness-age-ms (System/currentTimeMillis) last-progress-at)}
           (when effort {:effort effort})
           (session-failure-details loop status))))

(defn- backend-status
  "Answer the status of CTX's registered session, or nil when absent."
  [{:keys [backend-id sessions]} ctx _ds-status]
  (let [ling-id (:id ctx)]
    (if-let [loop (sreg/find-session sessions ling-id)]
      (session-status-snapshot backend-id ling-id loop)
      nil)))

(defn- end-backend-sessions!
  "End both the registry's session and the process-wide live claim."
  [sessions ling-id]
  (let [registered (sreg/find-session sessions ling-id)]
    (assoc (liveness/end-ling! registered (run-guard/live ling-id)
                               #(end-loop! % {:killed-by :coordinator}))
           :registered registered)))

(defn- pending-kill!
  "Keep an aborting session registered so a later kill can finish it."
  [backend-id sessions ling-id registered running results]
  (when-not (identical? running registered)
    (sreg/register! sessions ling-id running))
  (log/warn "[adapter] Kill requested; loop still finishing its turn"
            {:backend backend-id :ling-id ling-id})
  (liveness/kill-answer ling-id results running))

(defn- finish-kill!
  "Forget the ended session and its now-disarmed inbox state."
  [backend-id sessions ling-id results]
  (sreg/deregister! sessions ling-id)
  ;; The host disarms the ling's NATS inbox on kill, so no
  ;; redelivery can follow: its dedup memory goes too.
  (nats-inbox/forget! ling-id)
  (inbox-order/forget! ling-id)
  (log/info "[adapter] Killed agentic loop" {:backend backend-id :ling-id ling-id})
  (liveness/kill-answer ling-id results nil))

(defn- kill-session!
  "Kill CTX's registered and live sessions without losing an aborting run."
  [{:keys [backend-id sessions]} ctx]
  ;; Both loops that can hold the id are ended: this registry's and the
  ;; process-wide live claim (a wave- or door-spawned run this registry
  ;; does not see). A loop still finishing its turn stays registered as
  ;; :aborting so a retried kill finds it (hive-agent.loop.liveness).
  (let [ling-id (:id ctx)
        {:keys [targets results running registered]} (end-backend-sessions! sessions ling-id)]
    (finished/drop-run-lock! ling-id)
    (cond
      (empty? targets)
      {:killed? false :id ling-id :reason :not-found}

      running
      (pending-kill! backend-id sessions ling-id registered running results)

      :else
      (finish-kill! backend-id sessions ling-id results))))

(defn interrupt-message
  "What an interrupt of LING-ID did, said plainly: the bb loop has no seam to
   cancel one in-flight tool call or turn and keep running (its tool calls
   run on the run's own thread, and abort! is the only cancel), so an
   interrupt ENDS the run. an earlier bug report: the tool said
   it interrupted the current query, and a follow-up dispatch then answered
   'Agent not found'. Pure."
  [ling-id]
  (str "interrupt ends the run of " ling-id " (a hive-agent ling cannot cancel "
       "only its in-flight tool call or turn); it does not stay alive for the "
       "next dispatch. To steer it, spawn with resume={run_id} and the new "
       "instruction as the prompt."))

(defn- interrupt-session!
  "Interrupt all sessions for CTX and report whether any is still aborting.
   An interrupt ENDS the run (interrupt-message): the answer carries
   :ends-run? true and says so."
  [{:keys [sessions]} ctx]
  (let [ling-id (:id ctx)
        {:keys [targets results running]} (end-backend-sessions! sessions ling-id)]
    (if (empty? targets)
      {:success? false :ling-id ling-id :reason :not-found}
      (cond-> {:success? (every? #(:aborted? % true) results) :ling-id ling-id
               :ends-run? true :message (interrupt-message ling-id)}
        running (assoc :state :aborting)))))

(defn- dispatch-context
  "Resolve the turn identifiers, timeout and config for one dispatch."
  [ctx task-opts]
  (let [ling-id (:id ctx)]
    {:ling-id ling-id
     :task-id (:task-id task-opts)
     :ids (merge (spawn/ling-scope ctx task-opts)
                 (spawn/task-ids nil task-opts)
                 {:run-id (:run-id task-opts)})
     :timeout-ms (or (:timeout-ms task-opts)
                     (config/resolve-headless-dispatch-timeout-ms))
     :config-fn #(spawn-config ctx task-opts)
     ;; The ling's current run when this dispatch judges it: a
     ;; start is decided against it (step-agentic-loop!), so a run
     ;; another dispatch began since is judged, not overrun.
     :seen-token (finished/current-run ling-id)}))

(defn- reject-ended-dispatch!
  "Refuse a dispatch to a cleanly ended or deliberately killed run."
  [backend-id sessions ctx task-opts ids]
  ;; A message to a ling whose run ended cleanly or by a
  ;; deliberate kill never starts a new run under its name in
  ;; its worktree: it is refused, naming the run and the resume
  ;; path. The host may already have marked the row :working, so
  ;; it is set back to the ended run's status (none after a
  ;; deliberate kill) before the refusal is thrown.
  ;; A run whose end is not known yet (the finish-run! window) is
  ;; not waited for here: this runs on the caller's thread (the
  ;; MCP request of `ss reply` / `agent dispatch`), so the check
  ;; reads only what is already known (wait 0). The bounded wait
  ;; runs in the dispatch future instead (step-agentic-loop!'s
  ;; after-end): the run is then judged by its end, or refused as
  ;; the retryable :ling/run-finalizing (finalizing-late!),
  ;; writing no status: its own end writes the row.
  (let [ling-id (:id ctx)]
    (when-let [ended (ended-run ling-id (sreg/find-session sessions ling-id) 0)]
      (if (:finalizing ended)
        (log/info "[adapter] Dispatch to a finalizing run: judged in the dispatch future"
                  {:backend backend-id :ling-id ling-id :task-id (:task-id task-opts)})
        (let [{:keys [message data]} (dispatch-refusal ling-id ended ids (:cwd ctx))]
          (log/warn "[adapter] Dispatch refused: run finished"
                    {:backend backend-id :ling-id ling-id :run-id (:run-id data)})
          (restore-ended-status! ling-id data)
          (throw (ex-info message (assoc data :backend backend-id))))))))

(defn- dispatch-session
  "Adopt a live run, reuse a registered session, or build a replacement."
  [{:keys [backend-id loop-factory-fn sessions]} ling-id config-fn]
  ;; A loop live under this id (here, in another backend
  ;; instance, or behind a stale ended registry row) is the
  ;; ling's run: it is adopted, never shadowed by a second
  ;; loop (run-guard). The live claim is read first, so an
  ;; ended row in this registry cannot recycle past it.
  (or (when-let [live (run-guard/live ling-id)]
        (when-not (identical? live (sreg/find-session sessions ling-id))
          (sreg/register! sessions ling-id live))
        live)
      (sreg/find-session sessions ling-id)
      (let [new-loop (loop-factory-fn ling-id (config-fn))]
        (sreg/register! sessions ling-id new-loop)
        (log/info "[adapter] Recycled session on dispatch miss"
                  {:backend backend-id :ling-id ling-id})
        new-loop)))

(defn- retry-token
  "The run token the retry must judge, after FIRST-STEP's self-abort."
  [ling-id first-step]
  (when (and (r/ok? first-step) (spawn/retryable-abort? (:ok first-step)))
    (or (finished/run-of (run-loop-of (:ok first-step) nil))
        (finished/current-run ling-id))))

(defn- turn-step
  "Run one ordered turn attempt with the supplied run judgment token."
  [backend loop task-opts {:keys [ling-id timeout-ms config-fn]} retry? token]
  (let [{:keys [loop-factory-fn sessions]} backend
        step #(step-agentic-loop! loop task-opts timeout-ms
                                  sessions ling-id loop-factory-fn config-fn retry? token)
        ordered #(ordered-step ling-id task-opts step)]
    (try-step (if retry? step ordered))))

(defn- run-turn!
  "Run a dispatch turn, retrying only an abort with no tool side effects."
  [backend loop task-opts {:keys [ling-id seen-token] :as turn}]
  (let [first-step (turn-step backend loop task-opts turn false seen-token)
        retry? (and (r/ok? first-step)
                    (spawn/retryable-abort? (:ok first-step)))
        _ (when retry?
            (log/warn "[adapter] Retrying abort with no tool side effects"
                      {:ling-id ling-id :task-id (:task-id task-opts)}))
        ;; The token improves the retry's run judgment when available; a
        ;; legacy in-loop delivery or adopted loop may have no token at all.
        token (when retry? (retry-token ling-id first-step))]
    (if retry?
      (turn-step backend loop task-opts turn true token)
      first-step)))

(defn- collect-turn-result
  "Keep collecting the same run after a wait deadline; never resend its task.
   It is ended past its hard limit, as a spawned run is
   (`monitor-spawn-completion!`); one that keeps no lease, past the ceiling."
  [ling-id initial live ids]
  (if (:timeout initial)
    (let [limits (time-limits)]
      (loop-events/dispatch-timed-out!
       (merge ids {:agent-id ling-id}
              (select-keys (agentic/cost live) [:turns :tool-calls])))
      (settle-timeout! live (hard-limit/collect! live (assoc limits :lease-ms (:ceiling-ms limits)))))
    initial))

(defn- publish-dispatch-exit!
  "Emit one canonical dispatch completion or failure and update its status."
  [ling-id live result {:keys [event-type payload]} cwd]
  (case event-type
    :spawn/completed
    (loop-events/dispatch-completed!
     (with-delivery ling-id (or cwd (get-in live [:config :cwd])) payload))

    :spawn/failed
    (do (worked/forget! ling-id)
        (loop-events/dispatch-failed! payload)
        (when-not (spawn/killed? result)
          (update-slave-status! ling-id :error result)))))

(defn- announce-dispatch-exit!
  "Publish the completed or failed result of a returned agentic run."
  [ling-id loop initial {:keys [ids]} cwd]
  ;; The loop RETURNED, which says nothing about whether it
  ;; succeeded: a loop that ended on its error rail returns a
  ;; result-map carrying :error. Classify it exactly as the
  ;; spawn+task monitor does, so that member is announced as a
  ;; failure (dispatch-failed, slave :error) and not as a
  ;; completion that happens to carry an :error key.
  ;; Every collect answer is tagged with the loop that ran it,
  ;; so the run is recorded and costed from that loop, never
  ;; from one a later dispatch registered since.
  (let [live (run-loop-of initial loop)
        result (spawn/with-live-counts
                (collect-turn-result ling-id initial live ids)
                (agentic/cost live))
        event (spawn/spawn-event-payload ling-id result ids)]
    (finished/record-run! ling-id live (spawn/finished-run result ids cwd))
    (publish-dispatch-exit! ling-id live result event cwd)))

(defn- announce-failed-step!
  "Publish a failed turn step; only exceptions before a run begin record an end."
  [ling-id step-result {:keys [ids task-id]} cwd start-refused?]
  (let [failure (spawn/dispatch-failure step-result)
        payload (:payload (spawn/spawn-event-payload ling-id failure ids))]
    (when start-refused?
      ;; The start was refused (run-guard: another loop's run of
      ;; this ling is live). No run began, so no end is recorded
      ;; and no status is written: the live run owns both. The
      ;; caller hears that its dispatch failed.
      (log/warn "[adapter] Dispatch refused: start refused"
                {:ling-id ling-id :task-id task-id
                 :error-message (:error-message failure)}))
    (when-not start-refused?
      (finished/record! ling-id (spawn/finished-run failure ids cwd))
      (worked/forget! ling-id))
    (loop-events/dispatch-failed! payload)
    (when-not start-refused?
      (update-slave-status! ling-id :error failure))))

(defn- route-turn-result!
  "Route a turn result to queueing, refusal, finalization or exit handling."
  [ling-id loop step-result {:keys [ids] :as turn} cwd]
  (cond
    ;; Delivered into the running loop's inbox: that run's own
    ;; monitor announces its exit, so this dispatch announces
    ;; nothing and starts nothing.
    (and (r/ok? step-result) (:queued (:ok step-result)))
    (log/info "[adapter] Dispatch queued into the running loop"
              {:ling-id ling-id :task-id (:task-id turn)})

    ;; The run ended between the check above and this step:
    ;; nothing was started.
    (and (r/ok? step-result) (:refused (:ok step-result)))
    (refused-late! ling-id (:refused (:ok step-result)) ids cwd)

    ;; The run was ending and its end was still unknown after
    ;; the bounded wait: nothing was started, and the dispatch
    ;; is refused as retryable.
    (and (r/ok? step-result) (:finalizing (:ok step-result)))
    (finalizing-late! ling-id (:finalizing (:ok step-result)) ids cwd)

    (r/ok? step-result)
    (announce-dispatch-exit! ling-id loop (:ok step-result) turn cwd)

    :else
    (announce-failed-step! ling-id step-result turn cwd (::start-refused step-result))))

(defn- dispatch-turn!
  "Dispatch one turn asynchronously, recycling only involuntarily ended runs."
  [{:keys [backend-id sessions] :as backend} ctx task-opts]
  ;; Async: returns immediately, publishes result to event-journal on completion.
  ;; Concurrent model: fire-and-forget future — coordination via shared atom journal.
  ;; Recycle-on-miss: an evicted/reconciled session, or a run that ended
  ;; involuntarily (spawn/recyclable-end?: an eviction, a crash, a timeout,
  ;; empty replies, a self-abort), is re-created from the ling's own config
  ;; and started with the task. A run that ended cleanly or by a deliberate
  ;; kill is refused: this throws spawn/finished-run-refusal.
  (let [{:keys [ling-id task-id ids] :as turn} (dispatch-context ctx task-opts)]
    (reject-ended-dispatch! backend-id sessions ctx task-opts ids)
    (let [loop (dispatch-session backend ling-id (:config-fn turn))]
      (future (route-turn-result! ling-id loop (run-turn! backend loop task-opts turn)
                                  turn (:cwd ctx))))
    (log/info "[adapter] Dispatch async started" {:ling-id ling-id :task-id task-id})
    {:dispatched true :task-id task-id}))

(defn make-agentic-loop-backend
  "Create an IHeadlessBackend from an IAgenticLoop factory.

   Arguments:
     loop-factory-fn — (fn [ling-id config] -> IAgenticLoop)
     backend-id      — keyword (:hive-agent, :claude-sdk-loop, etc.)
     capabilities    — set of :cap/* keywords

   Returns: reify implementing IHeadlessBackend + IHeadlessCapabilities.
   Maintains an internal bounded, self-reconciling session registry mapping
   ling-id -> IAgenticLoop (hive-agent.loop.session-registry): LRU + TTL cap
   plus a terminal-state liveness sweep, so abandoned sessions can no longer
   leak the heap. A dispatch to a ling whose run ended involuntarily (a
   session-registry eviction, a crash, a timeout, empty replies, a
   self-abort: spawn/recyclable-end?) or whose row was reconciled away
   recycles it into a new run built from its own config. A dispatch to a
   ling whose run ended cleanly or by a deliberate kill is refused with
   spawn/finished-run-refusal.

   Stratification:
     L1 calculations live in `hive-agent.loop.spawn` (config build,
     kg-compress resolution, status classification, event payload).
     L2 effects (factory invoke, agentic/start!, monitor future,
     event emission, status writes, log) live in the named boundary
     functions below; this constructor only assembles their collaborators."
  [loop-factory-fn backend-id capabilities & {:keys [shared-sessions?]}]
  (let [backend {:backend-id backend-id
                 :loop-factory-fn loop-factory-fn
                 :sessions (backend-session-registry backend-id shared-sessions?)}]
    (reify
      headless/IHeadlessBackend
      (headless-id [_this] backend-id)
      (headless-spawn! [_this ctx opts] (spawn-session! backend ctx opts))
      (headless-dispatch! [_this ctx task-opts] (dispatch-turn! backend ctx task-opts))
      (headless-status [_this ctx ds-status] (backend-status backend ctx ds-status))
      (headless-kill! [_this ctx] (kill-session! backend ctx))
      (headless-interrupt! [_this ctx] (interrupt-session! backend ctx))

      headless/IHeadlessCapabilities
      (declared-capabilities [_this] capabilities))))

;; =============================================================================
;; Convenience: Pre-built backends
;; =============================================================================

(defn make-bb-backend
  "Create an IHeadlessBackend for the bb-ling kernel (run-bb-ling).
   Requires hive-agent.loop.bb-agentic on the classpath.

   Default backend for hive-agent: bb-ling avoids spawning a full JVM
   per ling, the only feasible option under typical RAM budgets.
   TransparentAgenticLoop remains available via make-transparent-backend
   for opt-in JVM-resident lings.

   Returns: IHeadlessBackend instance, or nil if bb-agentic ns not loadable."
  []
  (try
    (require 'hive-agent.loop.bb-agentic 'hive-agent.init)
    ((requiring-resolve 'hive-agent.events.handlers/register-all!))
    (let [factory-fn (resolve 'hive-agent.loop.bb-agentic/make-bb-loop-factory)
          router-fn  (resolve 'hive-agent.init/start-llm-router!)
          router     (when router-fn (router-fn))
          factory    ((deref factory-fn) {:provider router})]
      (when (nil? router)
        (log/warn "[adapter] bb-backend: LLMRouter unavailable — bb-ling will fall through to stub llm-fn until a :provider is injected per spawn."))
      (make-agentic-loop-backend
       factory
       :hive-agent
       #{:cap/streaming :cap/multi-turn :cap/cost-tracking :cap/transcript}
       :shared-sessions? true))
    (catch Exception e
      (log/warn "[adapter] Could not create bb backend"
                {:error (ex-message e)})
      nil)))
