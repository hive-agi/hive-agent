;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.tools.agent.kill (hive-mcp).

(ns hive-agent.swarm.tools.agent.kill
  "`agent kill` and `agent kill-batch`: terminate lings with cross-project
   ownership checks and, by default, structured cancellation of the subtree.

   Stratified:
     L1  hive-agent.swarm.kill-tree   pure plan (leaves first, cycle-safe)
     L2  this ns, pure parts          ownership rule, report shaping
     L3  this ns, effects            the KillHost: registry reads and the
                                     actual kill, reached late through the
                                     host so hive-agent keeps no compile-time
                                     dependency on hive-mcp.

   A kill ends the agent's run loop BEFORE unregistering it: abort! on the
   run-guard holder, a bounded wait for the loop thread to return, and only
   then the host kill that removes the registry row.

   Every handler has a starred twin taking the KillHost explicitly, which is
   the seam tests stub."
  (:require [hive-agent.swarm.kill-tree :as kill-tree]
            [hive-agent.swarm.response :refer [mcp-error mcp-json]]
            [taoensso.timbre :as log]
            [hive-agent.swarm.run-facts :as run-facts]
            [hive-agent.swarm.reap-effect :as reap-effect]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.liveness :as liveness]
            [hive-contracts.agent.ports :as agentic]))

;; =============================================================================
;; KillHost: the effects the verb needs, as a map of fns
;; =============================================================================
;;
;; {:get-slave      (fn [id]) -> slave row or nil
;;  :all-slaves     (fn [])   -> every slave row, stale ones included
;;  :project-of-dir (fn [dir]) -> project id or nil
;;  :kill-ling!     (fn [id row]) -> {:killed? bool ...}
;;  :kill-via-editor! (fn [id]) -> {:killed? true ...} or nil
;;  :run-for-agent  (fn [id]) -> run id owning the agent's child JVMs, or nil
;;  :reap-run!      (fn [run-id]) -> seq of reaped processes}
;;
;; Every key is required: kill-one! calls each one unguarded. One optional:
;;  :note-pulse!    (fn [id outcome]) tells the pulse :aborting or :aborted

(defn- rr
  "requiring-resolve or nil. Never throws."
  [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn- call-host
  "Apply the host var SYM to ARGS; throws ex-info when the host lacks it."
  [sym & args]
  (if-let [f (rr sym)]
    (apply f args)
    (throw (ex-info (str "agent kill: host function unavailable: " sym)
                    {:sym sym}))))

(defn- host-kill-ling!
  "Kill a registered ling through the host's IAgent: rebuild the ling from its
   row, then kill! it. Wave roots and members use the wave's own backend,
   rather than a second headless adapter with a different session registry."
  [agent-id row]
  (if-let [wave-id (when-let [find-wave (rr 'hive-agent.swarm.ling-wave/registered-wave-id)]
                     (find-wave agent-id))]
    (if (= agent-id wave-id)
      (call-host 'hive-agent.swarm.ling-wave/kill-registered-wave! agent-id)
      (call-host 'hive-agent.swarm.ling-wave/kill-registered-member! agent-id))
    (let [ling (call-host 'hive-mcp.agent.ling/->ling agent-id
                          {:cwd        (:slave/cwd row)
                           :presets    (:slave/presets row)
                           :project-id (:slave/project-id row)
                           :spawn-mode (or (:ling/spawn-mode row) :claude)})]
      (call-host 'hive-mcp.agent.protocol/kill! ling))))

(def legacy-via-aliases
  "The vessel-neutral `:via` label each legacy editor-named label stood for.

   `:via :emacs` was never about Emacs: the kill went through the `:vessel`
   port. The result now says `:via :vessel`; the legacy spelling is still
   emitted beside it under `:via-legacy` for one release so a reader that
   matches on the old value keeps working. Drop `:via-legacy` when nothing
   reads it."
  {:vessel :emacs})

(defn- host-remove-slave!
  "Remove AGENT-ID's registry row and the stored one a restart would bring
   back, so a ling that takes the name later starts with nothing of this one. A
   store that fails is logged; the kill stands."
  [agent-id]
  (call-host 'hive-mcp.swarm.datascript.lings/remove-slave! agent-id)
  (try (call-host 'hive-spi.swarm.bootstrap/-forget-slave!
                  (call-host 'hive-mcp.swarm.sync/get-swarm-bootstrap) agent-id)
       (catch Throwable t
         (log/warn "Killed agent stays in the boot store" {:agent_id agent-id :error (ex-message t)}))))

(defn- host-kill-via-editor!
  "Kill a vterm/swarm ling through the vessel (fallback when the headless
   strategy cannot reach it). nil when the vessel did not kill it.

   The result names the port it came through — `:via :vessel`, with the
   legacy `:emacs` label echoed under `:via-legacy` (see
   `legacy-via-aliases`)."
  [agent-id]
  (try
    (let [result (call-host 'hive-spi.editor.services/invoke
                            :vessel :dispatch {:op :swarm/kill :slave-id agent-id} 5000)]
      (log/info "Vessel kill result" {:agent-id agent-id :result result})
      (when (:success result)
        (try (host-remove-slave! agent-id) (catch Exception _ nil))
        {:killed? true :id agent-id :via :vessel
         :via-legacy (get legacy-via-aliases :vessel)}))
    (catch Exception e
      (log/warn "Editor kill fallback failed" {:agent-id agent-id :error (ex-message e)})
      nil)))

(def host-kill-host
  "The KillHost backed by the process hosting hive-agent (hive-mcp).

   Besides the registry keys it carries the run-guard trio kill-one! uses to
   end a live loop before unregistering its agent:
     :live-loop   (fn [id])   -> the run-guard holder's live loop, or nil
     :abort-loop! (fn [loop]) -> the loop's abort answer {:aborted? bool ...}
     :await-exit! (fn [loop]) -> true when its thread returned within the grace"
  {:get-slave        #(call-host 'hive-mcp.swarm.datascript.queries/get-slave %)
   :all-slaves       #(call-host 'hive-mcp.swarm.datascript.queries/get-all-slaves
                                 :include-stale? true)
   :project-of-dir   #(call-host 'hive-mcp.tools.memory.scope/get-current-project-id %)
   :kill-ling!       host-kill-ling!
   :kill-via-editor! host-kill-via-editor!
   :headless-backend #(call-host 'hive-mcp.agent.ling.headless-registry/resolve-default-backend nil)
   :remove-slave!    host-remove-slave!
   :run-for-agent    run-facts/run-for-agent
   :reap-run!        reap-effect/reap-run!
   :live-loop        run-guard/live
   :abort-loop!      agentic/abort!
   :await-exit!      #(liveness/await-exit! % liveness/default-exit-grace-ms)
   :note-pulse!      #((requiring-resolve 'hive-agent.sixth-sense.api/note-kill!) %1 %2)})

;; =============================================================================
;; Pure rules
;; =============================================================================

(defn cascade?
  "Cascade is ON unless the caller explicitly turns it off (false or \"false\")."
  [cascade]
  (not (or (false? cascade) (= "false" cascade))))

(defn ownership-error
  "Error text when a caller in CALLER-PROJECT may not kill ROW, else nil.
   An unknown project on either side, or force_cross_project, permits."
  [row agent-id caller-project force-cross-project]
  (let [target-project (:slave/project-id row)]
    (when-not (or force-cross-project
                  (nil? caller-project)
                  (nil? target-project)
                  (= caller-project target-project))
      (format "Agent '%s' belongs to project '%s', not '%s'. Pass force_cross_project=true to kill cross-project."
              agent-id target-project caller-project))))

(defn- force-cross?
  [v]
  (or (true? v) (= "true" v)))

;; =============================================================================
;; Effects
;; =============================================================================

(defn- caller-project
  [host {:keys [directory]}]
  (when directory
    (try ((:project-of-dir host) directory) (catch Exception _ nil))))

(defn- lookup
  [host agent-id]
  (try ((:get-slave host) agent-id) (catch Exception _ nil)))

(defn- reap-owned!
  "Reap the run owning AGENT-ID's child JVMs after a successful kill.
   {:reaped [...]} or {} when nothing was reaped, or {:reap-error msg} when
   the run lookup or the reap port threw: the kill already happened, so a
   reap fault is reported beside it rather than replacing it."
  [host agent-id]
  (let [run-id (atom nil)]
    (try
      (reset! run-id ((:run-for-agent host) agent-id))
      (let [reaped (when @run-id ((:reap-run! host) @run-id))]
        (if (seq reaped) {:reaped reaped} {}))
      (catch Exception e
        (log/warn "Reap after kill failed" {:agent_id agent-id :run-id @run-id
                                            :error (ex-message e)})
        {:reap-error (or (ex-message e) (str (class e)))}))))

(defn- abort-live-loop!
  "Abort the run-guard holder of AGENT-ID, then wait (bounded, by the host)
   for its thread to return. {} when the host has no run-guard seam or no
   live loop holds the id; else {:aborted? bool :exited? bool}. :aborted? is
   the loop's own answer, so it is true only when an abort really happened."
  [host agent-id]
  (let [{:keys [live-loop abort-loop! await-exit!]} host]
    (if-let [lp (when live-loop (live-loop agent-id))]
      (let [answer  (try (abort-loop! lp)
                         (catch Exception e
                           (log/warn "Abort of live loop failed" {:agent_id agent-id
                                                                  :error (ex-message e)})
                           {:aborted? false :abort-error (ex-message e)}))
            exited? (boolean (if await-exit! (await-exit! lp) true))]
        (cond-> {:aborted? (true? (:aborted? answer)) :exited? exited?}
          (:abort-error answer) (assoc :abort-error (:abort-error answer))))
      {})))

(defn- still-aborting
  "The answer for AGENT-ID whose aborted loop has not exited inside the
   grace: not killed and still registered, so a retried kill can finish it."
  [agent-id]
  {:killed? false :aborted? true :id agent-id :state :aborting :reason :aborting
   :message (str "abort requested; " agent-id " is finishing its current turn and"
                 " stays registered until its loop exits; kill again to retry")})

(defn terminal-backed?
  "True when ROW's ling runs in a terminal the editor can kill (:claude,
   :vterm), or the row names no spawn mode (a legacy row)."
  [row]
  (contains? #{nil :claude :vterm "claude" "vterm"} (:ling/spawn-mode row)))

(defn- headless-evidence?
  "True when the host knows a headless run for AGENT-ID: a run id registered
   for it, or a live run-guard loop holding it. Either is proof the ling is
   not terminal-backed, whatever its row says about a spawn mode."
  [host agent-id]
  (let [probe (fn [k] (when-let [f (get host k)]
                        (try (f agent-id) (catch Exception _ nil))))]
    (boolean (or (probe :run-for-agent) (probe :live-loop)))))

(defn- effective-row
  "[row no-backend?] for ROW, the registry row of AGENT-ID. A row that names no
   spawn mode but has headless evidence (a registered run, a live loop, or a
   loop ABORT just ended) is a headless row, not a legacy terminal one: it gets
   the host's headless backend as its mode, so the kill goes to that backend
   and never to the editor. no-backend? is true when the evidence is there but
   the host names no backend: the caller refuses rather than guess. The row
   then carries :headless, a mode that is not terminal-backed. Any other row
   is returned as it is."
  [host agent-id row abort]
  (if (and (nil? (:ling/spawn-mode row))
           (contains? host :headless-backend)
           (or (seq abort) (headless-evidence? host agent-id)))
    (let [backend (when-let [f (:headless-backend host)]
                    (try (f) (catch Exception _ nil)))]
      [(assoc row :ling/spawn-mode (or backend :headless)) (nil? backend)])
    [row false]))

(defn- no-live-process?
  "True when a backend kill ANSWER says nothing was running under the id: its
   reason is :not-found or :not-alive. Pure."
  [result]
  (contains? #{:not-found :not-alive} (:reason result)))

(defn- remove-row!
  "Remove AGENT-ID's row through the host's :remove-slave! port, answering the
   row-removed result; nil when the host has no such port."
  [host agent-id result]
  (when-let [rm (:remove-slave! host)]
    (rm agent-id)
    {:killed? true :orphaned? true :row-removed? true
     :aborted? false :id agent-id
     :backend-reason (:reason result)}))

(defn- row-removable?
  "True when the backend answered that nothing runs under the id and no live
   loop holds it, so the row nothing backs may be removed."
  [host result abort]
  (and (:remove-slave! host) (empty? abort) (no-live-process? result)))

(defn- after-failed-kill
  "RESULT of a host kill that did not kill AGENT-ID's ROW, settled by the row's
   kind. A terminal-backed ling falls back to the editor first.

   Then, when the backend answered that nothing runs under the id (:not-found
   or :not-alive) and no live loop holds it (ABORT is empty), the ROW IS
   REMOVED and the answer says so: {:killed? true :orphaned? true
   :row-removed? true} (an earlier bug report, HIVE-FB-3 item 4).
   A row nothing backs must never stay and hold its name, terminal-backed or
   headless. Without a :remove-slave! port the row is kept and nothing claims
   a kill. Any other failure (a live loop the backend could not end) keeps
   the row and answers {:killed? false :orphan? true}, the error that keeps
   the row."
  [host agent-id row result abort]
  (let [unbacked? (row-removable? host result abort)]
    (cond
      (terminal-backed? row)
      (or ((:kill-via-editor! host) agent-id)
          (when unbacked? (remove-row! host agent-id result))
          result)

      unbacked?
      (remove-row! host agent-id result)

      (:aborted? abort)
      (do (remove-row! host agent-id result)
          {:killed? true :aborted? true :id agent-id
           :backend-reason (:reason result)})

      :else
      {:killed? false :orphan? true :id agent-id
       :reason (or (:reason result) :not-killed)})))

(declare kill-one-unnoted!)

(defn- note-pulse!
  "Tell the host pulse the kill's OUTCOME for AGENT-ID, when the host has a
   pulse. A pulse failure never fails the kill."
  [host agent-id outcome]
  (when-let [note (:note-pulse! host)]
    (try (note agent-id outcome)
         (catch Exception e
           (log/debug e "agent kill: pulse note failed" {:agent_id agent-id})))))

(defn- noted
  "OUTCOME of kill-one! for AGENT-ID, after its pulse note: a loop still
   aborting reads :aborting, a killed agent's beat ends. Returns OUTCOME."
  [host agent-id outcome]
  (let [r (:result outcome)]
    (cond
      (= :aborting (:state r)) (note-pulse! host agent-id :aborting)
      (:killed? r)             (note-pulse! host agent-id :aborted))
    outcome))

(defn kill-one!
  "Kill a single agent, returning {:killed id :result ...} or {:error ... :id id}.
   The ownership check is the caller's (see root-denial): a descendant is
   killed because its root was.

   Order: abort! the agent's live run-guard loop, wait (bounded) for its
   thread to return, and only then kill and unregister it. A loop still
   running after the wait keeps the agent registered (:state :aborting) so a
   retried kill can finish it. The result's :aborted? is true only when a
   live loop really was aborted. A headless row its backend has no loop for
   and no live loop holds is an orphan: the row is removed and the result
   says :orphaned? true. Any other headless row its backend could not kill is
   an error, and the row stays (`after-failed-kill`)."
  [host agent-id]
  (noted host agent-id (kill-one-unnoted! host agent-id)))

(defn- kill-stored-row!
  "Kill AGENT-ID through its registry row STORED, after the live-loop ABORT
   attempt: the backend kill, the fallback when it fails, the reap of owned
   resources on success, and the :aborted? flag. An orphan row (its backend
   has no loop for it and no live loop holds it) is an error that keeps the
   row."
  [host agent-id stored abort]
  (let [[row no-backend?] (effective-row host agent-id stored abort)
        attempt (if no-backend?
                  {:killed? false :id agent-id :reason :no-headless-backend}
                  ((:kill-ling! host) agent-id row))
        settled (if (:killed? attempt)
                  attempt
                  (after-failed-kill host agent-id row attempt abort))
        result  (cond-> settled
                  (:killed? settled) (merge (reap-owned! host agent-id))
                  true               (assoc :aborted? (boolean (or (:aborted? abort)
                                                                   (true? (:aborted? settled))))))]
    (log/info "Kill agent result" {:agent_id agent-id :result result
                                   :target-project (:slave/project-id row)})
    (if (:orphan? result)
      {:error (str "Agent " agent-id " not killed: its " (name (or (:ling/spawn-mode row) :headless))
                   " backend has no loop for it (" (name (:reason result)) ") and no live loop holds it;"
                   " it may belong to a backend instance a hive.agent remount replaced. Row kept.")
       :id agent-id}
      {:killed agent-id :result result})))

(defn- kill-unregistered!
  "Kill AGENT-ID when the registry has no row for it: the editor-side kill
   (swarm vterm lings), else, when a live loop held the id and is now ended
   (ABORT), a killed answer that does not hide that loop. Otherwise nothing
   runs under the id and the registry has no row for it: the answer says the
   name is free (any stale row is cleared best-effort through the host's
   :remove-slave! port), instead of a bare not-found that reads as though a
   row were still holding the name (HIVE-FB-3 item 4)."
  [host agent-id abort]
  (if-let [editor-result ((:kill-via-editor! host) agent-id)]
    {:killed agent-id :result (assoc editor-result :aborted? (boolean (:aborted? abort)))}
    (if (:aborted? abort)
      {:killed agent-id :result {:killed? true :aborted? true :id agent-id
                                 :unregistered? true}}
      (let [rm (:remove-slave! host)]
        (when rm
          (try (rm agent-id) (catch Exception _ nil)))
        {:error (str "Agent not found: " agent-id
                     " (no registry row exists and no live loop holds this id;"
                     " any stale row was cleared, so the name is free to reuse)")
         :id agent-id}))))

(defn- kill-one-unnoted!
  [host agent-id]
  (try
    (let [abort (abort-live-loop! host agent-id)]
      (if (and (seq abort) (not (:exited? abort)))
        {:killed agent-id :result (still-aborting agent-id)}
        (if-let [stored (lookup host agent-id)]
          (kill-stored-row! host agent-id stored abort)
          (kill-unregistered! host agent-id abort))))
    (catch Exception e
      (log/error "Failed to kill agent" {:agent_id agent-id :error (ex-message e)})
      {:error (str "Failed to kill agent: " (ex-message e)) :id agent-id})))

(defn- root-denial
  "Ownership error for a kill ROOT, judged before any descendant is touched:
   a denied kill must not have cancelled the subtree underneath it."
  [host agent-id params]
  (some-> (lookup host agent-id)
          (ownership-error agent-id (caller-project host params)
                           (force-cross? (:force_cross_project params)))))

(defn- slave-rows
  "Every slave row, stale ones included: a stale child is still a running
   process the parent's kill must reach. Degrades to [] without a store."
  [host]
  (try
    (vec ((:all-slaves host)))
    (catch Exception e
      (log/warn "Kill cascade: slave rows unavailable" {:error (ex-message e)})
      [])))

(defn- plan-for
  "[rows plan] for ROOT-IDS: each root's subtree leaves first, de-duplicated
   across roots. Without cascade, just the distinct roots."
  [host root-ids cascade]
  (if (cascade? cascade)
    (let [rows (slave-rows host)]
      [rows (kill-tree/batch-plan rows root-ids)])
    [[] (vec (distinct root-ids))]))

(defn- run-plan!
  "Kill every id of PLAN in order. Returns [id result] pairs in plan order."
  [host plan]
  (mapv (fn [id] [id (kill-one! host id)]) plan))

(defn- tree-report
  "The cancelled tree in kill order. Each entry carries :killed-by naming the
   root whose kill reached it (a root names itself) and :aborted, true only
   when its kill really aborted a live run loop. :status is
     :aborted   killed, and a live loop was aborted
     :killed    killed, with no live loop to abort
     :aborting  its loop was aborted but has not exited; still registered
     :failed    the kill errored, or the ling answered :killed? false"
  [rows root-ids results]
  (let [by-id (into {} results)]
    (mapv (fn [{:keys [id root] :as entry}]
            (let [r        (get by-id id)
                  res      (:result r)
                  aborted? (true? (:aborted? res))]
              (cond-> (assoc entry
                             :killed-by root
                             :aborted aborted?
                             :status (cond
                                       (= :aborting (:state res))    :aborting
                                       (and (:killed? res) aborted?) :aborted
                                       (:killed? res)                :killed
                                       :else                         :failed))
                (:error r) (assoc :error (:error r)))))
          (kill-tree/cancelled-tree rows root-ids (mapv first results)))))

;; =============================================================================
;; Handlers
;; =============================================================================

(defn handle-kill*
  "handle-kill against an explicit KillHost."
  [host {:keys [agent_id cascade] :as params}]
  (if (empty? agent_id)
    (mcp-error "agent_id is required")
    (if-let [denied (root-denial host agent_id params)]
      (mcp-error denied)
      (let [[rows plan] (plan-for host [agent_id] cascade)
            results     (run-plan! host plan)
            root        (second (peek results))
            tree        (tree-report rows [agent_id] results)
            descendants (filterv #(not= agent_id (:id %)) tree)
            killed      (into [] (keep #(when (= :aborted (:status %)) (:id %))) descendants)]
        (if (:error root)
          (mcp-error (cond-> (:error root)
                       (seq killed) (str " (descendants cancelled: " (pr-str killed) ")")))
          (mcp-json (cond-> (if (map? (:result root)) (:result root) {:result (:result root)})
                      true (assoc :cancelled descendants))))))))

(defn handle-kill
  "Terminate an agent with cross-project ownership safety.

   With `cascade` (default true) the agent's descendants are cancelled first,
   leaves before parents. The response is the root's kill result plus
   :cancelled, the descendants in kill order, each {:id :parent :root
   :killed-by :status} where :killed-by names the root."
  [params]
  (handle-kill* host-kill-host params))

(defn handle-kill-batch*
  "handle-kill-batch against an explicit KillHost.

   :aborted lists the ids whose live run loop was really aborted; :aborting
   the ids whose aborted loop had not exited inside the grace (they stay
   registered; kill again to finish them). An aborting id is not in :killed."
  [host {:keys [agent_ids cascade] :as params}]
  (if (or (nil? agent_ids) (empty? agent_ids))
    (mcp-error "agent_ids is required (array of agent ID strings)")
    (let [roots       (vec (distinct agent_ids))
          denials     (into [] (keep (fn [id] (when-let [e (root-denial host id params)]
                                                {:error e :id id})))
                            roots)
          denied      (into #{} (map :id) denials)
          live-roots  (filterv (complement denied) roots)
          [rows plan] (plan-for host live-roots cascade)
          results     (run-plan! host plan)
          outcomes    (into denials (map second) results)
          aborting?   #(= :aborting (get-in % [:result :state]))
          killed      (filterv #(and (:killed %) (not (aborting? %))) outcomes)
          failed      (filterv :error outcomes)
          aborted     (into [] (keep #(when (true? (get-in % [:result :aborted?])) (:killed %)))
                            killed)
          aborting    (into [] (keep #(when (and (:killed %) (aborting? %)) (:killed %)))
                            outcomes)
          total       (count outcomes)]
      (log/info "Kill-batch completed" {:total total :roots (count roots)
                                        :killed (count killed) :failed (count failed)
                                        :aborted (count aborted) :aborting (count aborting)})
      (mcp-json {:killed    (mapv :killed killed)
                 :aborted   aborted
                 :aborting  aborting
                 :failed    (mapv #(select-keys % [:id :error]) failed)
                 :cancelled (tree-report rows live-roots results)
                 :summary   {:total total :roots (count roots) :killed (count killed) :failed (count failed)}}))))

(defn handle-kill-batch
  "Terminate multiple agents in a single call.

   With `cascade` (default true) each root's subtree is cancelled leaves
   first; an agent reachable from several roots is killed once. A root the
   caller may not kill is refused whole: its subtree is not entered."
  [params]
  (handle-kill-batch* host-kill-host params))
