;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.ling-wave
  "ILingWave — run N multi-provider lings as one addressable unit over the
   EXISTING IHeadlessBackend.

   CPPB:
     Promote  — hive-agent.swarm.planner/plan-ling-wave (pure member descriptors)
     Pipeline — launch!/wave-status/wave-collect!/wave-kill! sequencing
     Boundary — headless-spawn!/dispatch!/status/kill! effects + the composed
                hive-events completion sink that captures per-member results.

   Result egress: headless-dispatch! is fire-and-forget and surfaces outcomes
   only as :headless/dispatch-completed (or spawn/*-completed) events. The wave
   composes a capturing handler onto those events (preserving the existing
   journal/nats/hivemind effects) and reads them back from its own atom by
   ling-id — self-contained and offline-verifiable, no hive-mcp channel needed."
  (:require [hive-spi.addon.headless :as headless]
            [hive.events :as ev]
            [hive.events.multi :as ev-multi]
            [hive-agent.swarm.wave-spec :as ws]
            [hive-agent.swarm.planner :as planner]
            [hive-agent.swarm.admission :as admission]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-agent.events.shout-filters :as sf]
            [clojure.string :as str]
            [hive-agent.loop.wave-wait :as wave-wait]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.loop.run-bounds :as run-bounds]))

(defprotocol ILingWave
  (launch! [this wave-spec]
    "Fan a wave-spec across N members; return a WaveHandle.")
  (wave-status [this wave-id]
    "Per-member status roster read headless-native (no Emacs).")
  (wave-collect! [this wave-id opts]
    "Block up to opts :timeout-ms for member outcomes; return folded results.")
  (wave-kill! [this wave-id]
    "Tear down every member of the wave."))

;; =============================================================================
;; Completion sink (Boundary) — compose onto headless completion events
;; =============================================================================

(def ^:private completion-events
  {:headless/spawn-completed    :completed
   :headless/dispatch-completed :completed
   :headless/spawn-failed       :failed
   :headless/dispatch-failed    :failed})

(defn- prior-handler
  "Extract the handler currently registered for event-id so the sink can
   compose with it, mirroring hive-agent.events.observers."
  [event-id]
  (when-let [method-fn (get-method ev-multi/handle event-id)]
    (try (:handler (method-fn [event-id])) (catch Throwable _ nil))))

(defn collect-timeout?
  "True for raw or normalized headless collect-timeout markers.
   These describe a wait expiring, not a completed member."
  [result]
  (and (map? result)
       (or (true? (:timeout result))
           (and (= :timeout (:status result))
                (true? (:timeout? result))))))

(defn- completion-handler
  "Return a re-frame handler that records the member outcome into results-atom
   (keyed by :agent-id) and delegates to the prior handler's effect map.
   `status` is what the EVENT says happened; a failed event also carries the
   loop's :error-message, kept so collect can say why a member failed, and a
   completed one its :termination (:completed, :max-turns, ...), kept so a
   member that ran out of turns is not folded as a clean finish.
   The handler carries ::sink-for results-atom as metadata (see sink-installed?).
   Safe classified cause is captured before adapter deregistration."
  [results-atom prior status]
  (with-meta
    (fn sink [coeffects event-v]
      (let [{:keys [agent-id result task-id turns tool-calls error-message
                    termination error-cause] :as payload} (second event-v)]
        (when (and agent-id (not (collect-timeout? result)))
          (swap! results-atom assoc agent-id
                 (cond-> {:status status :result result :task-id task-id
                          :turns turns :tool-calls tool-calls}
                   error-message (assoc :error-message error-message)
                   termination   (assoc :termination termination)
                   (= :failed status)
                   (assoc :failure (merge (select-keys payload [:error/type])
                                          {:message (if (seq error-cause)
                                                      (:message error-cause)
                                                      error-message)}
                                          (select-keys error-cause
                                                       [:provider :status :recovery/rail]))))))
        (if prior (or (prior coeffects event-v) {}) {})))
    {::sink-for results-atom}))

(defn install-completion-sink!
  "Compose the result-capturing handler onto every headless completion event.
   Returns {event-id prior-handler} for later restoration."
  [results-atom]
  (reduce (fn [acc [eid status]]
            (let [prior (prior-handler eid)]
              (ev/register-handler! eid (completion-handler results-atom prior status))
              (assoc acc eid prior)))
          {}
          completion-events))

(defn restore-completion-sink!
  "Restore the handlers captured by install-completion-sink! (or remove ours
   when no prior existed)."
  [priors]
  (doseq [[eid prior] priors]
    (if prior
      (ev/register-handler! eid prior)
      (ev/remove-handler! eid))))

(defn sink-installed?
  "True when the handler registered for `event-id` is the sink over `results-atom`."
  [results-atom event-id]
  (identical? results-atom (::sink-for (meta (prior-handler event-id)))))

(defn ensure-completion-sink!
  "Re-compose the capturing sink over every completion event whose handler is
   no longer ours (an addon remount re-registers the headless handlers).
   Returns the event ids it had to re-install."
  [results-atom]
  (vec (for [[eid status] completion-events
             :when (not (sink-installed? results-atom eid))]
         (do (ev/register-handler! eid (completion-handler results-atom (prior-handler eid) status))
             eid))))

;; =============================================================================
;; Wave aggregate (Pipeline/Boundary)
;; =============================================================================

(defn key-only-resolution
  "The resolution a wave performs when the host injected none: no routing,
   only `planner/shared-profile-refusal`. Members keep the :provider they were
   planned with and carry no :provider/ref; the right reading for a host with
   no subscriptions mounted, and why the 1-arity of ->ling-wave stays safe for
   an addon-less embedding."
  [members]
  (or (planner/shared-profile-refusal members)
      (r/ok (mapv #(dissoc % :allow-shared-profile?) members))))

(defn- member-ctx
  "Spawn ctx for one member: the shape build-spawn-config consumes, token
   budget included. What resolution produced travels too: :provider/ref (the
   router dispatches on it), :auth-mode, :api-key and :fallback-models."
  [m]
  (cond-> {:id (:ling-id m) :provider (:provider m)}
    (:provider/ref m) (assoc :provider/ref (:provider/ref m))
    (:auth-mode m)    (assoc :auth-mode (:auth-mode m))
    (:api-key m)      (assoc :api-key (:api-key m))
    (some? (:fallback-models m)) (assoc :fallback-models (:fallback-models m))
    (contains? m :llm-cred) (assoc :llm-cred (:llm-cred m))
    (:model m)       (assoc :model (:model m))
    (:profile m)     (assoc :profile (:profile m))
    (:cwd m)         (assoc :cwd (:cwd m))
    (:project-id m)  (assoc :project-id (:project-id m))
    (:turn-budget m) (assoc :turn-budget (:turn-budget m))
    (:resume m)      (assoc :resume (:resume m))
    (some? (:effort m)) (assoc :effort (:effort m))
    (some? (:token-budget m)) (assoc :token-budget (:token-budget m))
    (some? (:time-budget-ms m)) (assoc :time-budget-ms (:time-budget-ms m))))

(defn host-store
  "Resolve the same spawn-store port as ordinary headless lings."
  []
  (try
    (when-let [get-store (requiring-resolve 'hive-mcp.agent.ling.spawn-store/get-store)]
      (get-store))
    (catch Throwable _ nil)))

(defn- host-register-member!
  "Record `ling-id` as a slave with `attrs` in the host's spawn store, the same
   seam ordinary headless lings use. Soft resolved: the wave runs without
   hive-mcp, and a nil `store` (no host) is a no-op rather than a failure.
   -> ling-id when a row was written."
  [store ling-id attrs]
  (when store
    (when-let [ensure! (requiring-resolve 'hive-mcp.agent.ling.spawn-store/ensure-coordinator-session!)]
      (ensure! store (:parent attrs)))
    ((requiring-resolve 'hive-spi.swarm.spawn-store/add-slave!) store ling-id attrs)
    ling-id))

(defn- host-update-member!
  "Set the terminal status of a wave slave row when one exists."
  [store ling-id status]
  (when store
    ((requiring-resolve 'hive-spi.swarm.spawn-store/update-slave!)
     store ling-id {:slave/status status})))

(defn- host-remove-member!
  "Remove a row written during a spawn that never completed."
  [store ling-id]
  (when store
    ((requiring-resolve 'hive-spi.swarm.spawn-store/remove-slave!) store ling-id)))

(defonce ^:private live-waves (atom {}))

(defn registered-wave-id
  "Wave id owning a registered root or member, or nil for an ordinary ling."
  [agent-id]
  (some (fn [[wave-id wave]]
          (when (or (= wave-id agent-id)
                    (some #(= agent-id (:ling-id %))
                          (:members (get @(:registry-atom wave) wave-id))))
            wave-id))
        @live-waves))

(defn kill-registered-member!
  "Kill a wave member on the same backend that spawned it. Agent kill calls
   this before the ordinary headless strategy, whose backend is a different
   instance and cannot see the wave's session."
  [agent-id]
  (if-let [wave-id (registered-wave-id agent-id)]
    (let [wave (get @live-waves wave-id)
          result (headless/headless-kill! (:backend wave) {:id agent-id})]
      (when (:killed? result)
        (host-remove-member! (host-store) agent-id))
      result)
    {:killed? false :id agent-id :reason :not-found}))

(defn kill-registered-wave!
  "Kill a wave addressed by agent kill through its registered root row."
  [wave-id]
  (if-let [wave (get @live-waves wave-id)]
    (let [outcome (wave-kill! wave wave-id)]
      {:killed? (boolean outcome) :id wave-id :outcome outcome})
    {:killed? false :id wave-id :reason :not-found}))

(def spawned-by-attr
  "Registry attribute naming the caller that asked for a spawn, the same one
   hive-mcp's ordinary spawn path writes. Enclave lineage (hive-cloak) walks
   it, never :slave/parent."
  :slave/spawned-by)

(defn- record-spawned-by!
  "Write the wave's spawner onto `ling-id`'s row as :slave/spawned-by. Like the
   host's own spawn path it is not passed through the row filters: it gates,
   it does not name. An unknown spawner (no caller id reached the wave) is
   WARNED and nothing is written: an empty string would read as a root-level
   caller and silently widen enclave lineage. -> true when written."
  [store ling-id spawner]
  (cond
    (nil? store) false
    (and (string? spawner) (not (str/blank? spawner)))
    (do ((requiring-resolve 'hive-spi.swarm.spawn-store/update-slave!)
         store ling-id {spawned-by-attr spawner})
        true)
    :else
    (do (log/warn "[ling-wave] spawner unknown; row written without :slave/spawned-by"
                  {:ling-id ling-id})
        false)))

(defn spawner-depth
  "The lineage depth of the wave's `spawner` (a coordinator or unknown spawner
   is 0), read through the host's hive-mcp.agent.grant/depth-of over its
   registry. Soft: without the host, or when the read throws, 0."
  [spawner]
  (if (str/blank? (some-> spawner str))
    0
    (try
      (let [depth-of (requiring-resolve 'hive-mcp.agent.grant/depth-of)
            get-slave (requiring-resolve 'hive-mcp.agent.grant/registry-get-slave)]
        (long (depth-of get-slave (str spawner))))
      (catch Throwable _ 0))))

(defn member-depth
  "The registry depth of a wave member (and of a wave root, which sits at the
   same depth): one below its spawner's lineage depth. A launch with no
   spawner roots the wave at 0 and its members at 1."
  [spawner]
  (inc (spawner-depth spawner)))

(defn- register-member!
  "Register a wave member under the caller that launched the wave, so every
   shout it makes (its own turns and the host's completion notice) resolves
   that caller as :parent-id and reaches only that coordinator session.
   sixth-sense matches a receptor's parent EXACTLY, so the member row must name
   the spawner, not the wave: wave membership is tracked in `live-waves`.
   Without a spawner the member sits under the wave root. Both row writes go
   through hive-agent.events.shout-filters/row! (registered row filters).
   The spawner is also recorded as :slave/spawned-by (`record-spawned-by!`),
   warned when unknown.
   Soft: the wave runs without hive-mcp, and a failed registration is
   logged, never thrown."
  [store {:keys [id cwd provider model token-budget project-id]} wave-id spawner]
  (try
    (host-register-member! store id
                           (sf/row! id
                                    (cond-> {:status :working :depth (member-depth spawner)
                                             :parent (or spawner wave-id) :cwd cwd}
                                      project-id (assoc :project-id project-id))))
    (when store
      ((requiring-resolve 'hive-spi.swarm.spawn-store/update-slave!)
       store id (sf/row! id
                         (cond-> {:ling/spawn-mode :hive-agent
                                  :ling/model (or model "claude")
                                  :slave/alive? true
                                  :ling/provider (name provider)}
                           token-budget (assoc :ling/token-budget token-budget)))))
    (record-spawned-by! store id spawner)
    (catch Throwable t
      (log/debug t "[ling-wave] member registration skipped" {:ling-id id})
      nil)))

(defn- register-bounded-member!
  "`register-member!` for member `m`, whose row then says itself what the member
   may do (its :authority, hive-agent.loop.run-bounds/child-authority)."
  [store {:keys [ling-id authority] :as m} wave-id spawner]
  (register-member! store (member-ctx m) wave-id spawner)
  (when (and store authority)
    ((requiring-resolve 'hive-spi.swarm.spawn-store/update-slave!) store ling-id authority)))

(def ^:dynamic status-grace-ms
  "How long collect lets a member sit in a terminal backend status with no
   captured completion before collect uses the status instead."
  2000)

(defn- outcome-from-finished-run
  "The outcome of a member the backend holds no session for, read from the
   finished run recorded under its id (hive-agent.loop.finished-runs): a run
   that ended on a failure (:error, :timeout, :empty-reply, ... or a kill) is
   :failed, a clean end :completed. nil when no run is recorded: the member
   has not started or its end is not known yet. Marked :recovered-from
   :finished-run."
  [ling-id]
  (when-let [{:keys [termination] :as rec} (finished/lookup ling-id)]
    (let [failed? (contains? #{:error :timeout :empty-reply :empty-final-reply :aborted}
                             termination)]
      (cond-> {:status (if failed? :failed :completed) :result nil
               :termination termination :recovered-from :finished-run}
        failed? (assoc :failure (select-keys rec [:error/type])
                       :error-message (str "member run ended: " (name (or termination :unknown))
                                           (when-let [t (:error/type rec)]
                                             (str " (" (if (keyword? t) (subs (str t) 1) t) ")"))))))))

(defn- outcome-from-status
  "The outcome of a member no completion event was captured for, read from the
   backend's own session status: :done -> :completed, :error/:killed -> :failed,
   no session -> its finished run (outcome-from-finished-run), anything else
   -> nil, still pending. Marked :recovered-from
   :status; :result is the status's own (OAuth runs read it from the archive)."
  [backend ling-id]
  (let [st (try (headless/headless-status backend {:id ling-id} nil)
                (catch Throwable _ nil))]
    (case (when st (:slave/status st))
      nil              (outcome-from-finished-run ling-id)
      :done            {:status :completed :result (:result st) :recovered-from :status}
      (:error :killed)
      {:status :failed :result nil :recovered-from :status
       :failure (cond-> (select-keys st [:error/type :provider :message :recovery/rail])
                  (:status-code st) (assoc :status (:status-code st)))
       :error-message (or (:message st)
                          (str "completion event not captured; backend reports "
                               (name (:slave/status st))))}
      nil)))

(def default-wall-factor
  "A sliding collect deadline may re-arm until this many timeouts have
   elapsed since collect began."
  6)

(def ^:dynamic progress-poll-ms
  "How often a sliding collect reads member turn counts."
  1000)

(defn slide-deadline
  "The collect deadline under :deadline-policy :sliding. `progress` is
   {:deadline ms :turns {ling-id n}}; `observed` is {ling-id n} as read now.
   When any member's turn count advanced the deadline re-arms to
   now + timeout-ms, never past `wall`; otherwise it stands. Pure."
  [{:keys [deadline turns] :as progress} observed now-ms timeout-ms wall]
  (let [advanced? (some (fn [[id n]]
                          (and (number? n) (> (long n) (long (get turns id -1)))))
                        observed)]
    (if advanced?
      {:deadline (min wall (+ now-ms timeout-ms))
       :turns    (merge turns observed)}
      (assoc progress :deadline (or deadline (+ now-ms timeout-ms))))))

(defn- non-empty-string?
  "True when X is a string with at least one character. Pure."
  [x]
  (and (string? x) (boolean (seq x))))

(defn- escalation-grant
  "The fresh turn grant for an escalated successor: the original lease bounded
   by the unspent escalated hard cap, or nil when nothing can be granted."
  [member budget]
  (let [remaining (when (and (number? (:hard-cap budget)) (number? (:used budget)))
                    (- (:hard-cap budget) (:used budget)))]
    (when (and (number? remaining) (pos? remaining))
      (min (long (or (:granted budget)
                     (get-in member [:turn-budget :initial])
                     (:initial budget) 1))
           (long remaining)))))

(defn- escalatable?
  "True when OUTCOME is a terminal max-turns result that may continue on the
   escalated model with GRANT turns: a model, a resumable chat point and a
   positive grant, for a member not already escalated. Pure."
  [member outcome grant]
  (let [result (:result outcome)
        budget (:budget result)]
    (every? true?
            [(= :max-turns (:termination outcome))
             (not (:escalated? member))
             (non-empty-string? (:escalate-to budget))
             (non-empty-string? (get-in result [:chat-point :run-id]))
             (true? (get-in result [:chat-point :resumable?]))
             (and (some? grant) (pos? grant))])))

(defn escalation-continuation
  "Plan one successor from a terminal max-turns result with a recorded chat point.
   No chat point means no safe continuation. Bound the fresh grant by both the
   original lease and the unspent escalated hard cap; never carry its ladder
   into a second run."
  [member outcome]
  (let [result (:result outcome)
        budget (:budget result)
        model (:escalate-to budget)
        run-id (get-in result [:chat-point :run-id])
        grant (escalation-grant member budget)]
    (when (escalatable? member outcome grant)
      (-> member
          (assoc :ling-id (str (:ling-id member) "-e1")
                 :model model
                 :escalated? true
                 ;; :escalates: held to what the member has (loop.run-bounds)
                 :resume {:run-id run-id :reason "turn lease escalated"
                          :escalates (:ling-id member)}
                 :turn-budget {:initial grant :hard-cap grant
                               :max-extensions 0 :wrap-up? true})))))

(defn member-row-status
  "The status collect writes on a member's host registry row for its captured
   `outcome`: :error for a failure, :parked for a run that parked (it waits
   for an event and is NOT done), else :done. Pure."
  [outcome]
  (cond
    (= :failed (:status outcome))       :error
    (= :parked (:termination outcome))  :parked
    :else                               :done))

(defn- backend-status-failure
  "The failure map a backend row reports for a member whose run died without a
   captured outcome, or nil when the row is not an error row."
  [backend-status]
  (when (= :error (:slave/status backend-status))
    (cond-> (select-keys backend-status
                         [:error/type :provider :message :recovery/rail])
      (:status-code backend-status)
      (assoc :status (:status-code backend-status)))))

(defn- member-failure
  "The failure to report for OUTCOME, given the member's backend ROW: the
   captured failure, else the backend's when the run was not killed. nil when
   nothing failed."
  [{:keys [termination failure]} backend-status]
  (when-not (= :aborted termination)
    (or failure (backend-status-failure backend-status))))

(defn- terminal-status
  "The status OUTCOME projects for a member: :killed, :error, :parked or :done,
   else nil (still running)."
  [{:keys [status termination]}]
  (case status
    :failed    (if (= :aborted termination) :killed :error)
    :completed (if (= :parked termination) :parked :done)
    nil))

(defn member-status
  "Pure status projection for a wave member. A captured terminal result wins
   over a stale backend row; the first-turn failure remains visible after the
   adapter deregisters its session. A killed run (termination :aborted) is
   :killed, not :error."
  [member backend-status outcome]
  (let [failure (member-failure outcome backend-status)]
    (cond-> {:ling-id (:ling-id member)
             :provider (:provider member)
             :profile (:profile member)
             :status (or (terminal-status outcome) (:slave/status backend-status))
             :turns (or (:turns outcome) (:turns backend-status))
             :cost-usd (:cost-usd backend-status)}
      (seq failure) (assoc :failure failure
                           :error/type (:error/type failure)
                           :status-code (:status failure)
                           :message (:message failure)))))

(defrecord McpLingWave [backend registry-atom results-atom sink-priors resolve-fn known-providers]
  ILingWave
  (launch! [this wave-spec]
    (let [checked (if known-providers
                    (planner/validate-wave-spec wave-spec known-providers)
                    (planner/validate-wave-spec wave-spec))
          _       (when (r/err? checked)
                    (throw (ex-info (str "Invalid wave-spec: " (:error checked))
                                    checked)))
          healed      (ensure-completion-sink! results-atom)
          _           (when (seq healed)
                        (log/warn "[ling-wave] completion sink was displaced; re-installed" {:events healed}))
          wave-id     (str "wave-" (subs (str (java.util.UUID/randomUUID)) 0 8))
          run-id      (or (:run-id wave-spec) wave-id)
          spawner     (:spawner wave-spec)
          ;; Resolution happens HERE, between the gate and the first spawn, so
          ;; every member carries the :provider/ref the substrate router reads.
          ;; Below this line a member is already running; above it, refusing
          ;; costs nothing. Entering at the resolver instead of at launch! is
          ;; what let this path ship with zero production callers.
          descriptors (let [planned  (planner/plan-ling-wave wave-spec)
                            resolved (resolve-fn planned)]
                        (when (r/err? resolved)
                          (throw (ex-info (str "Unroutable wave member: " (:error resolved))
                                          resolved)))
                        ;; The members' final routes are judged by the host's
                        ;; spawn admission HERE, before any row or process
                        ;; (GUARD-ROUTE-PIN).
                        (let [refusals (admission/wave-refusals (:ok resolved))]
                          (when (seq refusals)
                            (throw (ex-info (admission/wave-refusal-message refusals)
                                            {:error :spawn/off-policy :refusals refusals}))))
                        ;; and so is whether the spawner may start them
                        (let [authority (run-bounds/child-authority spawner)]
                          (mapv #(assoc % :authority authority) (:ok resolved))))
          members     (let [store (host-store)
                               started (atom [])]
                           (try
                             (host-register-member! store wave-id
                                                    (cond-> {:status :working :depth (if spawner (member-depth spawner) 0)
                                                             :parent spawner}
                                                      (:project-id wave-spec) (assoc :project-id (:project-id wave-spec))))
                             (record-spawned-by! store wave-id spawner)
                             (mapv (fn [d i]
                                     (let [ling-id (str wave-id "-m" i)
                                           task-id (str ling-id "-t")
                                           m (assoc d :ling-id ling-id :task-id task-id
                                                    :wave-id wave-id :project-id (:project-id wave-spec))
                                           ctx (member-ctx m)]
                                       (register-bounded-member! store m wave-id spawner)
                                       (swap! started conj ling-id)
                                       (headless/headless-spawn! backend ctx {})
                                       (headless/headless-dispatch!
                                        backend ctx (cond-> {:task (:task d) :task-id task-id :run-id run-id}
                                                      (:member-timeout-ms wave-spec)
                                                      (assoc :timeout-ms (:member-timeout-ms wave-spec))))
                                       m))
                                   descriptors (range))
                             (catch Throwable t
                               (doseq [id (reverse @started)]
                                 (try (headless/headless-kill! backend {:id id}) (catch Throwable _ nil))
                                 (host-remove-member! store id))
                               (host-remove-member! store wave-id)
                               (throw t))))
          handle      (cond-> (assoc (ws/->handle wave-id members) :run-id run-id)
                        ;; escalation respawns register successors under the same caller
                        spawner (assoc :spawner spawner))]
      (swap! registry-atom assoc wave-id handle)
      (log/info "[ling-wave] launched" {:wave-id wave-id :run-id run-id :size (count members)
                                         :spawner spawner})
      (do (swap! live-waves assoc wave-id this) handle)))

  (wave-status [_ wave-id]
    (when-let [handle (get @registry-atom wave-id)]
      (mapv (fn [m]
              (member-status m
                             (headless/headless-status backend {:id (:ling-id m)} nil)
                             (get @results-atom (:ling-id m))))
            (:members handle))))

  (wave-collect! [_ wave-id {:keys [timeout-ms poll-ms deadline-policy max-wall-ms waiter return-on]
                             :or   {timeout-ms 30000 poll-ms 100 deadline-policy :fixed}}]
    (when-let [handle (get @registry-atom wave-id)]
      (ensure-completion-sink! results-atom)
      (let [ids      (fn [] (mapv :ling-id (:members (get @registry-atom wave-id))))
            start    (System/currentTimeMillis)
            waiter-checked (volatile! 0)
            ;; :fixed = one deadline. :sliding = the deadline re-arms while any
            ;; member's turn count still advances (a member granted more turns
            ;; is still working), bounded by the wall.
            sliding? (= :sliding deadline-policy)
            wall     (+ start (long (or max-wall-ms (* default-wall-factor timeout-ms))))
            progress (volatile! {:deadline (+ start timeout-ms) :turns {} :checked start})
            observe-turns (fn []
                            (into {} (for [id (ids)]
                                       [id (:turns (try (headless/headless-status backend {:id id} nil)
                                                        (catch Throwable _ nil)))])))
            ;; Finished = completion event captured, or backend status terminal
            ;; for status-grace-ms (the session turns :done before its event,
            ;; which carries the result text, is handled).
            terminal-since (volatile! {})
            escalation-errors (atom {})
            outcome-of (fn [res id]
                         (or (get res id)
                             (when-let [o (outcome-from-status backend id)]
                               (let [now   (System/currentTimeMillis)
                                     since (or (get @terminal-since id)
                                               (do (vswap! terminal-since assoc id now) now))]
                                 (when (>= (- now since) status-grace-ms) o)))))]
        (loop []
          (let [res      @results-atom
                outcomes (into {} (map (fn [id] [id (outcome-of res id)])) (ids))
                successors (keep (fn [m]
                                   (when-not (contains? @escalation-errors (:ling-id m))
                                     (when-let [next (escalation-continuation m (get outcomes (:ling-id m)))]
                                       [m next])))
                                 (:members (get @registry-atom wave-id)))
                now      (System/currentTimeMillis)
                ;; :return-on :failure answers as soon as a member is dead
                ;; (a provider call that timed out, a failed spawn) instead
                ;; of holding the parent until every member ends: a member
                ;; that escalates is not dead yet, so it never counts.
                early?   (and (= :failure return-on)
                              (empty? successors)
                              (some #(= :failed (:status %)) (vals outcomes)))
                done?    (or early?
                             (and (empty? successors) (every? some? (map #(get outcomes %) (ids)))))]
            (when (and (< now (:deadline @progress)) (seq successors))
              (doseq [[original next] successors]
                (try
                  (let [store (host-store)
                        ctx (member-ctx next)]
                    (register-bounded-member! store next wave-id (:spawner (get @registry-atom wave-id)))
                    (try
                      (headless/headless-spawn! backend ctx {})
                      (headless/headless-dispatch!
                       backend ctx {:task (:task next) :task-id (:task-id next)
                                    :run-id (:run-id (get @registry-atom wave-id))})
                      (host-update-member! store (:ling-id original) :done)
                      (swap! registry-atom update-in [wave-id :members]
                             (fn [members] (mapv #(if (= (:ling-id %) (:ling-id original)) next %) members)))
                      (catch Throwable t
                        (host-remove-member! store (:ling-id next))
                        (throw t))))
                  (catch Throwable _
                    (swap! escalation-errors assoc (:ling-id original) "escalation respawn failed")
                    (log/warn "[ling-wave] escalation respawn failed" {:ling-id (:ling-id original)})))))
            ;; A ling that waits in this collect tells the stall watchdog the
            ;; wave's pulse (hive-agent.loop.wave-wait), so a wait on members
            ;; that progress is not read as a stuck run.
            (when (and waiter (>= (- now @waiter-checked) progress-poll-ms))
              (vreset! waiter-checked now)
              (let [turns (observe-turns)]
                (wave-wait/observe! waiter
                                    (into {} (map (fn [id] [id {:turns (get turns id)
                                                                :done? (some? (get outcomes id))}]))
                                          (ids)))))
            (when (and sliding? (not done?) (>= (- now (:checked @progress)) progress-poll-ms))
              (vswap! progress #(assoc (slide-deadline % (observe-turns) now timeout-ms wall)
                                       :checked now)))
            (if (or done? (>= now (:deadline @progress)))
              (do
                (doseq [[id outcome] outcomes
                        :when outcome]
                  (host-update-member! (host-store) id (member-row-status outcome)))
                (when (and (every? some? (vals outcomes))
                           (not-any? #(= :parked (member-row-status %)) (vals outcomes)))
                  (host-update-member! (host-store) wave-id :done))
                (mapv (fn [m]
                        (let [r (get outcomes (:ling-id m))]
                          ;; :status is what the completion EVENT said happened
                          ;; (or the backend status when no event was captured):
                          ;; a member whose loop ended on its error rail folds
                          ;; as :failed, not as a :completed carrying an :error.
                          ;; :termination keeps a run that ran out of turns
                          ;; distinguishable from one that finished.
                          (cond-> {:ling-id  (:ling-id m)
                                   :provider (:provider m)
                                   :profile  (:profile m)
                                   :task-id  (:task-id m)
                                   :status   (:status r (if r :completed :pending))
                                   :result   (:result r)}
                            (:error-message r)  (assoc :error-message (:error-message r)
                                                      :failure (:failure r)
                                                      :error/type (get-in r [:failure :error/type])
                                                      :status-code (get-in r [:failure :status]))
                            (:termination r)    (assoc :termination (:termination r))
                            (:recovered-from r) (assoc :recovered-from (:recovered-from r))
                            (get @escalation-errors (:ling-id m))
                            (assoc :escalation-error (get @escalation-errors (:ling-id m))))))
                      (:members (get @registry-atom wave-id))))
              (do (Thread/sleep poll-ms) (recur))))))))

  (wave-kill! [_ wave-id]
    (when-let [handle (get @registry-atom wave-id)]
      (let [killed (mapv (fn [m]
                           (let [result (headless/headless-kill! backend {:id (:ling-id m)})]
                             (host-update-member! (host-store) (:ling-id m) :killed)
                             result))
                         (:members handle))]
        (host-update-member! (host-store) wave-id :killed)
        (swap! registry-atom dissoc wave-id)
        (swap! live-waves dissoc wave-id)
        {:wave-id wave-id :killed killed}))))

(defn ->ling-wave
  "Construct an McpLingWave over an injected IHeadlessBackend, installing the
   completion sink once (composed with the existing headless handlers).

   The backend is any hive-mcp IHeadlessBackend — an EchoProvider-backed one
   for offline verification, an LLMRouter-backed one for live multi-provider.

   SUBSTRATE-OPTS, when given, carries the wave's provider universe:

     :resolve-fn       (fn [members] -> Result of members) run between the
                       gate and the first spawn to stamp each :provider/ref
     :known-providers  the set the spec gate validates against

   Both are INJECTED rather than built here. Resolution needs the subscription
   catalog and config, and a wave that reached for those itself would be a
   second composition root building a second subscription runtime against the
   same bwrap-bound credential directory. They arrive together because they
   must be derived from ONE catalog: a gate admitting names the resolver
   cannot route, or refusing names it can, is the failure this pairing exists
   to prevent.

   Omitted, the wave resolves nothing and validates against the planner's own
   default set, leaving every member key-backed — the correct reading for a
   host that mounted no subscriptions, and what the flat provider names have
   always meant."
  ([backend] (->ling-wave backend nil))
  ([backend {:keys [resolve-fn known-providers]}]
   (let [results-atom (atom {})
         priors       (install-completion-sink! results-atom)]
     (->McpLingWave backend (atom {}) results-atom priors
                    (or resolve-fn key-only-resolution)
                    known-providers))))

(defn dispose!
  "Restore the completion-sink handlers this wave installed."
  [^McpLingWave wave]
  (restore-completion-sink! (:sink-priors wave))
  nil)
