(ns hive-agent.events.handlers
  "Cross-cutting hive-events handlers for hive-agent.

   Handlers are auto-registered on namespace load via defonce so any code path
   that requires `hive-agent.events.core` also gets observers wired.

   Idiomatic re-frame contract:
     (fn [coeffects event-vec] effects-map)
   Each handler returns a `{:fx-id payload}` map; `hive.events.fx/do-fx`
   dispatches to fx handlers registered in `hive-agent.events.fx`. Returning
   `{}` means the event was observed but produced no effect (used for
   high-cardinality observability events like cost-accumulated)."
  (:require [hive.events :as ev]
            [hive-agent.loop.exit-signal :as xs]))

;; -----------------------------------------------------------------------------
;; Handlers — pure: return effect maps, never side-effect directly.
;; -----------------------------------------------------------------------------

(defn- handle-session-started
  ;; :project-id forwarded verbatim — the legacy :transcript/session-started
  ;; handler passes its whole payload to :transcript-ensure-store!, which is
  ;; what partitions the store directory.
  [_coeffects [_ {:keys [agent-id model task project-id]}]]
  {:legacy-dispatch [:transcript/session-started
                     {:agent-id agent-id :model model :task task
                      :project-id project-id}]})

(defn- handle-session-ended
  [_coeffects [_ {:keys [agent-id turns outcome]}]]
  {:legacy-dispatch [:transcript/session-ended
                     {:agent-id agent-id :turns turns :outcome outcome}]})

(defn- handle-outcome-finalized
  [_coeffects [_ _payload]]
  ;; Observability-only for now. A future fx (e.g. notify supervisor) can
  ;; replace this `{}` body without changing emitters.
  {})

(defn- handle-transcript-entry-recorded
  [_coeffects [_ payload]]
  {:legacy-dispatch [:transcript/entry-recorded payload]})

(defn- handle-transcript-embed-pending
  [_coeffects [_ {:keys [agent-id vec-storage-id content role project-id turn]}]]
  ;; Pure handler: returns the side-effect descriptor. The fx layer owns
  ;; embedding + vector-index upsert; on success/failure it emits the
  ;; symmetric ready/failed event.
  {:transcript/embed-and-upsert
   {:agent-id       agent-id
    :vec-storage-id vec-storage-id
    :role           role
    :project-id     (or project-id "global")
    :turn           (or turn 0)
    :content        (or content "")}})

(defn- handle-transcript-embed-failed
  [_coeffects [_ {:keys [agent-id vec-storage-id attempts error-message]}]]
  {:transcript/flip-embedding-status
   {:agent-id       agent-id
    :vec-storage-id vec-storage-id
    :status         :failed
    :attempts       attempts
    :error-message  error-message}})

(defn- handle-transcript-embed-ready
  [_coeffects [_ {:keys [agent-id vec-storage-id]}]]
  ;; Flip the structural store's :embedding-status :pending → :ready.
  {:transcript/flip-embedding-status
   {:agent-id       agent-id
    :vec-storage-id vec-storage-id
    :status         :ready}})

(defn- native-run-shout [{:keys [agent-id status native-run message] :as payload}]
  (let [{:keys [run-id answer]} native-run
        kind ({:working :started :idle :completed :error :error :killed :aborted} status)]
    (when (and run-id kind)
      (let [preview (when answer (subs answer 0 (min 500 (count answer))))]
        {:agent-id agent-id :event-type kind
         :message (or (not-empty preview) message
                      ({:started "Antigravity started." :completed "Antigravity completed."
                        :error "Antigravity failed." :aborted "Antigravity cancelled."} kind))
         :data (cond-> {:run-id run-id}
                 preview (assoc :result preview :result-chars (count answer)
                                :preview-truncated? (< (count preview) (count answer)))
                 (= :aborted kind) (assoc :killed-by :coordinator)
                 (:error/type payload) (assoc :error/type (:error/type payload)
                                               :error-type (:error/type payload)
                                               :error message))}))))

(defn- handle-headless-status-changed
  "Write only status/diagnostic scalars to the registry. Native lifecycle
   shouts use the usual filtered hivemind effect, never the registry."
  [_coeffects [_ {:keys [agent-id status] :as payload}]]
  (cond-> {:datascript/update-slave
           (merge {:agent-id agent-id :status status}
                  (select-keys payload [:error/type :recovery/rail :provider
                                        :http-status :message :wire-tail]))}
    (:native-run payload) (assoc :hivemind/shout (native-run-shout payload))))

(defn- handle-llm-retry-scheduled
  [_coeffects [_ _payload]]
  {})

(defn- handle-llm-model-fallback
  [_coeffects [_ {:keys [agent-id turn from to reason]}]]
  (if (and agent-id from to)
    {:hivemind/shout {:agent-id   agent-id
                      :event-type :warn
                      :message    (str "LLM model fallback: " from " -> " to
                                       " (" reason ")")
                      :data       {:turn turn :reason reason}}}
    {}))

(defn- handle-llm-request-failed
  [_coeffects [_ {:keys [agent-id turn model attempts error-message]}]]
  (if agent-id
    {:hivemind/shout {:agent-id   agent-id
                      :event-type :warn
                      :message    (str "LLM request failed after " attempts
                                       " attempts on " model ": " error-message)
                      :data       {:turn turn :model model :attempts attempts}}}
    {}))

(defn- handle-budget-cost-accumulated
  [_coeffects [_ _payload]]
  {})

(defn- amount-text
  "Turns and minutes of one decision: \"5\", \"5 + 3 min\" or \"3 min\"."
  [turns minutes]
  (let [turns (or turns 0)]
    (if (pos? (or minutes 0))
      (str (when (pos? turns) (str turns " + ")) minutes " min")
      (str turns))))

(defn- handle-budget-extension-decided
  "A turn-extension decision is worth a hivemind line: a coordinator watching
   the roster sees a ling asking, and what the judge said."
  [_coeffects [_ {:keys [agent-id turn source requested granted verdict judge rationale used limit
                         minutes-asked minutes]}]]
  (if agent-id
    {:hivemind/shout {:agent-id   agent-id
                      :event-type :progress
                      :message    (str "turn budget " (name (or verdict :verdict/denied))
                                       (when (some pos? (remove nil? [granted minutes]))
                                         (str " +" (amount-text granted minutes)))
                                       " (asked " (amount-text requested minutes-asked) ", " (name (or source :agent))
                                       ", judge " (name (or judge :policy)) "): " rationale
                                       " [used " used "/" limit "]")
                      :turn       turn
                      :data       {:turn turn :source source :requested requested :granted granted
                                   :verdict verdict :judge judge :used used :limit limit}}}
    {}))

(defn- payload->exit
  "The LingExit (hive-agent.loop.exit-signal) a spawn/dispatch payload
   describes. The shout's :run-id is the loop's own run id when it reported
   one (so this shout and the loop's exit shout collapse), else the wave's.
   :task-id / :kanban-task-id ride along so the sense names the task, and
   the delivery-scope (:evidence, :suspect) so a completion that delivered
   nothing says so. `default-termination` names a payload that does not
   say why it stopped. Safe classified failure cause also reaches the shout."
  [{:keys [termination error-message error-cause killed-by run-id ling-run-id awaiter-id agent-id
           parent-id project-id task-id kanban-task-id] :as payload}
   default-termination]
  (let [etype (or (:error/type payload) (:error-type payload))]
    (cond-> (merge (xs/delivery-scope payload)
                   {:termination (or termination default-termination)})
      etype                   (assoc :error/type etype)
      error-message           (assoc :error error-message)
      (seq error-cause)       (assoc :cause error-cause)
      killed-by               (assoc :killed-by killed-by)
      awaiter-id              (assoc :awaiter-id awaiter-id)
      agent-id                (assoc :ling-id agent-id)
      (or ling-run-id run-id) (assoc :run-id (or ling-run-id run-id))
      parent-id               (assoc :parent-id parent-id)
      project-id              (assoc :project-id project-id)
      task-id                 (assoc :task-id task-id)
      kanban-task-id          (assoc :kanban-task-id kanban-task-id))))

(def ^:private shout-headline
  "The words that open each terminal shout, by exit event."
  {:completed     (fn [_exit] "Completed")
   :truncated     (fn [exit] (str "Truncated (" (name (:termination exit)) ")"))
   :aborted       (fn [exit] (str "Aborted by " (name (or (:killed-by exit) :coordinator))))
   :parked        (fn [exit] (str "Parked awaiting " (or (:awaiter-id exit) "an event")))
   :error         (fn [exit] (str "Loop failed: " (:error exit)))
   :context-death (fn [exit] (str "Context exhausted: " (:error exit)))})

(defn- exit-shout
  "The :hivemind/shout effect announcing a spawn/dispatch exit: the one
   terminal event exit-signal names, its contract :data plus the counts."
  [{:keys [agent-id turns tool-calls] :as payload} default-termination]
  (let [exit                      (payload->exit payload default-termination)
        {:keys [event-type data]} (xs/exit-signal exit)
        headline                  (get shout-headline event-type (constantly (name event-type)))]
    {:agent-id   agent-id
     :event-type event-type
     :message    (str (headline exit) " turns=" turns " tool-calls=" tool-calls)
     :data       (assoc data :turns turns :tool-calls tool-calls)}))

(defn- spawn-completed-effects
  "Pure: build effect map for headless spawn/dispatch completion.

   Fans out to NATS backbone, hivemind shout, and (when task-id) the JVM
   journal. Three distinct fx-ids → re-frame collapses them into a single
   effects map. The shout is :completed for a clean finish and :truncated
   (with :data :termination) for a run a limit stopped.

   The journal write comes FIRST: effects run in map order, and a slow
   hivemind shout ahead of it delayed the entry collect waits on.

   The NATS result is the 500-char preview. The journal, which collect reads,
   records the FULL text (:full-result, falling back to the preview for a
   payload that predates it) with :preview-truncated? / :result-chars, so
   truncation stays a property of the preview only."
  [{:keys [agent-id result task-id run-id full-result] :as payload}]
  (merge (when task-id
           {:journal/record-task-result
            {:task-id task-id
             :ling-id agent-id
             :event   (cond-> {:status    (if (= :parked (:termination payload)) "parked" "completed")
                               :result    (or full-result (:result result))
                               :slave-id  agent-id
                               :timestamp (System/currentTimeMillis)}
                        (:preview-truncated? result) (assoc :preview-truncated? true)
                        (:result-chars result)       (assoc :result-chars (:result-chars result))
                        run-id                       (assoc :run-id run-id))}})
         {:nats/publish-agent-event {:event-type (if (= :parked (:termination payload)) :parked :completed)
                                     :ling-id    agent-id
                                     :result     result
                                     :run-id     run-id
                                     :task-id    task-id}
          :hivemind/shout           (exit-shout payload :completed)}))

(defn- spawn-failed-effects
  "Pure: build effect map for headless spawn/dispatch failure.

   Mirrors `spawn-completed-effects` shape so observers can dispatch on
   `:event-type` alone, journal write first. The NATS event stays :failed;
   the hivemind shout speaks the ling exit contract: :error (with
   :error/type and a short :error text), :context-death for a context
   overflow, or :aborted with :killed-by for a run the coordinator killed."
  [{:keys [agent-id result error-message task-id run-id] :as payload}]
  (merge (when task-id
           {:journal/record-task-result
            {:task-id task-id
             :ling-id agent-id
             :event   {:status    "failed"
                       :error     error-message
                       :result    error-message
                       :slave-id  agent-id
                       :timestamp (System/currentTimeMillis)}}})
         {:nats/publish-agent-event {:event-type :failed
                                     :ling-id    agent-id
                                     :result     (assoc (or result {})
                                                        :error error-message)
                                     :run-id     run-id
                                     :task-id    task-id}
          :hivemind/shout           (exit-shout payload :error)}))

(defn- handle-headless-spawn-completed
  [_coeffects [_ payload]]
  (spawn-completed-effects payload))

(defn- handle-headless-spawn-failed
  [_coeffects [_ payload]]
  (spawn-failed-effects payload))

(defn- handle-headless-dispatch-completed
  [_coeffects [_ payload]]
  (spawn-completed-effects payload))

(defn- handle-headless-dispatch-failed
  [_coeffects [_ payload]]
  (spawn-failed-effects payload))

;; -----------------------------------------------------------------------------
;; Registration
;; -----------------------------------------------------------------------------

(defn- handle-headless-dispatch-timed-out
  "A wait deadline is progress, not a terminal journal/NATS/slot event."
  [_coeffects [_ {:keys [agent-id task-id run-id turns tool-calls]}]]
  {:hivemind/shout {:agent-id agent-id
                    :event-type :progress
                    :message (str "Dispatch collect timed out; still waiting turns=" turns
                                  " tool-calls=" tool-calls)
                    :data {:task-id task-id :run-id run-id :timeout true}}})

(defn register-all!
  "Idempotent registration of hive-agent default handlers.

   Returns the set of registered event-ids. Re-registering replaces prior
   handlers (see `hive.events.multi/register-handler!`)."
  []
  (ev/register-handler! :loop/session-started      handle-session-started)
  (ev/register-handler! :loop/session-ended        handle-session-ended)
  (ev/register-handler! :loop/outcome-finalized    handle-outcome-finalized)
  (ev/register-handler! :transcript/entry-recorded handle-transcript-entry-recorded)
  (ev/register-handler! :transcript/embed-pending  handle-transcript-embed-pending)
  (ev/register-handler! :transcript/embed-ready    handle-transcript-embed-ready)
  (ev/register-handler! :transcript/embed-failed   handle-transcript-embed-failed)
  (ev/register-handler! :headless/status-changed   handle-headless-status-changed)
  (ev/register-handler! :llm/retry-scheduled       handle-llm-retry-scheduled)
  (ev/register-handler! :llm/model-fallback        handle-llm-model-fallback)
  (ev/register-handler! :llm/request-failed        handle-llm-request-failed)
  (ev/register-handler! :budget/cost-accumulated   handle-budget-cost-accumulated)
  (ev/register-handler! :budget/extension-decided  handle-budget-extension-decided)
  (ev/register-handler! :headless/spawn-completed    handle-headless-spawn-completed)
  (ev/register-handler! :headless/spawn-failed       handle-headless-spawn-failed)
  (ev/register-handler! :headless/dispatch-completed handle-headless-dispatch-completed)
  (ev/register-handler! :headless/dispatch-timed-out handle-headless-dispatch-timed-out)
  (ev/register-handler! :headless/dispatch-failed    handle-headless-dispatch-failed)
  #{:loop/session-started
    :loop/session-ended
    :loop/outcome-finalized
    :transcript/entry-recorded
    :transcript/embed-pending
    :transcript/embed-ready
    :transcript/embed-failed
    :headless/status-changed
    :llm/retry-scheduled
    :llm/model-fallback
    :llm/request-failed
    :budget/cost-accumulated
    :budget/extension-decided
    :headless/spawn-completed
    :headless/spawn-failed
    :headless/dispatch-completed
    :headless/dispatch-timed-out
    :headless/dispatch-failed})

;; Deliberately NOT `(defonce registered (register-all!))` -- see the note on
;; the same call in hive-agent.loop.transcript.handlers. A registration under a
;; `defonce` survives the reload that was supposed to replace it, because
;; clj-reload preserves `defonce` and the registry holds function VALUES.
;; `register-all!` is last-writer-wins, so re-running it on every load is both
;; safe and the point. an earlier bug report.
(register-all!)