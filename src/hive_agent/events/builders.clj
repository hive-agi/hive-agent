(ns hive-agent.events.builders
  "Pure builders for hive-agent domain events."
  (:require [hive-agent.events.taxonomy :as taxonomy]
            [hive-agent.events.schema :as eschema]
            [malli.core :as m]
            [hive-agent.loop.exit-signal :as xs]))

(defn event
  "Build a hive-agent domain event vector.

   Payloads always carry :event/id and :event/context so downstream handlers can
   filter without re-deriving taxonomy from the keyword namespace."
  [event-id payload]
  (let [context (get taxonomy/event-taxonomy event-id)]
    (when-not context
      (throw (ex-info "Unknown hive-agent event" {:event-id event-id})))
    [event-id (assoc payload
                     :event/id event-id
                     :event/context context)]))

;; Contract — inert data until a scoped malli.instrument enables it. EventId is
;; DERIVED from taxonomy/event-taxonomy, so this states the same guard `event`
;; already enforces at runtime rather than a second copy of the vocabulary.
(m/=> event [:=> [:cat eschema/EventId :map] eschema/DomainEvent])

(defn session-started
  "The session's opening event. :project-id is the ling's PROJECT SCOPE and it
   is load bearing: the transcript store is partitioned <root>/<project>/<agent>,
   and this event is what creates it. An event without one files the agent under
   `layout/default-project-id` (\"global\"), where every ling shares one
   directory and a project-scoped transcript query finds nothing."
  [{:keys [agent-id model task project-id]}]
  (event :loop/session-started
         {:agent-id   agent-id
          :model      model
          :project-id project-id
          :task       (subs (str task) 0 (min 200 (count (str task))))}))

(defn session-ended
  "The session's closing event. A parked run carries :successor-id, the id of
   the ling that continues it (M4), so a follower that sees the outcome knows
   where the run went."
  [{:keys [agent-id turns outcome successor-id]}]
  (event :loop/session-ended
         (cond-> {:agent-id agent-id
                  :turns    turns
                  :outcome  outcome}
           (some? successor-id) (assoc :successor-id (str successor-id)))))

(defn turn-started [{:keys [agent-id turn strategy]}]
  (event :loop/turn-started
         {:agent-id agent-id
          :turn     turn
          :strategy strategy}))

(defn llm-response-received [{:keys [agent-id turn model response]}]
  (event :llm/response-received
         {:agent-id    agent-id
          :turn        turn
          :model       model
          :error?      (boolean (:error response))
          :tool-calls  (count (:tool_calls response))
          :content-len (count (str (:content response)))}))

(defn tool-execution-requested [{:keys [agent-id turn tool-calls]}]
  (event :tools/execution-requested
         {:agent-id   agent-id
          :turn       turn
          :tool-calls (mapv #(get-in % [:function :name]) tool-calls)
          :count      (count tool-calls)}))

(defn tool-execution-completed [{:keys [agent-id turn tool-results]}]
  (event :tools/execution-completed
         {:agent-id agent-id
          :turn     turn
          :count    (count tool-results)}))

(defn transcript-entry-recorded
  "Accepts explicit :content/:tool-calls, falling back to projecting the
   legacy :response shape.

   :project-id rides along for the LAZY store path: when no store is registered
   (the session-started event was missed, or its store was swept), this event is
   what re-creates one, and it must re-create it in the same partition."
  [{:keys [agent-id turn role cost-usd response content tool-calls project-id
           thinking tool-call-id tool-name ok? duration-ms kanban-task-id]}]
  (event :transcript/entry-recorded
         (cond-> {:agent-id   agent-id
                  :turn       turn
                  :role       role
                  :project-id project-id
                  :cost-usd   (or cost-usd 0.0)
                  :error?     (boolean (:error response))
                  :tool-calls (or tool-calls (:tool_calls response))
                  :content    (or content (:content response) "")}
           ;; Additive (2026-09-30): the turn's reasoning and, on a tool row,
           ;; which call it answers and how it went. Absent keys stay absent.
           (or thinking (:reasoning response)) (assoc :thinking (or thinking (:reasoning response)))
           tool-call-id                        (assoc :tool-call-id tool-call-id)
           tool-name                           (assoc :tool-name tool-name)
           (boolean? ok?)                      (assoc :ok? ok?)
           (number? duration-ms)               (assoc :duration-ms duration-ms)
           ;; Additive (2026-12-06): the card the run serves, when it serves one.
           (some? kanban-task-id)              (assoc :kanban-task-id (str kanban-task-id)))))

(defn transcript-embed-pending
  "Emitted after a transcript entry's structural commit lands. Carries the
   `:vec-storage-id` watermark so embed/upsert effects can find the row again.
   Backend-neutral — any vector index adapter consumes this id."
  [{:keys [agent-id project-id turn vec-storage-id content role]}]
  (event :transcript/embed-pending
         {:agent-id       agent-id
          :project-id     (or project-id "global")
          :turn           (long (or turn 0))
          :vec-storage-id (str vec-storage-id)
          :role           (some-> role name)
          :content        (or content "")}))

(defn transcript-embed-failed
  "Emitted when the embed/upsert path errs; structural flips :failed and
   sweeper increments :embedding-attempts."
  [{:keys [agent-id vec-storage-id turn error-message attempts]}]
  (event :transcript/embed-failed
         {:agent-id       agent-id
          :vec-storage-id (str vec-storage-id)
          :turn           (long (or turn 0))
          :attempts       (long (or attempts 0))
          :error-message  (str error-message)}))

(defn transcript-embed-ready
  "Emitted after a successful vector-index upsert; structural store should
   flip `:transcript/embedding-status` from :pending → :ready."
  [{:keys [agent-id vec-storage-id turn]}]
  (event :transcript/embed-ready
         {:agent-id       agent-id
          :vec-storage-id (str vec-storage-id)
          :turn           (long (or turn 0))}))

(defn outcome-finalized [{:keys [agent-id outcome turns cost-usd kg-stats]}]
  (event :loop/outcome-finalized
         {:agent-id agent-id
          :outcome  outcome
          :turns    (or turns 0)
          :cost-usd (or cost-usd 0.0)
          :kg-stats kg-stats}))

(defn message-queued
  "A message was queued for a running loop (its inbox accepted it): it is
   injected as a user message at the run's next turn boundary. ORIGIN is the
   structured {:origin/kind :origin/principal} the transport stamped; :from
   is its principal, rendered for readers that want a bare string. :text is
   the message as sent, :chars its length. A caller that passes only :from
   (an older path) gets the coordinator kind."
  [{:keys [agent-id from text origin]}]
  (let [origin (or origin {:origin/kind :coordinator :origin/principal (str (or from "coordinator"))})]
    (event :loop/message-queued
           {:agent-id agent-id
            :origin   origin
            :from     (str (:origin/principal origin))
            :text     (str text)
            :chars    (count (str text))})))

(defn message-delivered
  "A queued message was drained into a request: the loop read it at a turn
   boundary, so the sender knows it arrived. :text is the message as sent."
  [{:keys [agent-id text]}]
  (event :loop/message-delivered
         {:agent-id agent-id
          :text     (str text)
          :chars    (count (str text))}))

(defn message-dropped
  "A queued message was never read: the run ended with it still waiting. :text
   is the message as sent."
  [{:keys [agent-id text]}]
  (event :loop/message-dropped
         {:agent-id agent-id
          :text     (str text)
          :chars    (count (str text))}))

(defn llm-request-started [{:keys [agent-id turn model attempt messages cache-blocks]}]
  (event :llm/request-started
         (cond-> {:agent-id agent-id
                  :turn     turn
                  :model    model
                  :attempt  (or attempt 0)}
           messages     (assoc :messages (long messages))
           cache-blocks (assoc :cache-blocks (long cache-blocks)))))

(defn llm-request-failed [{:keys [agent-id turn model attempts error-message]}]
  (event :llm/request-failed
         {:agent-id      agent-id
          :turn          turn
          :model         model
          :attempts      (or attempts 0)
          :error-message (str error-message)}))

(defn llm-retry-scheduled [{:keys [agent-id turn model attempt delay-ms category]}]
  (event :llm/retry-scheduled
         {:agent-id agent-id
          :turn     turn
          :model    model
          :attempt  attempt
          :delay-ms delay-ms
          :category category}))

(defn llm-model-fallback [{:keys [agent-id turn from to reason]}]
  (event :llm/model-fallback
         {:agent-id agent-id
          :turn     turn
          :from     from
          :to       to
          :reason   reason}))

(defn llm-auth-refreshed [{:keys [agent-id turn attempt success? spoof-reapplied?]}]
  (event :llm/auth-refreshed
         {:agent-id         agent-id
          :turn             turn
          :attempt          (or attempt 0)
          :success?         (boolean success?)
          :spoof-reapplied? (boolean spoof-reapplied?)}))

(defn llm-request-malformed [{:keys [agent-id turn status orphan-count detail]}]
  (event :llm/request-malformed
         {:agent-id     agent-id
          :turn         turn
          :status       status
          :orphan-count (or orphan-count 0)
          :detail       detail}))

(defn kg-compression-requested [{:keys [agent-id turn message-count]}]
  (event :kg/compression-requested
         {:agent-id      agent-id
          :turn          turn
          :message-count (or message-count 0)}))

(defn kg-compression-completed [{:keys [agent-id turn before-count after-count tokens]}]
  (event :kg/compression-completed
         {:agent-id     agent-id
          :turn         turn
          :before-count (or before-count 0)
          :after-count  (or after-count 0)
          :tokens       (or tokens 0)}))

(defn kg-compaction-repaired [{:keys [agent-id turn diagnosis]}]
  (event :kg/compaction-repaired
         {:agent-id  agent-id
          :turn      turn
          :diagnosis diagnosis}))

(defn headless-status-changed
  "Build a slave transition with safe diagnostic scalars. A native run may
   also carry its lifecycle coordinates and public final answer."
  [{:keys [agent-id status backend] :as payload}]
  (event :headless/status-changed
         (merge {:agent-id agent-id :status status :backend backend}
                (select-keys payload [:error/type :recovery/rail :provider :message :wire-tail :native-run])
                (when-let [http-status (:http-status payload)]
                  {:http-status http-status}))))

(defn budget-cost-accumulated
  "A turn's cost was metered. :delta-usd / :total-usd are nil when the call
   (or any call of the run) was on a model with no known price: unknown is
   carried as nil, never as 0. The token split travels with it:
   :prompt-tokens :completion-tokens :cache-read-tokens :cache-write-tokens
   :fresh-input-tokens (run totals) and :delta-tokens (this turn's split)."
  [{:keys [agent-id turn delta-usd total-usd tokens] :as payload}]
  (event :budget/cost-accumulated
         (merge {:agent-id  agent-id
                 :turn      turn
                 :delta-usd (some-> delta-usd double)
                 :total-usd (some-> total-usd double)
                 :tokens    (or tokens 0)}
                (select-keys payload [:prompt-tokens :completion-tokens
                                      :cache-read-tokens :cache-write-tokens
                                      :fresh-input-tokens :unpriced-calls
                                      :delta-tokens :model]))))

(defn budget-extension-decided
  "A turn-extension request was answered: by the policy judge, a second
   agent (:llm), or an external constrain!. One event per decision, granted
   or denied, so a run's turn history is reconstructible from the journal.
   Minutes asked for and given are named only when there are any."
  [{:keys [agent-id turn source requested granted verdict judge rationale used limit
           minutes-asked minutes]}]
  (event :budget/extension-decided
         (cond-> {:agent-id  agent-id
                  :turn      (long (or turn 0))
                  :source    (or source :agent)
                  :requested (long (or requested 0))
                  :granted   (long (or granted 0))
                  :verdict   verdict
                  :judge     judge
                  :rationale (str rationale)
                  :used      (long (or used 0))
                  :limit     (long (or limit 0))}
           minutes-asked (assoc :minutes-asked minutes-asked)
           minutes       (assoc :minutes minutes))))

(defn presence-announced
  "Pure builder for `:presence/announced`. Emitted when a peer appears in a
   presence ORMap (either local announce! or merged-in remote)."
  [{:keys [peer-id persona-id capabilities timestamp]}]
  (event :presence/announced
         {:peer-id      peer-id
          :persona-id   persona-id
          :capabilities (or capabilities [])
          :timestamp    (or timestamp (System/currentTimeMillis))}))

(defn presence-departed
  "Pure builder for `:presence/departed`. Emitted when a peer is removed from
   the presence ORMap (local depart! or observed tombstone after merge)."
  [{:keys [peer-id reason timestamp]}]
  (event :presence/departed
         {:peer-id   peer-id
          :reason    (or reason :unknown)
          :timestamp (or timestamp (System/currentTimeMillis))}))

(def preview-chars
  "How many characters of a result the wire preview (NATS, sanitized :result)
   keeps. A preview only: the full text rides beside it as :full-result and is
   what the task journal records for collect."
  500)

(defn result-evidence
  "Pure: the evidence a raw loop RESULT carries about its own text, never
   truncated. Returns nil for a nil result, else
   {:full-result string :result-chars n :preview-truncated? bool} where
   :full-result is the whole text the preview was cut from, and
   :preview-truncated? says whether the 500-char preview lost any of it.
   Truncation is a property of the preview, never of the recorded result."
  [result]
  (when (some? result)
    (let [s (str (or (:result result) result))
          n (count s)]
      {:full-result        s
       :result-chars       n
       :preview-truncated? (> n preview-chars)})))

(defn- sanitize-result
  "Limit :result content size to <=500 chars and strip non-essential keys.
   Returns nil when input is nil. Truthy keys preserved verbatim except
   :result and :result-string which are length-capped.

   A truncated run stays recognisable on the wire: :max-turns? and the turn
   lease (:budget, a small summary map) ride along, so a wave sink and the
   belt can tell a worker that ran out from one that finished.

   The cap is a PREVIEW: :preview-truncated? and :result-chars say when it cut
   anything, and the full text travels separately (see `result-evidence`)."
  [result]
  (when (some? result)
    (let [{:keys [full-result result-chars preview-truncated?]} (result-evidence result)
          s full-result
          capped (if preview-truncated? (subs s 0 preview-chars) s)]
      (cond-> {:status        (cond
                                (:error result)   :failed
                                (:timeout result) :timeout
                                :else             :completed)
               :turns         (:turns result)
               :tool-calls    (or (:tool-calls-made result) (:tool-calls result))
               :result        capped
               :error?        (boolean (:error result))
               :timeout?      (boolean (:timeout result))}
        preview-truncated?            (assoc :preview-truncated? true
                                             :result-chars result-chars)
        (true? (:max-turns? result)) (assoc :max-turns? true)
        (map? (:budget result))       (assoc :budget (:budget result))
        (map? (:chat-point result))   (assoc :chat-point (select-keys (:chat-point result) [:run-id :resumable? :tip]))))))

(defn- exit-payload
  "`base` (a headless exit builder's own fields) over the exit-signal
   exit-scope of `payload`: the termination, killer, error type, the loop's
   run id and the routing scope survive the event hop to the shout handler.
   Without them a coordinator kill reads as an :error under \"global\" and a
   failed run is heard twice, once per emit path."
  [payload base]
  (merge (xs/exit-scope payload) base))

(defn headless-spawn-completed [{:keys [agent-id turns tool-calls result task-id run-id termination] :as payload}]
  (event :headless/spawn-completed
         (exit-payload payload
                       (cond-> {:agent-id    agent-id
                                :turns       (or turns 0)
                                :tool-calls  (or tool-calls 0)
                                :result      (sanitize-result result)
                                :full-result (:full-result (result-evidence result))
                                :task-id     task-id
                                :run-id      run-id}
                         termination (assoc :termination termination)))))

(defn headless-spawn-failed
  "Keep safe provider/status/rail evidence through the exit event for
   collect even when the loop session is deregistered."
  [{:keys [agent-id turns tool-calls result error-message task-id run-id] :as payload}]
  (event :headless/spawn-failed
         (exit-payload payload
                       {:agent-id      agent-id
                        :turns         (or turns 0)
                        :tool-calls    (or tool-calls 0)
                        :result        (sanitize-result result)
                        :error-cause   (select-keys (:error-cause result)
                                                    [:provider :status :recovery/rail :message])
                        :error-message (str error-message)
                        :task-id       task-id
                        :run-id        run-id})))

(defn headless-dispatch-completed [{:keys [agent-id turns tool-calls result task-id run-id termination] :as payload}]
  (event :headless/dispatch-completed
         (exit-payload payload
                       (cond-> {:agent-id    agent-id
                                :turns       (or turns 0)
                                :tool-calls  (or tool-calls 0)
                                :result      (sanitize-result result)
                                :full-result (:full-result (result-evidence result))
                                :task-id     task-id
                                :run-id      run-id}
                         termination (assoc :termination termination)))))

(defn headless-dispatch-timed-out
  "The dispatch collect deadline elapsed; the run is still live. No terminal
   journal entry or completion shout is produced for this observation."
  [{:keys [agent-id task-id run-id turns tool-calls]}]
  (event :headless/dispatch-timed-out
         {:agent-id agent-id
          :task-id task-id
          :run-id run-id
          :turns (or turns 0)
          :tool-calls (or tool-calls 0)}))

(defn headless-dispatch-failed
  "Keep the classified cause's safe diagnostics through the event boundary;
   the result itself is bounded for NATS but collect needs provider/status."
  [{:keys [agent-id turns tool-calls result error-message task-id run-id] :as payload}]
  (event :headless/dispatch-failed
         (exit-payload payload
                       {:agent-id      agent-id
                        :turns         (or turns 0)
                        :tool-calls    (or tool-calls 0)
                        :result        (sanitize-result result)
                        :error-cause   (select-keys (:error-cause result)
                                                    [:provider :status :recovery/rail :message])
                        :error-message (str error-message)
                        :task-id       task-id
                        :run-id        run-id})))

;; =============================================================================
;; Contracts: each builder yields ITS event id and context, with typed fields
;; =============================================================================

(defn- ev
  "Schema of the event vector EVENT-ID builds: its id, its taxonomy context
   and FIELDS, over an open payload map."
  [event-id & fields]
  [:tuple [:= event-id]
   (into [:map [:event/id [:= event-id]]
          [:event/context [:= (get taxonomy/event-taxonomy event-id)]]]
         fields)])

(def ^:private Payload [:map-of :keyword :any])
(def ^:private Count [:int {:min 0}])
(def ^:private Usd [:or :double :int])

(def ResultEvidence
  [:map {:closed true} [:full-result :string] [:result-chars Count] [:preview-truncated? :boolean]])

(def SanitizedResult
  [:maybe [:map [:status [:enum :failed :timeout :completed]]
           [:result [:string {:max 500}]] [:error? :boolean] [:timeout? :boolean]]])

(m/=> session-started
  [:=> [:cat Payload] (ev :loop/session-started [:task [:string {:max 200}]])])
(m/=> session-ended [:=> [:cat Payload] (ev :loop/session-ended)])
(m/=> turn-started [:=> [:cat Payload] (ev :loop/turn-started)])
(m/=> llm-response-received
  [:=> [:cat Payload] (ev :llm/response-received [:error? :boolean] [:tool-calls Count] [:content-len Count])])
(m/=> tool-execution-requested
  [:=> [:cat Payload] (ev :tools/execution-requested [:tool-calls [:vector :any]] [:count Count])])
(m/=> tool-execution-completed [:=> [:cat Payload] (ev :tools/execution-completed [:count Count])])
(m/=> transcript-entry-recorded
  [:=> [:cat Payload] (ev :transcript/entry-recorded [:cost-usd Usd] [:error? :boolean] [:content :any])])
(m/=> transcript-embed-pending
  [:=> [:cat Payload] (ev :transcript/embed-pending [:project-id :any] [:turn :int] [:vec-storage-id :string]
                          [:role [:maybe :string]] [:content :any])])
(m/=> transcript-embed-failed
  [:=> [:cat Payload] (ev :transcript/embed-failed [:vec-storage-id :string] [:turn :int] [:attempts :int]
                          [:error-message :string])])
(m/=> transcript-embed-ready
  [:=> [:cat Payload] (ev :transcript/embed-ready [:vec-storage-id :string] [:turn :int])])
(m/=> outcome-finalized
  [:=> [:cat Payload] (ev :loop/outcome-finalized [:turns :any] [:cost-usd :any])])
(m/=> message-queued
  [:=> [:cat Payload] (ev :loop/message-queued [:from :string] [:text :string] [:chars Count])])
(m/=> message-delivered
  [:=> [:cat Payload] (ev :loop/message-delivered [:text :string] [:chars Count])])
(m/=> message-dropped
  [:=> [:cat Payload] (ev :loop/message-dropped [:text :string] [:chars Count])])
(m/=> llm-request-started
  [:=> [:cat Payload] (ev :llm/request-started [:attempt :any]
                          [:messages {:optional true} :int] [:cache-blocks {:optional true} :int])])
(m/=> llm-request-failed
  [:=> [:cat Payload] (ev :llm/request-failed [:attempts :any] [:error-message :string])])
(m/=> llm-retry-scheduled [:=> [:cat Payload] (ev :llm/retry-scheduled)])
(m/=> llm-model-fallback [:=> [:cat Payload] (ev :llm/model-fallback)])
(m/=> llm-auth-refreshed
  [:=> [:cat Payload] (ev :llm/auth-refreshed [:success? :boolean] [:spoof-reapplied? :boolean])])
(m/=> llm-request-malformed [:=> [:cat Payload] (ev :llm/request-malformed [:orphan-count :any])])
(m/=> kg-compression-requested [:=> [:cat Payload] (ev :kg/compression-requested [:message-count :any])])
(m/=> kg-compression-completed
  [:=> [:cat Payload] (ev :kg/compression-completed [:before-count :any] [:after-count :any] [:tokens :any])])
(m/=> kg-compaction-repaired [:=> [:cat Payload] (ev :kg/compaction-repaired)])
(m/=> headless-status-changed [:=> [:cat Payload] (ev :headless/status-changed)])
(m/=> budget-cost-accumulated
  [:=> [:cat Payload] (ev :budget/cost-accumulated [:delta-usd :any] [:total-usd :any] [:tokens :any])])
(m/=> budget-extension-decided
  [:=> [:cat Payload] (ev :budget/extension-decided [:turn :int] [:requested :int] [:granted :int]
                          [:rationale :string] [:used :int] [:limit :int])])
(m/=> presence-announced
  [:=> [:cat Payload] (ev :presence/announced [:capabilities :any] [:timestamp :int])])
(m/=> presence-departed
  [:=> [:cat Payload] (ev :presence/departed [:reason :any] [:timestamp :int])])
(m/=> result-evidence [:=> [:cat :any] [:maybe ResultEvidence]])
(m/=> headless-spawn-completed
  [:=> [:cat Payload] (ev :headless/spawn-completed [:turns :any] [:tool-calls :any] [:result SanitizedResult]
                          [:full-result [:maybe :string]])])
(m/=> headless-spawn-failed
  [:=> [:cat Payload] (ev :headless/spawn-failed [:result SanitizedResult] [:error-cause :map]
                          [:error-message :string])])
(m/=> headless-dispatch-completed
  [:=> [:cat Payload] (ev :headless/dispatch-completed [:result SanitizedResult] [:full-result [:maybe :string]])])
(m/=> headless-dispatch-timed-out
  [:=> [:cat Payload] (ev :headless/dispatch-timed-out [:turns :any] [:tool-calls :any])])
(m/=> headless-dispatch-failed
  [:=> [:cat Payload] (ev :headless/dispatch-failed [:result SanitizedResult] [:error-cause :map]
                          [:error-message :string])])