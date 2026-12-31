(ns hive-agent.runtime.worker
  "Execution owns transcript writes; run-control only observes worker coordinates."
  (:require [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.loop.transcript.store :as store]
            [hive-dsl.result :as result]))

(defprotocol INativeExecution
  (execute! [driver run-id task emit! cancelled?]
    "Block until native execution stops. Emit public messages synchronously.
     Return {:state :succeeded|:failed|:cancelled}; never return with a live producer."))

(defprotocol INativeSessionExecution
  (execute-session! [driver run-id task native-session emit! cancelled?]
    "Execute a turn in a host-owned native session, or create one when nil.
     Return the opaque :native-session with the outcome after producer exit.
     Callers must authorize ownership and serialize turns before using this port.
     A continuation creates a separate run transcript; never rewrite a closed one."))

(defprotocol IModelSelection
  (select-model [driver model]
    "Return a driver whose runs use `model`, or throw when it cannot honour it."))

(defn model-id?
  "A model id a run may request: short, printable, no whitespace."
  [value]
  (and (string? value)
       (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9:_./,-]{0,127}" value))))

(defn with-model
  "DRIVER bound to MODEL, or DRIVER unchanged when no model was requested.
   A requested model a driver cannot select is refused, never ignored."
  [driver model]
  (cond
    (nil? model) driver
    (not (model-id? model))
    (throw (ex-info "Invalid model." {:error :worker/invalid-model}))
    (satisfies? IModelSelection driver) (select-model driver model)
    :else (throw (ex-info "Driver cannot select a model."
                          {:error :worker/model-unsupported}))))

(defprotocol IEffortSelection
  (select-effort [driver effort]
    "Return a driver whose runs reason at canonical EFFORT
     (hive-agent.llm.reasoning/effort-order)."))

(defn with-effort
  "DRIVER bound to canonical EFFORT, or DRIVER unchanged when none was
   requested. A driver with no effort control keeps running at its own
   level and the request is logged as ignored (reasoning/note-ignored-effort),
   never silently dropped; an unknown level is refused."
  [driver effort]
  (cond
    (nil? effort) driver
    (not (contains? reasoning/effort-set effort))
    (throw (ex-info "Invalid effort." {:error :reasoning/invalid-effort :given effort}))
    (satisfies? IEffortSelection driver) (select-effort driver effort)
    :else (do (reasoning/note-ignored-effort :run-control nil effort) driver)))

(defprotocol ITurnLimit
  (limit-turns [driver max-turns]
    "Return a driver whose runs stop once the agent starts more than MAX-TURNS
     tool steps, or throw when it cannot count them."))

(defn with-turn-limit
  "DRIVER capped at MAX-TURNS tool steps, or DRIVER unchanged when no cap was
   requested. A cap a driver cannot enforce is refused, never ignored."
  [driver max-turns]
  (cond
    (nil? max-turns) driver
    (not (pos-int? max-turns))
    (throw (ex-info "Invalid turn limit." {:error :worker/invalid-turn-limit}))
    (satisfies? ITurnLimit driver) (limit-turns driver max-turns)
    :else (throw (ex-info "Driver cannot limit turns."
                          {:error :worker/turn-limit-unsupported}))))

(defn turn-gate
  "Step accounting for one run capped at MAX-TURNS (nil: uncapped).
   :step! records a tool step, :over? answers whether the cap was passed and
   :stop? is CANCELLED? widened by it, for the driver's wait loops."
  [max-turns cancelled?]
  (let [steps (atom 0)
        over? #(boolean (and max-turns (> @steps max-turns)))]
    {:step! #(swap! steps inc)
     :over? over?
     :stop? #(or (cancelled?) (over?))}))

(defn capped
  "OUTCOME, or the turn-limit failure when GATE's cap was passed."
  [gate outcome]
  (if ((:over? gate))
    {:state :failed :error :run/turn-limit}
    outcome))

(defn checked [reply error]
  (if (and (map? reply) (contains? reply :ok))
    (:ok reply)
    (throw (ex-info "Transcript operation failed." {:error error}))))

(defn- final-status
  "Build terminal run status from the sealed cursor and the driver's outcome."
  [cursor outcome]
  (cond-> {:run/state (:state outcome)
           :run/cursor cursor :run/final-cursor cursor}
    (and (= :succeeded (:state outcome)) (string? (:answer outcome)))
    (assoc :run/answer (:answer outcome))
    (= :failed (:state outcome))
    (assoc :run/error (cond-> {:error/type (or (:error outcome) :worker/provider-failed)}
                        (string? (:message outcome))
                        (assoc :error/message (:message outcome))))))

(defn- notify-terminal!
  "Invoke the optional terminal callback without letting observer failures affect the run."
  [terminal! final]
  (when terminal!
    (try (terminal! final)
         (catch Exception _ nil))))

(defn start!
  "Start one owned worker. store-factory returns Result<ITranscriptStore>.
   A failed close leaves an observable nonterminal fault; it cannot certify a cursor."
  ([driver store-factory run-id agent-id task]
   (start! driver store-factory run-id agent-id task {}))
  ([driver store-factory run-id agent-id task {:keys [native-session started! completion! terminal!]}]
  (let [status (atom {:run/state :queued :run/cursor {:turn 0}})
        done (promise)
        cancelled (atom false)
        worker (future
                 (let [sink (atom nil)
                       gate (Object.)
                       sealed (atom false)
                       turn (atom 0)
                       emit! (fn [{:keys [role content]}]
                               (locking gate
                                 (when @sealed
                                   (throw (ex-info "Transcript writer closed." {:error :worker/closed})))
                                 (when-not (and (#{:user :assistant :tool :system} role)
                                                (string? content) (<= (count content) 1048576))
                                   (throw (ex-info "Invalid public message." {:error :worker/invalid-event})))
                                 (let [next-turn (inc @turn)]
                                   (checked (store/append-entry!
                                              @sink
                                              {:transcript/agent-id agent-id
                                               :transcript/turn next-turn
                                               :transcript/role role
                                               :transcript/content content
                                               :transcript/cost-usd 0.0
                                               :transcript/timestamp (System/currentTimeMillis)})
                                            :worker/append-failed)
                                   (reset! turn next-turn)
                                   (swap! status assoc :run/cursor {:turn next-turn}))))
                       outcome (try
                                 (reset! sink (checked (store-factory agent-id) :worker/open-failed))
                                 (when-not (satisfies? store/ITranscriptStore @sink)
                                   (throw (ex-info "Invalid transcript store." {})))
                                 (swap! status assoc :run/state :running)
                                 (emit! {:role :user :content task})
                                 (when started!
                                   (try (started!) (catch Exception _ nil)))
                                 (let [out (cond
                                             @cancelled {:state :cancelled}
                                             (satisfies? INativeSessionExecution driver)
                                             (execute-session! driver run-id task native-session emit! #(deref cancelled))
                                             native-session
                                             (throw (ex-info "Native continuation unavailable." {}))
                                             :else (execute! driver run-id task emit! #(deref cancelled)))]
                                   (if (#{:succeeded :failed :cancelled} (:state out))
                                     out
                                     {:state :failed :error :worker/invalid-outcome}))
                                 (catch Exception _
                                   {:state :failed :error :worker/execution-failed}))]
                   (locking gate
                     (reset! sealed true)
                     (try
                       (when-not @sink
                         (throw (ex-info "No transcript to close." {})))
                       (checked (store/close! @sink) :worker/close-failed)
                       ;; No writer can advance after this terminal publication.
                       (let [final (final-status {:turn @turn} outcome)]
                         (when completion!
                           (checked (completion! final outcome) :worker/checkpoint-failed))
                         (reset! status final)
                         (deliver done (result/ok final))
                         (notify-terminal! terminal! final))
                       (catch Exception e
                         (let [error (if (= :worker/checkpoint-failed (:error (ex-data e)))
                                       :worker/checkpoint-failed :worker/close-failed)]
                           (swap! status assoc :run/error {:error/type error})
                           (deliver done (result/err error))))))))]
    {:status status :done done :cancelled cancelled :worker worker})))
