(ns hive-agent.runtime.native-control
  "Run-control facade over transcript-owning native workers."
  (:require [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.ports.run-control :as run]
            [hive-agent.runtime.worker :as worker]
            [hive-dsl.result :as result]
            [hive-agent.runtime.checkpoint :as checkpoint]
            [hive-agent.catchup.persona-lens :as persona]
            [hive-agent.loop.events.bridge :as loop-events]))

(defn owned [runs handle]
  (let [entry (get @runs (:run/id handle))]
    (when (= handle (:handle entry)) entry)))

(defn saved-status [checkpoint adapter handle]
  (let [saved (when (and checkpoint (= adapter (:run/adapter handle)))
                (:ok (checkpoint/read-completion checkpoint
                       (get-in handle [:run/transcript-ref :agent-id]))))]
    (if (and saved (= handle (:handle saved)))
      (result/ok (:status saved))
      (result/err :run/not-found))))

(defn live-owner
  "The run-id of a non-terminal run owned by AGENT-ID in RUNS, or nil.

   RUNS is a snapshot {run-id {:handle RunHandle :status RunStatus}}; a run is
   owned by the agent named at [:handle :run/transcript-ref :agent-id]. Pure."
  [runs agent-id]
  (some (fn [[id {:keys [handle status]}]]
          (when (and (= agent-id (get-in handle [:run/transcript-ref :agent-id]))
                     (not (run/terminal? status)))
            id))
        runs))

(defn runs-snapshot
  "RUNS (run-id -> owned entry) as the {run-id {:handle :status}} value
   `live-owner` reads, each status dereferenced once."
  [runs]
  (into {} (map (fn [[id entry]] [id {:handle (:handle entry) :status @(:status entry)}]))
        runs))

(defn- valid-run-limits? [spec]
  (or (not (contains? spec :run/limits))
      (and (every? #{:max-turns} (keys (:run/limits spec)))
           (or (nil? (get-in spec [:run/limits :max-turns]))
               (pos-int? (get-in spec [:run/limits :max-turns]))))))

(defn- valid-option-values?
  "True when every option present in OPTS (a :run/opts map) holds an
   admissible value: :model a model id, :effort a canonical effort, :persona a
   map with a CHECKPOINT able to keep it. An absent option passes."
  [checkpoint opts]
  (and (or (not (contains? opts :model))
           (worker/model-id? (:model opts)))
       (or (not (contains? opts :effort))
           (contains? reasoning/effort-set (:effort opts)))
       (or (not (contains? opts :persona))
           (and (map? (:persona opts))
                (satisfies? checkpoint/IRunCheckpoint checkpoint)))))

(defn- valid-run-options? [{:keys [checkpoint]} spec]
  (or (not (contains? spec :run/opts))
      (and (map? (:run/opts spec))
           (every? #{:persona :model :effort} (keys (:run/opts spec)))
           (valid-option-values? checkpoint (:run/opts spec)))))

(defn- admissible-run-spec? [{:keys [adapter] :as ports} spec]
  (and (run/valid-run-spec? spec)
       (every? #{:run/agent-id :run/task :run/adapter :run/opts :run/limits} (keys spec))
       (valid-run-limits? spec)
       (valid-run-options? ports spec)
       (= adapter (:run/adapter spec))
       (checkpoint/identity? (:run/agent-id spec))
       (<= 1 (count (:run/task spec)) 65536)))

(defn- continuation-available? [{:keys [adapter driver checkpoint]} parent]
  (and (run/valid-run-handle? parent)
       (= adapter (:run/adapter parent))
       (satisfies? checkpoint/IRunSuccessor checkpoint)
       (satisfies? worker/INativeSessionExecution driver)))

(defn- admission-refusal [{:keys [driver] :as ports} spec parent]
  (cond
    (not (admissible-run-spec? ports spec))
    (result/err :run/unsupported-spec)
    (and parent (not (continuation-available? ports parent)))
    (result/err :run/continuation-unavailable)
    (and (get-in spec [:run/opts :model])
         (not (satisfies? worker/IModelSelection driver)))
    (result/err :run/model-unsupported)
    (and (get-in spec [:run/limits :max-turns])
         (not (satisfies? worker/ITurnLimit driver)))
    (result/err :run/turn-limit-unsupported)))

(defn- occupied-refusal [{:keys [runs stopped]} spec]
  (when (or @stopped (live-owner (runs-snapshot @runs) (:run/agent-id spec)))
    (result/err (if @stopped :run/stopped :run/agent-already-owned))))

(defn- select-persona [{:keys [checkpoint]} spec parent]
  (let [saved-persona (when parent
                        (get-in (checkpoint/read-completion checkpoint
                                  (get-in parent [:run/transcript-ref :agent-id]))
                                [:ok :persona]))]
    (or (get-in spec [:run/opts :persona]) saved-persona)))

(defn- terminal-status [status]
  (case (:run/state status)
    :succeeded :idle
    :failed :error
    :cancelled :killed))

(defn- completion-record [{:keys [handle persona-lens]} status outcome]
  ;; The full answer lives in the transcript and the observed live outcome, not
  ;; in the small, bounded completion checkpoint.
  (cond-> {:handle handle :status (dissoc status :run/answer)}
    persona-lens (assoc :persona persona-lens)
    (:native-session outcome) (assoc :native-session (:native-session outcome))))

(defn- completion-callback [{:keys [checkpoint] :as run}]
  (fn [status outcome]
    (if checkpoint
      (checkpoint/save! checkpoint (:agent-id run)
                        (completion-record run status outcome))
      (result/ok nil))))

(defn- status-event [{:keys [agent-id id handle]} status & [outcome]]
  (let [err (:run/error outcome)]
    (cond-> {:agent-id agent-id :status status :backend :hive-agent}
      (= :agy (:run/adapter handle))
      (assoc :native-run (cond-> {:run-id id}
                          (:run/answer outcome) (assoc :answer (:run/answer outcome))))
      (:error/type err) (assoc :error/type (:error/type err)
                               :message (or (:error/message err) (str (:error/type err)))))))

(defn- terminal-callback [run]
  (fn [status]
    (loop-events/headless-status-changed!
     (status-event run (terminal-status status) status))))

(defn- worker-callbacks [run]
  (cond-> {:native-session (:native-session run)
           :completion! (completion-callback run)
           :terminal! (terminal-callback run)}
    (= :agy (get-in run [:handle :run/adapter]))
    (assoc :started! #(loop-events/headless-status-changed! (status-event run :working)))))

(defn- register-persona-lenses! [{:keys [id agent-id selected-persona]}]
  (let [persona-lens (when selected-persona
                       (persona/register-persona-lens! agent-id selected-persona))]
    (when persona-lens
      (persona/register-persona-lens! id persona-lens))
    persona-lens))

(defn- unregister-persona-lenses! [{:keys [id agent-id persona-lens]}]
  (when persona-lens
    (persona/unregister-persona-lens! agent-id)
    (persona/unregister-persona-lens! id)))

(defn- configured-driver [{:keys [driver]} spec]
  (-> driver
      (worker/with-model (get-in spec [:run/opts :model]))
      (worker/with-effort (get-in spec [:run/opts :effort]))
      (worker/with-turn-limit (get-in spec [:run/limits :max-turns]))))

(defn- start-execution! [{:keys [ports spec] :as run}]
  (try
    (worker/start! (configured-driver ports spec) (:store-factory ports)
                   (:id run) (:agent-id run) (:run/task spec)
                   (worker-callbacks run))
    (catch Exception e
      (unregister-persona-lenses! run)
      (throw e))))

(defn- claimed-run [{:keys [adapter checkpoint] :as ports} spec parent]
  (let [claim (if parent
                (checkpoint/claim-successor! checkpoint parent (:run/agent-id spec))
                (result/ok nil))]
    (if (:error claim)
      claim
      (let [id (str (java.util.UUID/randomUUID))
            handle {:run/id id :run/adapter adapter
                    :run/transcript-ref {:agent-id (:run/agent-id spec) :cursor {:turn 0}}}]
        (result/ok {:ports ports :spec spec :id id :handle handle
                    :agent-id (:run/agent-id spec) :checkpoint checkpoint
                    :native-session (:ok claim)
                    :selected-persona (select-persona ports spec parent)})))))

(defn- register-execution! [{:keys [ports id handle] :as run}]
  (let [run (assoc run :persona-lens (register-persona-lenses! run))
        execution (start-execution! run)]
    (swap! (:runs ports) assoc id (assoc execution :handle handle))
    (result/ok handle)))

(defn- start-claimed-run! [ports spec parent]
  (let [claim (claimed-run ports spec parent)]
    (if (:error claim)
      claim
      (register-execution! (:ok claim)))))

(defn- start-unoccupied! [{:keys [runs] :as ports} spec parent]
  (locking runs
    (or (occupied-refusal ports spec)
        (start-claimed-run! ports spec parent))))

(defn start-owned!
  "Admit SPEC (a continuation of PARENT when non-nil) and start its worker.

   Refuses :run/agent-already-owned only while `live-owner` names a
   non-terminal run for the same agent; a terminal or never-started run does
   not hold the agent id."
  [ports spec parent]
  (or (admission-refusal ports spec parent)
      (start-unoccupied! ports spec parent)))

(defn refused
  "The err Result the control's preflight port returns, or nil to admit.
   Consulted before any claim, transcript or process exists, so an operator
   configuration that no longer holds (a deleted workspace) is refused by
   name (:runtime/missing-path) instead of failing inside the sandbox."
  [{:keys [preflight]}]
  (when preflight
    (let [verdict (preflight)]
      (when (result/err? verdict) verdict))))

(defrecord NativeControl [adapter driver store-factory runs agents stopped checkpoint preflight]
  run/IRunSubmit
  (submit! [this spec] (or (refused this) (start-owned! this spec nil)))
  run/IRunContinue
  (continue! [this parent spec]
    (if (run/valid-run-handle? parent)
      (or (refused this) (start-owned! this spec parent))
      (result/err :run/invalid-coordinate)))
  run/IRunObserve
  (observe-run [_ handle]
    (if-let [entry (owned runs handle)]
      (result/ok @(:status entry))
      (saved-status checkpoint adapter handle)))
  run/IRunAwait
  (await-run [_ handle timeout-ms]
    (if-not (and (integer? timeout-ms) (<= 0 timeout-ms 600000))
      (result/err :run/invalid-timeout)
      (if-let [entry (owned runs handle)]
        (deref (:done entry) timeout-ms (result/err :run/timeout))
        (saved-status checkpoint adapter handle))))
  run/IRunCancel
  (cancel! [_ handle]
    (if-let [entry (owned runs handle)]
      (do (reset! (:cancelled entry) true) (result/ok @(:status entry)))
      (saved-status checkpoint adapter handle)))
  run/IRunCleanup
  (cleanup! [_ handle]
    (locking runs
      (if-let [entry (owned runs handle)]
        (if (run/terminal? @(:status entry))
          (do (swap! runs dissoc (:run/id handle)) (result/ok nil))
          (result/err :run/not-terminal))
        (result/ok nil)))))

(defn control
  "A run-control facade over `driver`. `preflight`, when given, is a zero-arg
   fn consulted on every submit and continue BEFORE anything is launched: nil
   admits the run, an err Result (e.g. :runtime/missing-path) refuses it with
   that named cause instead of an opaque driver failure."
  ([adapter driver store-factory] (control adapter driver store-factory nil))
  ([adapter driver store-factory checkpoint]
   (control adapter driver store-factory checkpoint nil))
  ([adapter driver store-factory checkpoint preflight]
   (when-not (and (keyword? adapter) (satisfies? worker/INativeExecution driver)
                  (ifn? store-factory)
                  (or (nil? checkpoint) (satisfies? checkpoint/IRunCheckpoint checkpoint))
                  (or (nil? preflight) (ifn? preflight)))
     (throw (ex-info "Invalid native runtime ports." {:error :run/invalid-ports})))
   (->NativeControl adapter driver store-factory (atom {}) (atom #{}) (atom false) checkpoint
                    preflight)))

(defn stop-all!
  "Cancel owned workers and wait against one deadline. Never delete transcripts."
  [control timeout-ms]
  (let [entries (locking (:runs control)
                  (let [_ (reset! (:stopped control) true)
                        entries (vals @(:runs control))]
                    (doseq [entry entries] (reset! (:cancelled entry) true))
                    entries))
        deadline (+ (System/nanoTime) (* 1000000 timeout-ms))]
    (if (every? (fn [entry]
                  (let [remaining (max 0 (quot (- deadline (System/nanoTime)) 1000000))]
                    (not= ::timeout (deref (:done entry) remaining ::timeout))))
                entries)
      (result/ok nil)
      (result/err :run/drain-timeout))))
