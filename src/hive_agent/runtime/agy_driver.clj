(ns hive-agent.runtime.agy-driver
  "Antigravity (`agy acp`) subscription execution through the shared worker
   interface, over the same ports as Kimi: an IRpcRuntimeFactory opens the
   JSON-RPC client, hive-agent.runtime.acp speaks the session operations, and
   hive-agent.runtime.agy owns every decision (model and thinking level,
   permission answers, the missing-login error).

   Every frame crosses the edge validated against propolis.acp.v1.schema:
   outgoing requests before they are sent (a request that does not validate
   is a driver bug and fails the run), incoming responses and notifications
   on receipt (an invalid notification is ignored, an invalid response fails
   the turn)."
  (:require [clojure.walk :as walk]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.run-tools.attach :as attach]
            [hive-agent.run-tools.endpoint :as endpoint]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.agy :as agy]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.rpc-driver :as driver]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.runtime.workspace :as ws]
            [malli.core :as m]
            [propolis.acp.v1.methods :as methods]
            [propolis.acp.v1.schema :as schema]
            [taoensso.timbre :as log]
            [clojure.string :as str]))

(defn- method
  "The ACP v1 wire name of method K (propolis method table)."
  [k]
  (methods/method-name k))

(defn- checked-request!
  "Send METHOD with PARAMS after validating PARAMS against SCHEMA."
  [client schema method params]
  (when-not (m/validate schema params)
    (throw (ex-info "Outgoing ACP frame does not validate."
                    {:error :agy/invalid-frame :method method})))
  (rpc/send-request! client method params))

(def request-deadline-ms
  "Wall-clock bound on one ACP request. A locked keyring can block the CLI
   forever (it asks for an unlock over the session bus); past this the run ends
   with :agy/request-timeout instead of staying \"running\" until someone
   kills it. A request may carry its own :deadline-ms (tests)."
  300000)

(defn await-reply!
  "Await one submitted request; the reply Result, ok or err. Timeouts poll
   the same id until the request's wall-clock DEADLINE, which ends the run with
   :agy/request-timeout. Throws for cancellation."
  [client sent stop?]
  (if-not (contains? sent :ok)
    sent
    (let [budget (long (or (:deadline-ms sent) request-deadline-ms))
          deadline (+ (System/nanoTime) (* 1000000 budget))]
      (loop []
        (when (stop?)
          (throw (ex-info "Native request cancelled." {:error :driver/cancelled})))
        (when (>= (System/nanoTime) deadline)
          (rpc/forget-response! client (:ok sent))
          (throw (ex-info "Antigravity request timed out."
                          {:error :agy/request-timeout :deadline-ms budget})))
        (let [reply (rpc/await-response client (:ok sent) 100)]
          (if (= :rpc/timeout (:error reply))
            (recur)
            (do (rpc/forget-response! client (:ok sent)) reply)))))))

(def opaque-keys
  "Members the ACP schema types as free JSON objects (string-keyed in
   propolis). The rpc layer decodes every key as a keyword and agy sends
   rawOutput as a string, so these never validate as decoded; the client reads
   none of them, so they are removed before a frame is validated."
  #{:_meta :rawInput :rawOutput})

(defn without-opaque
  "VALUE with every `opaque-keys` member removed from every map in it. Pure."
  [value]
  (walk/postwalk #(if (map? %) (apply dissoc % opaque-keys) %) value))

(defn valid-frame?
  "True when VALUE, its opaque members removed, validates against SCHEMA."
  [schema value]
  (m/validate schema (without-opaque value)))

(defn reply-value
  "The ok value of REPLY when it validates against SCHEMA. An auth-required
   error throws `agy/login-required`; any other error or an invalid value
   throws ERROR."
  [reply schema error]
  (cond
    (agy/auth-required? reply) (throw (agy/login-required))
    (and (contains? reply :ok) (valid-frame? schema (:ok reply))) (:ok reply)
    :else (throw (ex-info "Antigravity request failed."
                          {:error error :code (:code reply)}))))

(defn- call!
  "Send the request REQ describes ({:op :in :out :error :params}): OP is the
   method key, PARAMS are validated against IN before the send, and the
   reply's ok value against OUT (`reply-value`, failing with ERROR)."
  [client stop? {:keys [op in out error params]}]
  (reply-value (await-reply! client (checked-request! client in (method op) params) stop?)
               out error))

(def ^:private SetOptionRequest
  [:map [:sessionId :string] [:configId :string] [:value :string]])

(def ^:private SetOptionResponse
  [:map [:configOptions [:vector schema/SessionConfigOption]]])

(defn- set-option!
  "Select VALUE for config option ID of SESSION-ID; throws
   :agy/option-unavailable unless the agent reports VALUE as current
   afterwards."
  [client stop? {:keys [session-id id value]}]
  (let [out (call! client stop? {:op     :session/set-config-option
                                 :in     SetOptionRequest
                                 :out    SetOptionResponse
                                 :error  :agy/option-unavailable
                                 :params {:sessionId session-id :configId id :value value}})]
    (when-not (= value (agy/option-current out id))
      (throw (ex-info "Antigravity refused a session option."
                      {:error :agy/option-unavailable :option id :value value})))
    out))

(defn client-request
  "JSON-RPC reply body to one agent -> client request: a permission request
   is answered by the operator's grant (agy/permission-reply over PERMITTED
   and optional BRIDGE-SERVER); everything else is refused, because this
   client advertises no fs and no terminal capability. A malformed permission
   request is cancelled.

   Every DENIED permission is recorded with one log line
   (:event :agy/permission-denied) carrying the tool kind, the tool-call id
   and the reason, so the operator can see what was refused; an allowed
   request logs nothing."
  ([permitted request] (client-request permitted nil request))
  ([permitted bridge-server {:keys [params] :as request}]
   (if (= (:method request) (method :session/request-permission))
     (let [reply (if (m/validate agy/PermissionParams params)
                   (agy/permission-reply permitted bridge-server params)
                   (assoc {:outcome {:outcome "cancelled"}}
                          :denied? true :reason :agy/permission-malformed :kind "unknown"))]
       (when (:denied? reply)
         (log/info {:event :agy/permission-denied
                    :kind  (:kind reply)
                    :reason (:reason reply)
                    :tool-call-id (get-in params [:toolCall :toolCallId])}))
       {:result (select-keys reply [:outcome])})
     (rpc/deny-request request))))

(defn owned-notification?
  "True when NOTIFICATION's params validate as a propolis SessionNotification."
  [{:keys [params]}]
  (valid-frame? schema/SessionNotification params))

(defn- on-notification [session gate emit! answer]
  (fn [event]
    (when (and @session (owned-notification? event))
      (when (acp/tool-call-start? @session event)
        ((:step! gate))
        (reset! answer [])
        ;; Keep the boundary for archive readers, not the tool's arguments,
        ;; output or title (which can contain local paths).
        (emit! {:role :tool :content "Antigravity requested a tool."}))
      (when-let [update (acp/public-update @session event)]
        (emit! update)
        (swap! answer conj (:content update))))))

(defn- open-session!
  [client stop? {:keys [native-session run-id run-tools endpoint-ref bridge-server]}]
  (let [initialized (call! client stop? {:op     :initialize
                                         :in     schema/InitializeRequest
                                         :out    schema/InitializeResponse
                                         :error  :agy/initialize-failed
                                         :params {:protocolVersion acp/protocol-version
                                                  :clientInfo {:name "hive-agent" :version "0.1"}
                                                  :clientCapabilities {}}})
        ep          (endpoint/start-if-supported!
                     run-tools (attach/supports-http-mcp? initialized) run-id)
        _           (when ep
                      (reset! endpoint-ref ep)
                      (reset! bridge-server (get-in ep [:descriptor :name])))
        mcp-servers (attach/mcp-servers (:descriptor ep))]
    (if native-session
      (do (reply-value (await-reply! client
                                     (acp/restore-session! client initialized native-session
                                                           {:cwd agy/sandbox-workspace
                                                            :mcp-servers mcp-servers})
                                     stop?)
                       :map :agy/restore-failed)
          native-session)
      (:sessionId (call! client stop? {:op     :session/new
                                       :in     schema/NewSessionRequest
                                       :out    schema/NewSessionResponse
                                       :error  :agy/session-failed
                                       :params {:cwd agy/sandbox-workspace
                                                :mcpServers mcp-servers}})))))

(defn- configure! [client stop? id {:keys [model effort]}]
  (if model
    (let [{base :model req :requested-level level :thought-level} (agy/session-options model effort)]
      (set-option! client stop? {:session-id id :id "model" :value base})
      (when-let [[requested projected] (agy/dropped-level base req)]
        (log/info {:event :reasoning/effort-projected :wire :agy :model base
                   :requested requested :projected projected}))
      (when level
        (set-option! client stop? {:session-id id :id "thought_level" :value level})))
    (when effort
      ;; The CLI's current model is not chosen here: clamp to the levels every
      ;; family accepts.
      (set-option! client stop? {:session-id id
                                 :id         "thought_level"
                                 :value      (name (reasoning/clamp-effort agy/common-levels effort))}))))

(defn- stop-run! [client endpoint-ref bridge-server]
  (try
    (driver/stop-and-await! client)
    (finally
      (reset! bridge-server nil)
      (when-let [ep @endpoint-ref]
        (endpoint/stop! ep)))))

(defn- prompt-outcome [reply id chunks]
  (case (acp/prompt-run-state reply)
    :succeeded (let [text (apply str chunks)]
                 (if (str/blank? text)
                   {:state :failed :error :agy/empty-answer
                    :message "Antigravity ended the turn without a final assistant answer."}
                   {:state :succeeded :native-session id :answer text}))
    :cancelled {:state :cancelled}
    {:state :failed :error :agy/incomplete-turn}))

(defrecord AgyExecution [runtimes permitted run-tools]
  worker/IModelSelection
  (select-model [this model] (assoc this :model model))
  worker/IEffortSelection
  (select-effort [this effort] (assoc this :effort effort))
  worker/ITurnLimit
  (limit-turns [this max-turns] (assoc this :max-turns max-turns))
  worker/INativeExecution
  (execute! [this run-id task emit! cancelled?]
    (dissoc (worker/execute-session! this run-id task nil emit! cancelled?) :native-session :answer))
  worker/INativeSessionExecution
  (execute-session! [this run-id task native-session emit! cancelled?]
    (when-not (or (nil? native-session) (acp/session-id? native-session))
      (throw (ex-info "Invalid native session." {})))
    (let [session       (atom nil)
          answer        (atom [])
          endpoint-ref  (atom nil)
          bridge-server (atom nil)
          gate          (worker/turn-gate (:max-turns this) cancelled?)
          stop?         (:stop? gate)
          client        (driver/open-runtime!
                          runtimes
                          {:on-notification (on-notification session gate emit! answer)
                           :on-request      #(client-request permitted @bridge-server %)})]
      (try
        (let [id (open-session! client stop? {:native-session native-session
                                              :run-id         run-id
                                              :run-tools      run-tools
                                              :endpoint-ref   endpoint-ref
                                              :bridge-server  bridge-server})]
          (when-not (acp/session-id? id)
            (throw (ex-info "Invalid native session." {:error :agy/session-failed})))
          (configure! client stop? id this)
          (reset! session id)
          (let [out (call! client stop? {:op     :session/prompt
                                         :in     schema/PromptRequest
                                         :out    schema/PromptResponse
                                         :error  :agy/incomplete-turn
                                         :params {:sessionId id
                                                  :prompt [{:type "text" :text task}]}})]
            (worker/capped gate (prompt-outcome out id @answer))))
        (catch Exception e (worker/capped gate (driver/failure e)))
        (finally (stop-run! client endpoint-ref bridge-server))))))

(defn driver
  "Build the Antigravity execution over RUNTIMES (an IRpcRuntimeFactory).
   PERMITTED is the set of ACP tool kinds a permission request may be allowed
   for (agy/permit of the operator's paths). Optional RUN-TOOLS is the
   per-run hive MCP bridge config ({:scope :dispatch :surface :guard-ctx}),
   or nil when no bridge is attached."
  ([runtimes] (driver runtimes #{} nil))
  ([runtimes permitted] (driver runtimes permitted nil))
  ([runtimes permitted run-tools]
   (when-not (satisfies? driver/IRpcRuntimeFactory runtimes)
     (throw (ex-info "Invalid Antigravity runtime factory." {})))
   (when-not (and (set? permitted) (every? agy/all-tool-kinds permitted))
     (throw (ex-info "Invalid permitted tool kinds." {:error :runtime/invalid-permit})))
   (->AgyExecution runtimes permitted run-tools)))

(defn paths-driver
  "The driver a subscription's PATHS declare."
  [runtimes paths]
  (ws/mode paths)
  (driver runtimes (agy/permit paths)
          (endpoint/run-tools-config paths agy/sandbox-workspace)))

(m/=> without-opaque [:=> [:cat :any] :any])
(m/=> valid-frame? [:=> [:cat :any :any] :boolean])
(m/=> await-reply! [:=> [:cat :any :map ifn?] :map])
(m/=> reply-value [:=> [:cat [:maybe :map] :any :keyword] :any])
(m/=> client-request [:function
                      [:=> [:cat [:set :string] [:map [:method :string]]] :map]
                      [:=> [:cat [:set :string] [:maybe :string] [:map [:method :string]]] :map]])
(m/=> owned-notification? [:=> [:cat :map] :boolean])
(m/=> driver [:function
              [:=> [:cat :any] :any]
              [:=> [:cat :any [:set :string]] :any]
              [:=> [:cat :any [:set :string] [:maybe :map]] :any]])
(m/=> paths-driver [:=> [:cat :any :map] :any])
