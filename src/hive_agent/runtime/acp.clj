(ns hive-agent.runtime.acp
  "ACP session operations over the injected JSON-RPC port, spoken through
   propolis: method names, ClientCapabilities, content projections, the
   PromptResponse schema, the StopReason table and error codes all come from
   propolis. Three pieces released propolis does not carry yet stay here as
   data: `protocol-version`, the stabilized update kinds beyond
   propolis.acp.v1.schema/session-update-kinds, and the OPEN session/update
   reader `SessionNotification` (an unknown kind still validates, so a newer
   agent's update is ignored rather than refused).

   Every begin operation returns a request id. Poll that id after timeout;
   do not call begin again. The run adapter owns persistence and authorization.

   Inbound ACP is validated HERE, at the edge, against the propolis schemas:
   a malformed notification is ignored and a malformed prompt response reads
   as a failed turn. Nothing in this namespace throws on wire input."
  (:require [hive-agent.runtime.fs-bridge :as fs-bridge]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.workspace :as ws]
            [hive-dsl.result :as result]
            [malli.core :as m]
            [propolis.acp.v1.methods :as methods]
            [propolis.acp.v1.ports :as ports]
            [propolis.acp.v1.schema :as schema]
            [propolis.capability :as capability]
            [propolis.core.content :as content]
            [propolis.core.lifecycle :as lifecycle]))

(defn- method-name
  "The ACP v1 wire name of method K (propolis method table)."
  [k]
  (methods/method-name k))

(def protocol-version
  "The ACP protocol version this client speaks."
  1)

(def session-update-kinds
  "Every ACP v1 SessionUpdate discriminator this client reads: propolis'
   kinds, then the stabilized ones released propolis does not list yet."
  (into schema/session-update-kinds
        ["plan_update" "plan_removed" "notice" "compaction_update"
         "compaction_summary_chunk" "subagent_update" "session_message"
         "session_message_chunk"]))

(def SessionNotification
  "The params of a session/update notification, open on the discriminator."
  [:map [:sessionId :string] [:update [:map [:sessionUpdate :string]]]])

(def PromptResponse
  "The prompt response this client reads: stopReason, and an OPEN _meta. The
   rpc layer keywordizes JSON keys at every depth while propolis types Meta as
   string-keyed (map-of :string Json); a response carrying a non-empty _meta
   map (PR 324) must still read as the turn it is, and a non-map _meta (JSON
   null, a list, a string) is legal ACP that reads as if it were absent. This
   client never reads _meta, so it is left open here."
  [:map [:stopReason lifecycle/StopReason]
   [:_meta {:optional true} :any]])

(def ^:private session-notification? (m/validator SessionNotification))

;; ---------------------------------------------------------------------------
;; Client ports: what this client performs for the agent

(defn allow-option
  "The option id a permission request should be answered with, or nil when the
   request offers no allowing option. Pure over the request params."
  [params]
  (->> (:options params)
       (filter (fn [option]
                 (and (string? (:optionId option))
                      (string? (:kind option))
                      (.startsWith ^String (:kind option) "allow"))))
       first
       :optionId))

(defn permission-reply
  "The reply to one `session/request_permission`, under `mode`.

   A read-only run refuses every permission; a write-granted run selects the
   first allowing option the agent offered, and still refuses a request that
   offers none. Pure: no transport, no state."
  [mode params]
  (if-let [option (and (ws/writable? mode) (allow-option params))]
    {:outcome {:outcome "selected" :optionId option}}
    {:outcome {:outcome "cancelled"}}))

(defrecord AcpClient [mode workspace]
  ;; The ports this client serves. ClientCapabilities are DERIVED from them,
  ;; so no flag can be claimed without its port (acp-tck ACP-CLIENTCAP-*).
  ;; No IAcpTerminals and no IAcpElicitor: this client implements neither.
  ;; A file request answers nil when the mode does not serve it, and the
  ;; caller keeps its denying default.
  ports/IAcpPermissionGate
  (request-permission [_ req] (permission-reply mode req))
  ports/IAcpFileSystem
  (read-text-file [_ req]
    (fs-bridge/handle mode workspace {:method (method-name :fs/read-text-file) :params req}))
  (write-text-file [_ req]
    (fs-bridge/handle mode workspace {:method (method-name :fs/write-text-file) :params req})))

(defn client
  "The ACP client ports of one run under MODE, file access confined to
   WORKSPACE (the host path; nil for a read-only run)."
  ([mode] (client mode nil))
  ([mode workspace] (->AcpClient mode workspace)))

(defn client-reply
  "Reply body to one agent -> client request through the client ports, or nil
   when no port serves it. Pure dispatch; the ports own the effects."
  [acp-client {:keys [method params]}]
  (cond
    (= method (method-name :session/request-permission)) (ports/request-permission acp-client params)
    (contains? fs-bridge/read-methods method) (ports/read-text-file acp-client params)
    (contains? fs-bridge/write-methods method) (ports/write-text-file acp-client params)
    :else nil))

(defn client-capabilities
  "What the client claims it will perform on the agent's behalf, derived from
   the ports `client` serves (propolis capability derivation).

   Both modes advertise fs, because ACP makes the CLIENT the agent's file
   access and the agent disables its own writer when the client claims nothing:
   a run advertising {} reads through its own tool and then cannot write at
   all, which is measured behaviour, not theory. What differs is the ANSWER.
   Read-only refuses every fs request; write-granted serves it, confined to the
   workspace, through hive-agent.runtime.fs-bridge.

   Terminal is advertised in NEITHER mode: this client implements none, and
   advertising a capability we would refuse is how a run hangs instead of
   working. A run therefore edits files and does not spawn processes."
  [mode]
  (capability/acp-client-capabilities (client mode)))

;; ---------------------------------------------------------------------------
;; Client -> agent requests

(defn initialize!
  ([client] (initialize! client ws/default-mode))
  ([client mode]
   (rpc/send-request! client (method-name :initialize)
                      {:protocolVersion protocol-version
                       :clientInfo {:name "hive-claw" :version "0.1"}
                       :clientCapabilities (client-capabilities mode)})))

(defn authenticate!
  "Authenticate with METHOD-ID, or the default \"login\" slot when the caller
   names none (Kimi's profile method). An adapter advertises its own method
   ids in initialize; hermes-driver passes the one hermes/auth-method-id
   picked."
  ([client] (authenticate! client "login"))
  ([client method-id]
   (rpc/send-request! client (method-name :authenticate) {:methodId method-id})))

(defn- absolute-workspace? [workspace]
  (and (string? workspace) (.startsWith ^String workspace "/")
       (<= (count workspace) 4096)))

(defn new-session!
  "Open a fresh ACP session in WORKSPACE, attaching optional MCP-SERVERS
   (ACP McpServer maps; default [])."
  ([client workspace] (new-session! client workspace []))
  ([client workspace mcp-servers]
   (if-not (absolute-workspace? workspace)
     (result/err :acp/invalid-workspace)
     (rpc/send-request! client (method-name :session/new)
                        {:cwd workspace :mcpServers (vec (or mcp-servers []))}))))

(defn session-id? [value]
  (and (string? value) (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9:_.-]{0,255}" value))))

(defn- restore-target [workspace-or-opts]
  (if (map? workspace-or-opts)
    {:cwd (:cwd workspace-or-opts)
     :mcp-servers (vec (or (:mcp-servers workspace-or-opts) []))}
    {:cwd workspace-or-opts :mcp-servers []}))

(defn restore-session!
  "Restore a saved native session only when negotiated. Prefer no-history resume.
   With load fallback, callers must suppress replay until this request settles.
   WORKSPACE-OR-OPTS is either a workspace path string or {:cwd :mcp-servers}."
  [client initialized session-id workspace-or-opts]
  (let [{:keys [cwd mcp-servers]} (restore-target workspace-or-opts)
        capabilities (:agentCapabilities initialized)
        method (cond
                 (map? (get-in capabilities [:sessionCapabilities :resume])) (method-name :session/resume)
                 (true? (:loadSession capabilities)) (method-name :session/load))]
    (cond
      (not (and (session-id? session-id) (absolute-workspace? cwd)))
      (result/err :acp/invalid-session)
      (nil? method) (result/err :acp/restore-unsupported)
      :else (rpc/send-request! client method
                               {:sessionId session-id :cwd cwd :mcpServers mcp-servers}))))

(defn set-model!
  "Select a model the agent's profile declares, for one session."
  [client session-id model]
  (if-not (and (session-id? session-id) (string? model) (<= 1 (count model) 128))
    (result/err :acp/invalid-model)
    (rpc/send-request! client (method-name :session/set-config-option)
                       {:sessionId session-id :configId "model" :value model})))

(defn prompt! [client session-id task]
  (if-not (and (session-id? session-id) (string? task) (<= 1 (count task) 65536))
    (result/err :acp/invalid-prompt)
    (rpc/send-request! client (method-name :session/prompt)
                       {:sessionId session-id :prompt [(content/->acp-block (content/text task))]})))

(defn cancel! [client session-id]
  (if (session-id? session-id)
    ;; This is only a cancellation request. A prompt response must still settle.
    (rpc/notify! client (method-name :session/cancel) {:sessionId session-id})
    (result/err :acp/invalid-session)))

(defn close-session! [client session-id]
  (if (session-id? session-id)
    (rpc/send-request! client (method-name :session/close) {:sessionId session-id})
    (result/err :acp/invalid-session)))

(defn poll [client request-id timeout-ms]
  (rpc/await-response client request-id timeout-ms))

;; ---------------------------------------------------------------------------
;; Prompt outcome: the propolis StopReason table

(defn stringify-key
  "One JSON object key as the STRING the wire carried. The rpc layer decodes
   every JSON key as a keyword; a key containing \"/\" becomes a namespaced
   keyword, so the namespace is kept ((subs (str k) 1) is the whole key)."
  [k]
  (if (keyword? k) (subs (str k) 1) (str k)))

(defn stringify-keys
  "VALUE with every map key the string the wire carried, recursively (vectors
   walked too)."
  [value]
  (cond
    (map? value) (into {} (map (fn [[k v]] [(stringify-key k) (stringify-keys v)])) value)
    (vector? value) (mapv stringify-keys value)
    :else value))

(defn normalize-meta
  "RESPONSE with :_meta as propolis types it: a map of string keys to JSON
   values. A non-map _meta (JSON null, a list, a string, a number, a boolean)
   is legal ACP that this client never reads, so it is DROPPED — reading as if
   it were absent, which is what the local open schema always did."
  [response]
  (cond
    (not (map? response)) response
    (not (contains? response :_meta)) response
    (map? (:_meta response)) (update response :_meta stringify-keys)
    :else (dissoc response :_meta)))

(defn decode-prompt-response
  "RESPONSE read through propolis.acp.v1.schema/PromptResponse, or nil when it
   is not one. _meta is decoded the way the wire carried it (string keys,
   recursively) and a non-map _meta is dropped (normalize-meta), so a response
   such as {\"stopReason\":\"end_turn\",\"_meta\":{\"k\":\"v\"}} reads as the
   turn it is (PR 324) and one with \"_meta\": null reads as a turn, not a
   failure."
  [response]
  (when (map? response)
    (let [normalized (normalize-meta response)]
      (when (m/validate schema/PromptResponse normalized)
        normalized))))

(defn prompt-run-state
  "Run-control state a prompt response leaves the run in, read through the
   propolis StopReason -> WorkState -> RunState table. A response that does
   not validate as a PromptResponse (no or unknown stopReason) is :failed:
   the turn did not end in a way this client can read.

   The response is read through propolis.acp.v1.schema/PromptResponse with
   _meta decoded the way the wire carried it (string keys, a non-map dropped),
   so a valid response carrying a non-empty _meta (PR 324) is the turn it is,
   never a failed one."
  [response]
  (or (when-let [record (decode-prompt-response response)]
        (lifecycle/stop-reason->run-state (:stopReason record)))
      :failed))

;; ---------------------------------------------------------------------------
;; Session updates: every v1 kind has a role; unknown kinds are ignored

(def update-roles
  "What this client does with each ACP v1 SessionUpdate kind. :public-text
   enters the public transcript, :tool-step counts one tool step, :private is
   received and dropped (thoughts, plans, usage, metadata). Every kind in
   `session-update-kinds` is here; a kind outside it reads :ignored."
  (merge (zipmap session-update-kinds (repeat :private))
         {"agent_message_chunk" :public-text
          "tool_call"           :tool-step}))

(defn update-role
  "Role of one SessionUpdate map: a value of `update-roles`, or :ignored."
  [update]
  (get update-roles (:sessionUpdate update) :ignored))

(defn owned-update
  "The SessionUpdate of NOTIFICATION when it is a schema-valid session/update
   for OWNED-SESSION, else nil. The edge check: nothing malformed passes."
  [owned-session {:keys [method params]}]
  (when (and (some? owned-session)
             (= method (method-name :session/update))
             (session-notification? params)
             (= owned-session (:sessionId params)))
    (:update params)))

(defn public-update
  "Extract owned assistant text only. Thoughts, unrelated sessions, and arbitrary
   metadata do not enter public transcripts. Tool events need their own recorder."
  [owned-session notification]
  (when-let [update (owned-update owned-session notification)]
    (when (= :public-text (update-role update))
      (let [block (content/acp-block->block (:content update))]
        (when (and (= :text (:content/kind block)) (string? (:text block)))
          {:role :assistant :content (:text block)})))))

(defn tool-call-start?
  "True for the notification announcing that OWNED-SESSION's agent started a
   tool call: one tool step."
  [owned-session notification]
  (boolean
    (when-let [update (owned-update owned-session notification)]
      (= :tool-step (update-role update)))))
