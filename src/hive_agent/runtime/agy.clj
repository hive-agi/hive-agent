(ns hive-agent.runtime.agy
  "Antigravity CLI (`agy acp`) launch isolation and the pure ACP decisions its
   driver makes. The login stays owned by the native CLI: this namespace binds
   no credential and never reads one.

   Measured against agy 1.5.25 (2026-12-07), re-measured 2026-12-09:
   - `agy acp` is an ACP v1 stdio server; it authenticates through the OS
     keyring over the DBus session bus. Its own state directory is scratch: a
     fresh, EMPTY state directory authenticates and completes a tool round
     trip, so no operator file is needed and none is mounted.
   - The session bus MUST be reachable: with it removed, session/new fails
     -32000 Authentication required. It is therefore proxied
     (xdg-dbus-proxy --talk=org.freedesktop.secrets), never bound whole: the
     unfiltered bus would hand the sandbox every keyring item and
     org.freedesktop.systemd1, through which `systemd-run --user` starts a
     unit outside bwrap.
   - session/new answers configOptions `model` (base ids such as
     gemini-4-hydrogen) and `thought_level` (low, medium, high, xhigh;
     gemini-4-carbon, gemini-4-argon and claude-* stop at high).
   - Without a login every session request fails -32000 Authentication
     required; `agy acp --login` signs in interactively and exits.
   - Reads and edits run through the CLI's own tools; a shell command asks
     session/request_permission with options allow_once / reject_once.

   Everything here is pure except `start!` and the process boundary it wraps."
  (:require [clojure.string :as str]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.process :as process]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.workspace :as ws]
            [hive-dsl.result :as result]
            [malli.core :as m]
            [propolis.core.errors :as errors]))

;; ---------------------------------------------------------------------------
;; Launch plan

(def sandbox-binary "/tmp/hive-runtime/agy")
(def sandbox-workspace "/tmp/hive-workspace")
(def sandbox-dbus-proxy "/tmp/hive-dbus-proxy")

(def dbus-proxy-allow
  "The only bus names the sandboxed CLI may talk to: the Secret Service its
   keyring login reads, and the bus daemon itself. Everything else — including
   org.freedesktop.systemd1, which can start a unit outside the sandbox — is
   refused by the proxy."
  ["org.freedesktop.secrets" "org.freedesktop.DBus"])

(defn bus-address
  "The DBus address a sandboxed process reaches its filtered proxy at."
  [socket]
  (str "unix:path=" socket))

(defn proxy-argv
  "The xdg-dbus-proxy argv that exposes BUS as a FILTERED socket at SOCKET,
   allowing only `dbus-proxy-allow`. BUS is the socket PATH the operator
   configured; the proxy takes a DBus ADDRESS, so it is passed as
   `unix:path=BUS`. Given the bare path the proxy still creates SOCKET but
   resets every connection (\"Address element does not contain a colon\"), and
   the CLI, unable to reach its keyring, answers Authentication required.
   Pure."
  [bus socket]
  (into ["/usr/bin/xdg-dbus-proxy" (bus-address bus) socket "--filter"]
        (map #(str "--talk=" %)) dbus-proxy-allow))

(defn default-proxy-socket
  "A deterministic host socket path for BUS, used only when launch-plan is
   built without a per-run socket (validation). `start!` always passes a
   unique one, so concurrent runs never share a socket."
  [bus]
  (str (System/getProperty "java.io.tmpdir")
       "/hive-agy-dbus-" (Integer/toHexString (.hashCode ^String bus)) ".sock"))

(defn proxy-launch-plan
  "The process plan that starts the filtered bus proxy for PATHS. Pure."
  [{:keys [bus proxy-socket]}]
  {:argv (proxy-argv bus (or proxy-socket (default-proxy-socket bus)))
   :environment-keys ["HOME" "PATH" "XDG_RUNTIME_DIR"]
   :directory nil})

(defn- unique-proxy-socket
  "A fresh host socket path in its own private temp directory, so concurrent
   runs never collide on one proxy socket. Returns [socket dir]."
  []
  (let [dir (java.nio.file.Files/createTempDirectory
             "hive-agy-dbus"
             (into-array java.nio.file.attribute.FileAttribute []))]
    [(str dir "/bus.sock") (str dir)]))

(defn- reap-proxy!
  "Destroy the proxy process and remove its socket and temp directory."
  [^Process proxy dir]
  (when proxy (.destroyForcibly proxy))
  (when dir
    (try
      (let [d (java.io.File. ^String dir)]
        (doseq [f (or (.listFiles d) [])] (.delete ^java.io.File f))
        (.delete d))
      (catch Throwable _ nil))))

(defn- require-absolute! [paths]
  (doseq [p paths]
    (when-not (ws/absolute-path? p)
      (throw (ex-info "Absolute launch paths required." {:error :runtime/invalid-path})))))

(defn launch-plan
  "Operator-only paths, no remote argv. `state` is the CLI's own state root
   (the host's ~/.gemini): only its credential-free `config` subtree is bound,
   READ-ONLY, so the operator's shared config is honoured while the sibling
   credential files (oauth_creds.json, state.json) stay outside the sandbox.
   When `:mcp-config` is supplied (a per-run empty `{\"mcpServers\":{}}` file),
   it masks the operator's `config/mcp_config.json` read-only so personal MCP
   servers neither leak into the sandbox nor collide with the per-run bridge.
   The CLI's own writable state (its `antigravity-cli` directory) is a fresh
   per-run tmpfs, so a run can never read or write the operator's CLI state.
   `bus` is the DBus session bus the keyring login reads; it is reached
   through the filtered `proxy-socket`, never bound whole. The workspace is
   bound read-only unless the operator granted :read-write. Permissions are
   never skipped: the argv carries no --dangerously-skip-permissions, so every
   tool request reaches the client."
  [{:keys [binary state workspace home bus proxy-socket mcp-config] :as paths}]
  (require-absolute! (cond-> [binary state workspace home bus]
                       mcp-config (conj mcp-config)))
  (let [socket (or proxy-socket (default-proxy-socket bus))
        head   ["/usr/bin/bwrap"
                "--ro-bind" "/" "/"
                "--tmpfs" "/home" "--tmpfs" "/root" "--tmpfs" "/tmp" "--tmpfs" "/run/user"
                "--dir" home
                "--dir" (str home "/.gemini")
                ;; The CLI's own state is per-run and writable; the operator's is
                ;; neither read nor written.
                "--tmpfs" (str home "/.gemini/antigravity-cli")
                ;; Credential-free operator config, read-only, when present.
                "--dir" (str home "/.gemini/config")
                "--ro-bind-try" (str state "/config") (str home "/.gemini/config")]
        tail   [;; The session bus, filtered to the Secret Service only.
                "--bind" socket sandbox-dbus-proxy
                "--ro-bind" binary sandbox-binary
                (ws/bind-flag (ws/mode paths)) workspace sandbox-workspace
                "--proc" "/proc" "--dev" "/dev"
                "--unshare-pid" "--unshare-ipc" "--unshare-uts"
                "--die-with-parent" "--new-session"
                "--setenv" "DBUS_SESSION_BUS_ADDRESS" (bus-address sandbox-dbus-proxy)
                "--chdir" sandbox-workspace
                sandbox-binary "acp" "--disable-telemetry"]]
    {:argv (into (cond-> head
                   mcp-config (into ["--ro-bind" mcp-config
                                     (str home "/.gemini/config/mcp_config.json")]))
                 tail)
     :environment-keys ["HOME" "PATH" "LANG" "LC_ALL"]
     :transport :stdio}))

(defn- wait-for-socket!
  "Block until SOCKET exists, up to TIMEOUT-MS; true when it appeared. The
   proxy creates it within a second; a longer wait means it failed."
  [socket timeout-ms]
  (let [deadline (+ (System/nanoTime) (* 1000000 (long timeout-ms)))]
    (loop []
      (cond
        (.exists (java.io.File. ^String socket)) true
        (>= (System/nanoTime) deadline) false
        :else (do (Thread/sleep 20) (recur))))))

(defrecord AgyClient [client proxy dir]
  ;; The driver reaches the sandboxed CLI through this wrapper so the filtered
  ;; bus proxy dies with the run: close! and process exit both tear it down.
  rpc/IJsonRpc
  (send-request! [_ method params] (rpc/send-request! client method params))
  (await-response [_ id timeout-ms] (rpc/await-response client id timeout-ms))
  (forget-response! [_ id] (rpc/forget-response! client id))
  (notify! [_ method params] (rpc/notify! client method params))
  (close! [_]
    (let [out (rpc/close! client)]
      (reap-proxy! proxy dir)
      out))
  lifetime/IProcessExit
  (await-exit! [_ timeout-ms]
    (let [exited (lifetime/await-exit! client timeout-ms)]
      (when exited (reap-proxy! proxy dir))
      exited)))

(defn- empty-mcp-config!
  "Write an empty mcp_config.json into DIR when STATE/config/mcp_config.json
   exists on the host, so bwrap can overmount it read-only without hitting
   EROFS on a directory that has no mcp_config.json."
  [dir state]
  (when (and dir (string? state)
             (.isFile (java.io.File. ^String state "config/mcp_config.json")))
    (let [f (str dir "/mcp_config.json")]
      (spit f "{\"mcpServers\":{}}")
      f)))

(defn start!
  "Launch the filtered bus proxy and the sandboxed CLI through an injected
   process port. No fallback when the namespace isolation fails."
  ([paths callbacks] (start! (process/->JdkProcessLauncher) paths callbacks))
  ([launcher paths callbacks]
   (let [[socket dir] (if-let [s (:proxy-socket paths)] [s nil] (unique-proxy-socket))
         mcp-config   (or (:mcp-config paths) (empty-mcp-config! dir (:state paths)))
         launch-paths (cond-> (assoc paths :proxy-socket socket)
                        mcp-config (assoc :mcp-config mcp-config))
         proxy        (process/launch-process! launcher (proxy-launch-plan launch-paths))]
     (try
       (when-not (wait-for-socket! socket 5000)
         (throw (ex-info "Filtered DBus proxy did not start." {:error :agy/proxy-unavailable})))
       (->AgyClient (process/connect-owned! launcher (launch-plan launch-paths) callbacks) proxy dir)
       (catch Throwable t
         (reap-proxy! proxy dir)
         (throw t))))))

;; ---------------------------------------------------------------------------
;; Model and thinking level

(def thought-levels
  "The thinking levels a model family accepts, cheapest first: an ascending
   subsequence of reasoning/effort-order. The CLI's \"Extra\" is xhigh."
  {"gemini-helium"     [:low :medium :high :xhigh]
   "gemini-4-hydrogen" [:low :medium :high :xhigh]
   "gemini-4-neon"     [:low :medium :high :xhigh]
   "gemini-4-carbon"   [:low :medium :high]
   "gemini-4-argon"    [:low :medium :high]
   "claude-"           [:low :medium :high]})

(def common-levels
  "The levels every family accepts: the clamp for a run that names an effort
   but leaves the CLI's model as configured."
  [:low :medium :high])

(def level-suffixes
  "Model-id suffixes that name a thinking level (gemini-4-hydrogen-low)."
  ["-xhigh" "-medium" "-high" "-low"])

(defn accepted-levels
  "The levels MODEL accepts, by family prefix; nil for a model with no
   thinking-level control (an orchestrator, an unknown id)."
  [model]
  (when (string? model)
    (some (fn [[prefix levels]] (when (str/starts-with? model prefix) levels))
          (sort-by (comp - count key) thought-levels))))

(defmethod reasoning/effort-projection :agy [_ model level]
  (when-let [accepted (accepted-levels model)]
    {:thought-level (name (reasoning/clamp-effort accepted level))}))

(defn dropped-level
  "The [requested projected] pair when MODEL cannot carry LEVEL unchanged,
   including a nil projection for unknown families. The caller logs the drop."
  [model level]
  (when (some? level)
    (let [requested (reasoning/canonical-effort level)
          projected (when-let [accepted (accepted-levels model)]
                      (reasoning/clamp-effort accepted requested))]
      (when (not= requested projected)
        [requested projected]))))

(defn session-options
  "The ACP session options a run of MODEL at canonical EFFORT selects:
   {:model base-id :requested-level level-or-nil :thought-level level-or-nil}.
   A level suffix on MODEL (gemini-4-hydrogen-low) is split off and used when
   EFFORT is nil; an explicit EFFORT wins and is clamped to the family's
   levels through reasoning/effort-projection. A model with no level control
   gets none. `:requested-level` is the level asked for before the clamp, so
   the caller can log a drop."
  [model effort]
  (let [suffix (some #(when (and (string? model) (str/ends-with? model %)) %) level-suffixes)
        base   (if suffix (subs model 0 (- (count model) (count suffix))) model)
        level  (or effort (when suffix (keyword (subs suffix 1))))]
    {:model           base
     :requested-level level
     :thought-level   (when level
                        (:thought-level (reasoning/effort-projection :agy base level)))}))

(defn option-current
  "The currentValue of config option ID in a SetSessionConfigOption (or
   NewSession) response, or nil."
  [response id]
  (some #(when (= id (:id %)) (:currentValue %)) (:configOptions response)))

;; ---------------------------------------------------------------------------
;; Permission

(def all-tool-kinds
  #{"read" "edit" "delete" "move" "search" "execute" "think" "fetch" "switch_mode" "other"})

(defn default-permit
  "The tool kinds a run may be allowed under workspace MODE when the operator
   names none: nothing read-only; everything but `execute` when writes are
   granted. Running commands is opted into explicitly with :permit."
  [mode]
  (if (ws/writable? mode) (disj all-tool-kinds "execute") #{}))

(defn permit
  "The tool kinds the operator's PATHS allow: :permit when declared, else
   `default-permit` for the declared mode."
  [paths]
  (let [p (get paths :permit)]
    (if (some? p) (set p) (default-permit (ws/mode paths)))))

(defn option-id
  "The optionId of the first option whose `kind` EQUALS KIND, or nil. An exact
   match only: a prefix match would take `allow_always` for `allow_once` and
   turn one decision into a standing grant."
  [params kind]
  (some (fn [o] (when (and (string? (:kind o)) (string? (:optionId o))
                           (= kind (:kind o)))
                  (:optionId o)))
        (:options params)))

(defn bridge-call?
  "True when permission request PARAMS is a `call_mcp_tool` invocation targeting
   the exact BRIDGE-SERVER attached to this run. Measured against agy acp 1.5.28:
   MCP calls carry toolCall.name \"call_mcp_tool\", toolCall.kind \"execute\",
   and toolCall.args {:ServerName <exact> :ToolName <name> :Arguments ...}.
   Exact string equality on ServerName, never a prefix guess."
  [bridge-server params]
  (let [tc (:toolCall params)]
    (boolean
     (and (string? bridge-server)
          (not (str/blank? bridge-server))
          (= "call_mcp_tool" (:name tc))
          (= bridge-server (get-in tc [:args :ServerName]))
          (string? (get-in tc [:args :ToolName]))))))

(defn permission-reply
  "RequestPermissionResponse for one session/request_permission PARAMS under
   PERMITTED (a set of tool kinds) and optional BRIDGE-SERVER (exact MCP server
   name of the run's loopback hive bridge, or nil when no bridge is attached).

   The decision is exact and total:
   - A request whose toolCall names no kind, or a kind outside
     `all-tool-kinds`, is REFUSED: an unclassified tool is never allowed by a
     write grant or by a bridge.
   - A request is allowed ONLY through an `allow_once` option when either its
     kind is in PERMITTED or it is an exact `bridge-call?` for BRIDGE-SERVER;
     an `allow_always` is never selected, and CLI tools (e.g. `run_command`)
     are never widened by a bridge.
   - Otherwise the request is rejected through `reject_once`, else cancelled.

   Returns {:outcome ...}; on a refusal it also carries :denied? true, :reason
   (a keyword) and :kind, which the caller records. Pure."
  ([permitted params] (permission-reply permitted nil params))
  ([permitted bridge-server params]
   (let [kind    (get-in params [:toolCall :kind])
         known?  (and (string? kind) (contains? all-tool-kinds kind))
         admit?  (and known? (or (contains? permitted kind)
                                 (bridge-call? bridge-server params)))
         allow   (when admit? (option-id params "allow_once"))
         reject  (option-id params "reject_once")
         refusal {:denied? true
                  :reason (if known? :agy/permission-denied :agy/permission-unknown-kind)
                  :kind (or kind "unknown")}]
     (cond
       allow  {:outcome {:outcome "selected" :optionId allow}}
       reject (assoc refusal :outcome {:outcome "selected" :optionId reject})
       :else  (assoc refusal :outcome {:outcome "cancelled"})))))

;; ---------------------------------------------------------------------------
;; Missing login

(def login-fix
  "What the operator runs once to give the runtime a login."
  "run `agy acp --login` on the host (as the operator), accept the Google sign-in, then retry the spawn")

(defn auth-required?
  "True when an RPC err Result carries the ACP auth-required code (-32000)."
  [reply]
  (= :acp/auth-required (errors/kind-of :acp (:code reply))))

(defn login-required
  "The typed ex-info a missing Antigravity login is reported as."
  []
  (ex-info (str "Antigravity login required: " login-fix ".")
           {:error :agy/login-required :fix login-fix}))

;; ---------------------------------------------------------------------------
;; Contracts

(def Paths
  [:map
   [:binary :string] [:state :string] [:workspace :string] [:home :string] [:bus :string]
   [:proxy-socket {:optional true} :string]
   [:mcp-config {:optional true} :string]
   [:workspace-mode {:optional true} ws/Mode]
   [:permit {:optional true} [:set (into [:enum] (sort all-tool-kinds))]]])

(def LaunchPlan
  [:map [:argv [:vector :string]] [:environment-keys [:vector :string]] [:transport [:= :stdio]]])

(def Level (into [:enum] (map name) [:low :medium :high :xhigh]))

(def PermissionParams
  [:map
   [:toolCall {:optional true} [:map [:kind {:optional true} :string]]]
   [:options [:vector [:map [:optionId :string] [:kind :string]]]]])

(def PermissionReply
  [:map [:outcome [:or [:map [:outcome [:= "selected"]] [:optionId :string]]
                   [:map [:outcome [:= "cancelled"]]]]]
   [:denied? {:optional true} :boolean]
   [:reason {:optional true} :keyword]
   [:kind {:optional true} :string]])

(m/=> bus-address [:=> [:cat :string] :string])
(m/=> proxy-argv [:=> [:cat :string :string] [:vector :string]])
(m/=> default-proxy-socket [:=> [:cat :string] :string])
(m/=> proxy-launch-plan [:=> [:cat [:map [:bus :string] [:proxy-socket {:optional true} :string]]]
                         [:map [:argv [:vector :string]] [:environment-keys [:vector :string]]
                          [:directory [:maybe :string]]]])
(m/=> launch-plan [:=> [:cat Paths] LaunchPlan])
(m/=> start! [:function [:=> [:cat Paths :map] :any] [:=> [:cat :any Paths :map] :any]])
(m/=> accepted-levels [:=> [:cat [:maybe :string]] [:maybe [:vector reasoning/Effort]]])
(m/=> dropped-level [:=> [:cat [:maybe :string] reasoning/Effort]
                       [:maybe [:tuple reasoning/Effort reasoning/Effort]]])
(m/=> session-options [:=> [:cat :string [:maybe reasoning/Effort]]
                       [:map [:model :string]
                        [:requested-level [:maybe reasoning/Effort]]
                        [:thought-level [:maybe Level]]]])
(m/=> option-current [:=> [:cat [:maybe :map] :string] :any])
(m/=> default-permit [:=> [:cat ws/Mode] [:set :string]])
(m/=> permit [:=> [:cat [:map [:workspace-mode {:optional true} ws/Mode]
                         [:permit {:optional true} [:set :string]]]]
              [:set :string]])
(m/=> option-id [:=> [:cat PermissionParams :string] [:maybe :string]])
(m/=> bridge-call? [:=> [:cat [:maybe :string] :any] :boolean])
(m/=> permission-reply [:function
                        [:=> [:cat [:set :string] PermissionParams] PermissionReply]
                        [:=> [:cat [:set :string] [:maybe :string] PermissionParams] PermissionReply]])
(m/=> auth-required? [:=> [:cat [:maybe :map]] :boolean])
(m/=> login-required [:=> [:cat] [:fn #(instance? clojure.lang.ExceptionInfo %)]])
