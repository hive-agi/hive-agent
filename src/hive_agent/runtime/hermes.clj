(ns hive-agent.runtime.hermes
  "Hermes Agent (`hermes acp`) launch isolation and the pure ACP decisions its
   driver makes.

   Hermes (Nous Research, MIT) is itself an ACP agent: `hermes acp` (or
   `python -m acp_adapter.entry`) is a v1 stdio server (acp_adapter/entry.py,
   server.py). Two measured facts shape this namespace:

   - The adapter advertises auth methods in initialize: the configured
     provider as an agent-managed method when credentials resolve, plus the
     terminal-setup method `hermes-setup` (acp_adapter/auth.py). authenticate
     acknowledges a method ONLY when a provider is already configured, so a
     missing login is a typed :hermes/login-required with the setup command
     the operator runs once.

   - Hermes keeps ONE state.db with a WAL and a read pool under HERMES_HOME
     (default ~/.hermes) and persists ACP sessions there; sharing it across
     lings is untested. Each run therefore gets a FRESH, private HERMES_HOME
     (allocated by `start!` with `unique-home`, bound at
     /tmp/hive-runtime/hermes-home), while the operator's credential files
     (.env, config.yaml) are overmounted READ-ONLY from the configured :state
     root. Nothing writable is shared; the home is reaped on close!, on
     process exit and by a JVM shutdown hook after a crash.

   Everything here is pure except `start!`, `unique-home`, `reap-home!` and
   the process boundary `start!` wraps."
  (:require [clojure.string :as str]
            [hive-agent.runtime.process :as process]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.workspace :as ws]
            [malli.core :as m]))

;; ---------------------------------------------------------------------------
;; Launch plan

(def sandbox-binary "/tmp/hive-runtime/hermes")
(def sandbox-workspace "/tmp/hive-workspace")
(def sandbox-home "/tmp/hive-runtime/hermes-home")

(def operator-files
  "The operator's credential-bearing files, mounted READ-ONLY over the fresh
   per-run HERMES_HOME when present. Everything Hermes writes (state.db, its
   WAL, session rows, logs) lands in the per-run home, never in :state."
  [".env" "config.yaml"])

(defn unique-home
  "A fresh private directory to serve one run's HERMES_HOME."
  []
  (str (java.nio.file.Files/createTempDirectory
        "hive-hermes-home"
        (into-array java.nio.file.attribute.FileAttribute []))))

(defn- reap-home!
  "Delete a per-run HERMES_HOME tree (state.db, WAL, session rows). Returns
   whether the directory is gone afterwards."
  [dir]
  (when (string? dir)
    (try
      (doseq [f (reverse (file-seq (java.io.File. ^String dir)))]
        (.delete ^java.io.File f))
      (catch Throwable _ nil)))
  (or (nil? dir)
      (not (.exists (java.io.File. ^String dir)))))

(defn home-alive?
  "True when the per-run HERMES_HOME DIR still exists on disk."
  [dir]
  (boolean (and (string? dir) (.exists (java.io.File. ^String dir)))))

(defn- require-absolute! [paths]
  (doseq [p paths]
    (when (or (nil? p) (not (ws/absolute-path? p)))
      (throw (ex-info "Absolute launch paths required."
                      {:error :runtime/invalid-path :path p})))))

(defn launch-plan
  "Operator-only paths, no remote argv. `state` is the operator's Hermes home
   (the host's ~/.hermes): only its credential files (.env, config.yaml) are
   bound READ-ONLY into the fresh per-run HERMES_HOME (`hermes-home`), so the
   operator's login is honoured while every write (state.db with its WAL)
   stays private to this ling. `hermes-home` is REQUIRED here (start! always
   allocates one with unique-home); a nil or relative path is REFUSED rather
   than emitted as `--bind nil`. The workspace is bound read-only unless the
   operator granted :read-write. `HERMES_ACP_SKIP_CONFIGURED_MCP=1` keeps the
   adapter from dialling the operator's personal MCP servers at startup; the
   per-run hive bridge arrives in session/new `mcpServers` instead. Permissions
   are never skipped."
  [{:keys [binary state workspace home hermes-home] :as paths}]
  (when (nil? hermes-home)
    (throw (ex-info "A per-run HERMES_HOME is required."
                    {:error :runtime/invalid-path :path :hermes-home})))
  (require-absolute! [binary state workspace home hermes-home])
  (let [operator-binds (vec (mapcat (fn [f]
                                      ["--ro-bind-try" (str state "/" f) (str sandbox-home "/" f)])
                                    operator-files))]
    {:argv (vec (concat ["/usr/bin/bwrap"
                         "--ro-bind" "/" "/"
                         "--tmpfs" "/home" "--tmpfs" "/root" "--tmpfs" "/tmp"
                         "--dir" home
                         "--bind" hermes-home sandbox-home]
                        operator-binds
                        ["--ro-bind" binary sandbox-binary
                         (ws/bind-flag (ws/mode paths)) workspace sandbox-workspace
                         "--proc" "/proc" "--dev" "/dev"
                         "--unshare-pid" "--unshare-ipc" "--unshare-uts"
                         "--die-with-parent" "--new-session"
                         "--setenv" "HERMES_HOME" sandbox-home
                         "--setenv" "HERMES_ACP_SKIP_CONFIGURED_MCP" "1"
                         "--setenv" "PYTHONDONTWRITEBYTECODE" "1"
                         "--chdir" sandbox-workspace
                         sandbox-binary "acp"]))
     :environment-keys ["HOME" "PATH" "LANG" "LC_ALL" "TERM"]
     :transport :stdio}))

;; ---------------------------------------------------------------------------
;; Pure ACP decisions

(def terminal-auth-id
  "The adapter's terminal-setup auth method id (acp_adapter/auth.py)."
  "hermes-setup")

(defn auth-method-id
  "The authenticate methodId to send for an InitializeResponse. Hermes
   advertises the configured provider as an agent-managed method when
   credentials resolve, and always advertises the terminal setup method.
   Prefer an agent-managed method; fall back to the first advertised id
   (`hermes-setup`), which authenticate acknowledges only once a provider
   exists."
  [initialized]
  (let [methods (filter #(and (map? %) (string? (:id %)) (not (str/blank? (:id %))))
                        (:authMethods initialized))]
    (or (:id (first (remove #(= "terminal" (:type %)) methods)))
        (:id (first methods)))))

;; ---------------------------------------------------------------------------
;; Missing login

(def login-fix
  "What the operator runs once to give Hermes a provider."
  "run `hermes acp --setup` on the host (as the operator), configure a model provider, then retry the spawn")

(defn login-required
  "The typed ex-info a missing Hermes provider is reported as."
  []
  (ex-info (str "Hermes login required: " login-fix ".")
           {:error :hermes/login-required :fix login-fix}))

;; ---------------------------------------------------------------------------
;; Process boundary

(defrecord HermesClient [client home]
  ;; The per-run HERMES_HOME dies with the run: close! and process exit both
  ;; remove state.db, its WAL and the session rows this ling wrote.
  rpc/IJsonRpc
  (send-request! [_ method params] (rpc/send-request! client method params))
  (await-response [_ id timeout-ms] (rpc/await-response client id timeout-ms))
  (forget-response! [_ id] (rpc/forget-response! client id))
  (notify! [_ method params] (rpc/notify! client method params))
  (close! [_]
    (let [out (rpc/close! client)]
      (reap-home! home)
      out))
  lifetime/IProcessExit
  (await-exit! [_ timeout-ms]
    (let [exited (lifetime/await-exit! client timeout-ms)]
      (when exited (reap-home! home))
      exited)))

(defn- reap-on-exit!
  "Register a JVM shutdown hook that removes HOME, so a crash (an unhandled
   exception, a killed JVM) does not leave the per-run HERMES_HOME behind.
   Returns the hook Thread."
  [home]
  (let [hook (Thread. ^Runnable (fn [] (reap-home! home)) (str "hive-hermes-home-" home))]
    (try
      (.addShutdownHook (Runtime/getRuntime) hook)
      (catch IllegalStateException _ nil))
    hook))

(defn start!
  "Launch the sandboxed Hermes ACP server through an injected process port.
   A FRESH private HERMES_HOME is allocated for this run with unique-home and
   passed to launch-plan; the returned HermesClient reaps it on close! and on
   process exit, and a JVM shutdown hook reaps it after a crash. A launch
   failure reaps the home and rethrows (the driver translates it into a failed
   outcome). No fallback when the namespace isolation fails."
  ([paths callbacks] (start! (process/->JdkProcessLauncher) paths callbacks))
  ([launcher paths callbacks]
   (let [home (unique-home)
         _    (reap-on-exit! home)]
     (try
       (let [client (process/connect-owned! launcher (launch-plan (assoc paths :hermes-home home)) callbacks)]
         (->HermesClient client home))
       (catch Throwable t
         (reap-home! home)
         (throw t))))))

;; ---------------------------------------------------------------------------
;; Contracts

(def Paths
  [:map
   [:binary :string] [:state :string] [:workspace :string] [:home :string]
   [:hermes-home {:optional true} [:maybe :string]]
   [:workspace-mode {:optional true} ws/Mode]])

(def LaunchPlan
  [:map [:argv [:vector :string]] [:environment-keys [:vector :string]] [:transport [:= :stdio]]])

(m/=> unique-home [:=> [:cat] :string])
(m/=> reap-home! [:=> [:cat :any] :boolean])
(m/=> home-alive? [:=> [:cat :any] :boolean])
(m/=> launch-plan [:=> [:cat Paths] LaunchPlan])
(m/=> auth-method-id [:=> [:cat [:maybe :map]] [:maybe :string]])
(m/=> login-required [:=> [:cat] [:fn #(instance? clojure.lang.ExceptionInfo %)]])
(m/=> start! [:function [:=> [:cat Paths :map] :any] [:=> [:cat :any Paths :map] :any]])
