(ns hive-agent.runtime.kimi-driver
  "Kimi ACP subscription execution through the shared worker interface."
  (:require [hive-agent.run-tools.attach :as attach]
            [hive-agent.run-tools.endpoint :as endpoint]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.rpc-driver :as driver]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.runtime.workspace :as ws]
            [malli.core :as m]))

(def sandbox-workspace "/tmp/hive-workspace")

(defn client-request
  "JSON-RPC reply body, {:result ...} or {:error ...}, to one request the agent
   sends the client under MODE, with file access confined to WORKSPACE.
   Throws for a method nothing here serves."
  [mode workspace {:keys [method] :as request}]
  (let [reply (or (acp/client-reply (acp/client mode workspace) request)
                  (throw (ex-info "Unsupported client request."
                                  {:error :acp/unsupported-request
                                   :method method})))]
    (if (contains? reply :error) reply {:result reply})))

(defn- open-session!
  [client stop? {:keys [mode native-session run-id run-tools endpoint-ref]}]
  (let [initialized (driver/wait-request! client (acp/initialize! client mode) stop?)]
    (driver/wait-request! client (acp/authenticate! client) stop?)
    (let [ep          (endpoint/start-if-supported!
                       run-tools (attach/supports-http-mcp? initialized) run-id)
          mcp-servers (attach/mcp-servers (:descriptor ep))]
      (when ep (reset! endpoint-ref ep))
      (if native-session
        (do
          ;; Session remains nil while load replays old messages.
          (driver/wait-request!
           client (acp/restore-session! client initialized native-session
                                        {:cwd sandbox-workspace :mcp-servers mcp-servers})
           stop?)
          native-session)
        (:sessionId (driver/wait-request!
                     client (acp/new-session! client sandbox-workspace mcp-servers) stop?))))))

(defn- stop-run! [client endpoint-ref]
  (try
    (driver/stop-and-await! client)
    (finally
      (when-let [ep @endpoint-ref]
        (endpoint/stop! ep)))))

(defrecord KimiExecution [runtimes mode workspace run-tools]
  worker/IModelSelection
  (select-model [this model] (assoc this :model model))
  worker/ITurnLimit
  (limit-turns [this max-turns] (assoc this :max-turns max-turns))
  worker/INativeExecution
  (execute! [this run-id task emit! cancelled?]
    (dissoc (worker/execute-session! this run-id task nil emit! cancelled?) :native-session))
  worker/INativeSessionExecution
  (execute-session! [this run-id task native-session emit! cancelled?]
    (when-not (or (nil? native-session) (acp/session-id? native-session))
      (throw (ex-info "Invalid native session." {})))
    (let [session      (atom nil)
          endpoint-ref (atom nil)
          gate         (worker/turn-gate (:max-turns this) cancelled?)
          stop?        (:stop? gate)
          client       (driver/open-runtime!
                         runtimes
                         {:on-notification
                          (fn [event]
                            (when @session
                              (when (acp/tool-call-start? @session event)
                                ((:step! gate)))
                              (when-let [update (acp/public-update @session event)]
                                (emit! update))))
                          ;; The agent asks the CLIENT to act: for permission, and,
                          ;; when writes are granted, to read and write its files.
                          ;; Anything else keeps the port's denying default. The
                          ;; bridge is consulted ONCE: it performs the operation, so
                          ;; asking it twice would write twice.
                          :on-request (partial client-request mode workspace)})]
      (try
        (let [id (open-session! client stop? {:mode           mode
                                              :native-session native-session
                                              :run-id         run-id
                                              :run-tools      run-tools
                                              :endpoint-ref   endpoint-ref})]
          (when-not (acp/session-id? id)
            (throw (ex-info "Invalid native session." {})))
          (when-let [model (:model this)]
            (driver/wait-request! client (acp/set-model! client id model) stop?))
          (reset! session id)
          (let [out (driver/wait-request! client (acp/prompt! client id task) stop?)]
            (worker/capped gate
              ;; One table: propolis StopReason -> WorkState -> RunState.
              (case (acp/prompt-run-state out)
                :succeeded {:state :succeeded :native-session id}
                :cancelled {:state :cancelled}
                {:state :failed :error :kimi/incomplete-turn}))))
        (catch Exception e (worker/capped gate (driver/failure e)))
        (finally (stop-run! client endpoint-ref))))))

(defn driver
  "Build the Kimi execution. `workspace` is the HOST path the sandbox binds at
   /tmp/hive-workspace, and is what the fs bridge confines writes to; it is
   required whenever writes are granted. Optional RUN-TOOLS attaches a per-run
   hive MCP bridge."
  ([runtimes] (driver runtimes ws/default-mode nil nil))
  ([runtimes mode] (driver runtimes mode nil nil))
  ([runtimes mode workspace] (driver runtimes mode workspace nil))
  ([runtimes mode workspace run-tools]
   (when-not (satisfies? driver/IRpcRuntimeFactory runtimes)
     (throw (ex-info "Invalid Kimi runtime factory." {})))
   (when-not (contains? ws/modes mode)
     (throw (ex-info "Invalid workspace mode." {:error :runtime/invalid-workspace-mode})))
   (when (and (ws/writable? mode) (not (ws/absolute-path? workspace)))
     (throw (ex-info "A write-granted run needs an absolute workspace."
                     {:error :runtime/invalid-path})))
   (->KimiExecution runtimes mode workspace run-tools)))

(defn paths-driver
  "The driver a subscription's PATHS declare."
  [runtimes paths]
  (driver runtimes (ws/mode paths) (:workspace paths)
          (endpoint/run-tools-config paths sandbox-workspace)))

(m/=> client-request [:=> [:cat ws/Mode [:maybe :string] [:map [:method :string]]] :map])
(m/=> driver [:function
              [:=> [:cat :any] :any]
              [:=> [:cat :any ws/Mode] :any]
              [:=> [:cat :any ws/Mode [:maybe :string]] :any]
              [:=> [:cat :any ws/Mode [:maybe :string] [:maybe :map]] :any]])
(m/=> paths-driver [:=> [:cat :any :map] :any])
