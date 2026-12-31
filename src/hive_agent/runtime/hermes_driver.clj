;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.runtime.hermes-driver
  "Hermes Agent (`hermes acp`) execution through the shared worker interface.

   Modelled on kimi-driver: initialize -> authenticate (the method the
   adapter advertises: the configured provider, else the terminal-setup
   `hermes-setup`) -> session/new (carrying the per-run hive MCP endpoint in
   mcpServers) -> prompt -> prompt-run-state; permission and fs requests are
   answered through acp/client-reply (acp/permission-reply, the fs bridge).

   Every ACP frame crosses the edge through propolis: method names come from
   propolis.acp.v1.methods (via hive-agent.runtime.acp), the prompt response
   is validated against propolis.acp.v1.schema/PromptResponse with _meta
   decoded as the string-keyed payload the wire carried (PR 324)."
  (:require [hive-agent.run-tools.attach :as attach]
            [hive-agent.run-tools.endpoint :as endpoint]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.hermes :as hermes]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.rpc-driver :as driver]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.runtime.workspace :as ws]
            [malli.core :as m]))

(def sandbox-workspace hermes/sandbox-workspace)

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

(defn await-reply!
  "Await one submitted request until it settles or STOP? is true; the reply
   Result, ok or err. Throws :driver/cancelled when the run is cancelled."
  [client sent stop?]
  (when-not (contains? sent :ok)
    (throw (ex-info "Native request failed." {:error :driver/request-failed})))
  (loop []
    (when (stop?)
      (rpc/forget-response! client (:ok sent))
      (throw (ex-info "Native request cancelled." {:error :driver/cancelled})))
    (let [reply (rpc/await-response client (:ok sent) 100)]
      (if (= :rpc/timeout (:error reply))
        (recur)
        (do (rpc/forget-response! client (:ok sent)) reply)))))

(defn- authenticate!
  "Authenticate with the method the adapter advertised. Hermes acknowledges
   ONLY a method it can satisfy (a configured provider); a refusal is the
   typed :hermes/login-required naming the operator's setup command."
  [client initialized stop?]
  (if-let [id (hermes/auth-method-id initialized)]
    (let [reply (await-reply! client (acp/authenticate! client id) stop?)]
      (when-not (contains? reply :ok)
        (throw (hermes/login-required))))
    (throw (hermes/login-required))))

(defn- open-session!
  [client stop? {:keys [mode native-session run-id run-tools endpoint-ref]}]
  (let [initialized (driver/wait-request! client (acp/initialize! client mode) stop?)
        _           (authenticate! client initialized stop?)
        ep          (endpoint/start-if-supported!
                     run-tools (attach/supports-http-mcp? initialized) run-id)
        mcp-servers (attach/mcp-servers (:descriptor ep))]
    (when ep (reset! endpoint-ref ep))
    (if native-session
      (do
        ;; session/load replays history via session/update before responding;
        ;; replay is suppressed until this request settles.
        (driver/wait-request!
         client (acp/restore-session! client initialized native-session
                                      {:cwd sandbox-workspace :mcp-servers mcp-servers})
         stop?)
        native-session)
      (:sessionId (driver/wait-request!
                   client (acp/new-session! client sandbox-workspace mcp-servers) stop?)))))

(defn- stop-run! [client endpoint-ref]
  (try
    (driver/stop-and-await! client)
    (finally
      (when-let [ep @endpoint-ref]
        (endpoint/stop! ep)))))

(defrecord HermesExecution [runtimes mode workspace run-tools]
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
          client-ref   (atom nil)
          gate         (worker/turn-gate (:max-turns this) cancelled?)
          stop?        (:stop? gate)]
      (try
        ;; The launch itself is inside the try: a runtime that cannot open
        ;; (a missing binary, a failed launch, a nil runtime fn) becomes a
        ;; failed outcome, never an exception escaping execute!.
        (let [client (driver/open-runtime!
                       runtimes
                       {:on-notification
                        (fn [event]
                          (when @session
                            (when (acp/tool-call-start? @session event)
                              ((:step! gate)))
                            (when-let [update (acp/public-update @session event)]
                              (emit! update))))
                        :on-request (partial client-request mode workspace)})
              _    (reset! client-ref client)
              id   (open-session! client stop? {:mode           mode
                                                :native-session native-session
                                                :run-id         run-id
                                                :run-tools      run-tools
                                                :endpoint-ref   endpoint-ref})]
          (when-not (acp/session-id? id)
            (throw (ex-info "Invalid native session." {:error :hermes/session-failed})))
          (when-let [model (:model this)]
            (driver/wait-request! client (acp/set-model! client id model) stop?))
          (reset! session id)
          (let [reply (await-reply! client (acp/prompt! client id task) stop?)
                out   (when (contains? reply :ok) (:ok reply))]
            (worker/capped gate
              (case (acp/prompt-run-state out)
                :succeeded {:state :succeeded :native-session id}
                :cancelled {:state :cancelled}
                {:state :failed :error :hermes/incomplete-turn}))))
        (catch Exception e (worker/capped gate (driver/failure e)))
        (finally
          (when-let [client @client-ref]
            (stop-run! client endpoint-ref)))))))

(defn driver
  "Build the Hermes execution over RUNTIMES (an IRpcRuntimeFactory).
   `workspace` is the HOST path the sandbox binds at /tmp/hive-workspace, and
   is what the fs bridge confines writes to; it is required whenever writes
   are granted. Optional RUN-TOOLS attaches a per-run hive MCP bridge."
  ([runtimes] (driver runtimes ws/default-mode nil nil))
  ([runtimes mode] (driver runtimes mode nil nil))
  ([runtimes mode workspace] (driver runtimes mode workspace nil))
  ([runtimes mode workspace run-tools]
   (when-not (satisfies? driver/IRpcRuntimeFactory runtimes)
     (throw (ex-info "Invalid Hermes runtime factory." {})))
   (when-not (contains? ws/modes mode)
     (throw (ex-info "Invalid workspace mode." {:error :runtime/invalid-workspace-mode})))
   (when (and (ws/writable? mode) (not (ws/absolute-path? workspace)))
     (throw (ex-info "A write-granted run needs an absolute workspace."
                     {:error :runtime/invalid-path})))
   (->HermesExecution runtimes mode workspace run-tools)))

(defn paths-driver
  "The driver a subscription's PATHS declare."
  [runtimes paths]
  (driver runtimes (ws/mode paths) (:workspace paths)
          (endpoint/run-tools-config paths sandbox-workspace)))

(m/=> client-request [:=> [:cat ws/Mode [:maybe :string] [:map [:method :string]]] :map])
(m/=> await-reply! [:=> [:cat :any :map ifn?] :map])
(m/=> driver [:function
              [:=> [:cat :any] :any]
              [:=> [:cat :any ws/Mode] :any]
              [:=> [:cat :any ws/Mode [:maybe :string]] :any]
              [:=> [:cat :any ws/Mode [:maybe :string] [:maybe :map]] :any]])
(m/=> paths-driver [:=> [:cat :any :map] :any])
