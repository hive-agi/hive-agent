(ns hive-agent.run-tools.endpoint
  "The per-run loopback MCP endpoint a sandboxed subscription run reaches the
   hive through. One endpoint per run, owned by hive-agent:

     start!  binds 127.0.0.1 on an ephemeral port, mints a one-time bearer
             token, and serves MCP over Streamable HTTP (one JSON response per
             POST): initialize, notifications, ping, tools/list, tools/call.
     stop!   closes the listener; the port then refuses connections.

   tools/list advertises ONLY the scope's granted tools that the host can
   dispatch, each with its `command` narrowed to the granted commands.
   tools/call re-checks the scope on EVERY call (verb, then argument guards)
   and refuses the rest with a typed error and one log line. A request
   without the exact bearer token is refused with HTTP 401 before its body is
   read; a request carrying an Origin header (a browser) is refused with 403.

   The token never reaches a log, an exception or an archived value
   (hive-agent.run-tools.token). JSON-RPC envelopes and MCP results are built
   with propolis."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.run-tools.dispatch :as dispatch]
            [hive-agent.run-tools.guards :as guards]
            [hive-agent.run-tools.handlers :as handlers]
            [hive-agent.run-tools.scope :as scope]
            [hive-agent.run-tools.token :as token]
            [malli.core :as m]
            [propolis.core.errors :as errors]
            [propolis.core.jsonrpc :as jsonrpc]
            [propolis.mcp.methods :as methods]
            [propolis.mcp.results :as results]
            [propolis.mcp.revisions :as rev]
            [taoensso.timbre :as log])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io ByteArrayOutputStream InputStream]
           [java.net InetAddress InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent ExecutorService Executors ThreadFactory]
           [java.util.concurrent.atomic AtomicLong]))

;; ---------------------------------------------------------------------------
;; Contracts

(def Descriptor
  "What an attachment projects into a runtime's CLI configuration."
  [:map [:url :string] [:token [:fn token/token?]] [:name :string]])

(def supported-revisions
  "MCP revisions this endpoint speaks, newest first. All are legacy-era
   (initialize handshake): the CLIs measured (agy 1.5.28, kimi 2.7.2) speak
   initialize."
  ["2025-06-18" "2025-03-26" "2024-11-05"])

(def server-name "hive")
(def max-body-bytes 1048576)
(def worker-threads 4)

;; ---------------------------------------------------------------------------
;; Tool surface (pure)

(defn- narrowed-schema
  "The host input schema of a tool with its `command` property narrowed to
   COMMANDS."
  [input-schema commands]
  (let [s (or input-schema {:type "object" :properties {}})]
    (-> s
        (assoc :type "object")
        (update :properties
                #(-> (or % {})
                     (dissoc "command" :command)
                     (assoc :command
                            {:type "string" :enum (vec commands)
                             :description "Command to run. Only the commands this run is granted are listed."})))
        (update :required (fn [r] (vec (distinct (conj (vec r) "command"))))))))

(defn advertised-tools
  "The MCP Tool list a run under SCOPE sees: every granted tool the host
   SCHEMAS carry, its command narrowed to the grant, sorted by name. A
   granted tool the host cannot dispatch is not advertised."
  [scope schemas]
  (let [by-name (into {} (map (juxt :name identity)) schemas)]
    (vec (keep (fn [[tool commands]]
                 (when-let [{:keys [description inputSchema]} (get by-name tool)]
                   {:name        tool
                    :description (str (or description "")
                                      "\n\nThis run may call only: " (str/join ", " commands) ".")
                    :inputSchema (narrowed-schema inputSchema commands)}))
               (scope/granted-tools scope)))))

;; ---------------------------------------------------------------------------
;; One call (pure over its ports)

(defn- refuse-call [{:keys [run-id]} tool command {:keys [error message]}]
  (log/info {:event :run-tools/refused :run-id run-id :tool tool :command command :error error})
  {:text message :error? true :refused error})

(defn call-tool
  "Judge and run one tools/call PARAMS ({:name :arguments}) for endpoint
   state ST. Order: tool and command in the scope, arguments through the
   scope's guards, then the scope's local handler or the dispatch port.
   Returns {:text :error?} plus :refused (the error keyword) on a refusal."
  [{:keys [scope guard-ctx dispatch] :as st} {:keys [name arguments]}]
  (let [tool    (str name)
        args    (scope/normalized-args (if (map? arguments) arguments {}))
        command (scope/command-of args)]
    (if-let [denied (or (when (nil? args)
                          {:error :run-tools/ambiguous-arguments
                           :message "Refused: extra_params repeats an argument with another value or is nested."})
                        (scope/refusal scope tool command))]
      (refuse-call st tool command denied)
      (let [admitted (guards/apply-guards (scope/guards scope tool command) guard-ctx args)]
        (if (guards/refused? admitted)
          (refuse-call st tool command admitted)
          (if-let [h (scope/handler scope tool command)]
            (handlers/handle h guard-ctx (:ok admitted))
            (dispatch/dispatch-call dispatch tool (:ok admitted))))))))

;; ---------------------------------------------------------------------------
;; JSON-RPC (pure over its ports)

(defn- rpc-error [id kw message]
  (jsonrpc/error-response id (errors/->error-object (errors/error kw {:message message}))))

(defn- handle-initialize [{:keys [scope revision name]} id params]
  (let [agreed (rev/negotiate supported-revisions :initialize (:protocolVersion params))]
    (if (errors/error? agreed)
      (jsonrpc/error-response id (errors/->error-object agreed))
      (do (reset! revision agreed)
          (jsonrpc/result id (results/initialize-result
                              agreed {:tools {:listChanged false}}
                              {:name (or name server-name) :version "1"}
                              (str "Hive tools granted to this run ("
                                   (scope/describe-scope scope) ").")))))))

(defn- handle-tools-list [{:keys [scope surface revision]} id]
  (jsonrpc/result id (results/list-tools-result
                      @revision (advertised-tools scope (dispatch/tool-schemas surface)))))

(defn- handle-tools-call [{:keys [revision] :as st} id params]
  (if-not (and (map? params) (string? (:name params)))
    (rpc-error id :jsonrpc/invalid-params "tools/call needs a tool name.")
    (let [{:keys [text error?]} (call-tool st params)]
      (jsonrpc/result id (results/call-tool-result
                          @revision [{:type "text" :text text}] {:error? error?})))))

(defn- valid-id [id]
  (when (or (string? id) (number? id)) id))

(defn handle-message
  "The JSON-RPC response to one decoded MESSAGE for endpoint state ST, or nil
   for a notification."
  [st {:keys [id method params] :as msg}]
  (case (jsonrpc/classify msg)
    :notification nil
    :request
    (case (methods/by-name method)
      :initialize (handle-initialize st id params)
      :ping       (jsonrpc/result id {})
      :tools/list (handle-tools-list st id)
      :tools/call (handle-tools-call st id params)
      (rpc-error id :jsonrpc/method-not-found "Method not found"))
    (rpc-error (valid-id id) :jsonrpc/invalid-request "Invalid Request")))

;; ---------------------------------------------------------------------------
;; HTTP

(defn- read-body ^String [^InputStream in]
  (let [out (ByteArrayOutputStream.) buf (byte-array 8192)]
    (loop [total 0]
      (let [n (.read in buf)]
        (cond
          (neg? n) (String. (.toByteArray out) StandardCharsets/UTF_8)
          (> (+ total n) max-body-bytes) nil
          :else (do (.write out buf 0 n) (recur (+ total n))))))))

(defn- respond! [^HttpExchange ex status ^String body]
  (let [bytes (.getBytes (or body "") StandardCharsets/UTF_8)]
    (when body (.set (.getResponseHeaders ex) "Content-Type" "application/json"))
    (.sendResponseHeaders ex status (if (pos? (alength bytes)) (alength bytes) -1))
    (when (pos? (alength bytes))
      (with-open [os (.getResponseBody ex)] (.write os bytes)))))

(defn- bearer [^HttpExchange ex]
  (some-> (.getFirst (.getRequestHeaders ex) "Authorization")
          (as-> h (when (str/starts-with? h "Bearer ") (subs h 7)))))

(defn- decode-json [body]
  (try (json/read-str body :key-fn keyword)
       (catch Exception _ ::bad)))

(defn- handle-post! [st ^HttpExchange ex]
  (let [body (read-body (.getRequestBody ex))]
    (if (nil? body)
      (respond! ex 413 nil)
      (let [msg (decode-json body)]
        (cond
          (= ::bad msg)
          (respond! ex 400 (json/write-str (rpc-error nil :jsonrpc/parse-error "Parse error")))

          (not (map? msg))
          (respond! ex 400 (json/write-str (rpc-error nil :jsonrpc/invalid-request
                                                      "Batches are not served.")))

          :else
          (if-let [resp (handle-message st msg)]
            (respond! ex 200 (json/write-str resp))
            (respond! ex 202 nil)))))))

(defn- exchange! [st ^HttpExchange ex]
  (try
    (cond
      (not (token/matches? (:token st) (bearer ex)))       (respond! ex 401 nil)
      (some? (.getFirst (.getRequestHeaders ex) "Origin")) (respond! ex 403 nil)
      (not= "POST" (.getRequestMethod ex))                 (respond! ex 405 nil)
      :else                                                (handle-post! st ex))
    (catch Throwable t
      (log/warn {:event :run-tools/exchange-failed :run-id (:run-id st) :class (str (class t))})
      (try (respond! ex 500 nil) (catch Throwable _ nil)))
    (finally (.close ex))))

(defrecord Endpoint [^HttpServer server ^ExecutorService pool descriptor state stopped])

(defn- thread-factory [run-id]
  (let [n (AtomicLong.)]
    (reify ThreadFactory
      (newThread [_ r]
        (doto (Thread. ^Runnable r (str "run-tools-" run-id "-" (.incrementAndGet n)))
          (.setDaemon true))))))

(defn start!
  "Bind a loopback endpoint for one run. OPTS:
     :scope       a resolved Scope (hive-agent.run-tools.scope)
     :dispatch    an IToolDispatch;  :surface  an IToolSurface
     :guard-ctx   the guards' context (:workspace :sandbox-root :resolve ...)
     :server-name optional MCP server name (default `server-name`)
     :run-id      a label for logs and thread names
   Returns the Endpoint; its :descriptor is {:url :token :name}."
  [{:keys [scope dispatch surface guard-ctx server-name run-id]
    :or   {server-name server-name}}]
  (when-not (and (m/validate scope/Scope scope)
                 (satisfies? dispatch/IToolDispatch dispatch)
                 (satisfies? dispatch/IToolSurface surface)
                 (string? server-name) (not (str/blank? server-name)))
    (throw (ex-info "Invalid run-tools endpoint ports." {:error :run-tools/invalid-ports})))
  (let [tok    (token/mint)
        run-id (str (or run-id "run"))
        st     {:scope scope :dispatch dispatch :surface surface :token tok
                :guard-ctx (or guard-ctx {}) :run-id run-id :name server-name
                :revision (atom (first supported-revisions))}
        server (HttpServer/create (InetSocketAddress. (InetAddress/getLoopbackAddress) 0) 16)
        pool   (Executors/newFixedThreadPool worker-threads (thread-factory run-id))]
    (.createContext server "/mcp" (reify HttpHandler (handle [_ ex] (exchange! st ex))))
    (.setExecutor server pool)
    (.start server)
    (->Endpoint server pool
                {:url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/mcp")
                 :token tok :name server-name}
                st (atom false))))

(defn stop!
  "Close ENDPOINT's listener and its workers. Idempotent."
  [{:keys [^HttpServer server ^ExecutorService pool stopped]}]
  (when (compare-and-set! stopped false true)
    (.stop server 0)
    (.shutdownNow pool))
  nil)

(defn stopped? [endpoint] @(:stopped endpoint))

(defn active?
  "True when RUN-TOOLS names a scope with at least one granted tool."
  [run-tools]
  (boolean (and (map? run-tools)
                (map? (:scope run-tools))
                (seq (scope/granted-tools (:scope run-tools))))))

(defn run-tools-config
  "Build production run-tools endpoint options from operator PATHS and
   SANDBOX-ROOT, or nil when the declared scope grants no tools."
  [paths sandbox-root]
  (let [s (scope/resolve-scope paths)]
    (when (seq (scope/granted-tools s))
      {:scope     s
       :dispatch  (dispatch/bridge-dispatch (:workspace paths))
       :surface   dispatch/catalog-surface
       :guard-ctx {:workspace (:workspace paths) :sandbox-root sandbox-root}})))

(defn start-if-supported!
  "Start a per-run endpoint when RUN-TOOLS grants tools and SUPPORTED? is true;
   otherwise return nil (logging once when the agent lacks support)."
  [run-tools supported? run-id]
  (when (active? run-tools)
    (if supported?
      (start! (assoc run-tools :run-id run-id))
      (do (log/warn {:event :run-tools/attachment-unsupported :run-id run-id})
          nil))))

(m/=> advertised-tools [:=> [:cat scope/Scope [:maybe [:sequential :map]]] [:vector :map]])
(m/=> call-tool [:=> [:cat :map :map] [:map [:text :string] [:error? :boolean]]])
(m/=> handle-message [:=> [:cat :map :map] [:maybe :map]])
(m/=> start! [:=> [:cat :map] [:fn #(instance? Endpoint %)]])
(m/=> stop! [:=> [:cat [:fn #(instance? Endpoint %)]] :nil])
(m/=> stopped? [:=> [:cat [:fn #(instance? Endpoint %)]] :boolean])
(m/=> active? [:=> [:cat :any] :boolean])
(m/=> run-tools-config [:=> [:cat :map [:maybe :string]] [:maybe :map]])
(m/=> start-if-supported! [:=> [:cat :any :boolean :any] [:maybe [:fn #(instance? Endpoint %)]]])
