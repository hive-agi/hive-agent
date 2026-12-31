(ns hive-agent.run-tools.attach
  "Projection of one run-tools endpoint descriptor {:url :token :name} into
   what a runtime's CLI understands. Keyed by the runtime's attachment
   protocol, not by vendor: every ACP runtime (agy, kimi) shares the ONE :acp
   projection, an ACP McpServer of type http with an Authorization header.

   A runtime whose CLI takes its MCP servers another way (codex: a config
   flag; claude: an --mcp-config file) adds a `project` method of its own;
   nothing here changes. Not implemented yet: card note on
   an earlier report."
  (:require [hive-agent.run-tools.token :as token]
            [malli.core :as m]))

(def Descriptor
  [:map [:url :string] [:token [:fn token/token?]] [:name :string]])

(defmulti project
  "The runtime-native MCP server configuration for DESCRIPTOR under
   attachment protocol KIND. Extend with defmethod."
  (fn [kind _descriptor] kind))

(defmethod project :default [kind _]
  (throw (ex-info "No run-tools attachment for this runtime."
                  {:error :run-tools/no-attachment :kind kind})))

(defmethod project :acp [_ {:keys [url name] :as descriptor}]
  {:type    "http"
   :name    name
   :url     url
   :headers [{:name "Authorization" :value (str "Bearer " (token/reveal (:token descriptor)))}]})

(defn supports-http-mcp?
  "True when an ACP InitializeResponse advertises HTTP MCP server support."
  [initialized]
  (true? (get-in initialized [:agentCapabilities :mcpCapabilities :http])))

(defn mcp-servers
  "The ACP session/new `mcpServers` vector for an optional DESCRIPTOR: one
   http server, or [] when the run has no bridge."
  [descriptor]
  (if descriptor [(project :acp descriptor)] []))

(m/=> supports-http-mcp? [:=> [:cat [:maybe :map]] :boolean])
(m/=> mcp-servers [:=> [:cat [:maybe Descriptor]] [:vector :map]])
