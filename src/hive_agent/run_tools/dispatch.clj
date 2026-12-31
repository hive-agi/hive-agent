(ns hive-agent.run-tools.dispatch
  "The two ports a run-tools endpoint reaches the hive through, and their
   production adapters. Neither requires a hive-mcp namespace.

     IToolDispatch  run one ALREADY-SCOPED tool call. Production: the same
                    `hive-agent.tools.bridge/execute-tool-call` in-process
                    lings dispatch through, so the host guard seam and the
                    delegated executor are the lings' own.
     IToolSurface   the MCP schemas of the tools the host can dispatch.
                    Production: hive-agent.tools.catalog's live source.

   A call answers {:text string :error? boolean}."
  (:require [clojure.string :as str]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [malli.core :as m]))

(def CallResult [:map [:text :string] [:error? :boolean]])

(defprotocol IToolDispatch
  (dispatch-call [this tool args]
    "Run TOOL with ARGS (keyword-keyed map, already admitted by the scope and
     its guards). Return {:text :error?}. Must not throw."))

(defprotocol IToolSurface
  (tool-schemas [this]
    "MCP tool schemas {:name :description :inputSchema} the host can
     dispatch, or nil. Must not throw."))

(defn error-text?
  "True when a bridge tool result TEXT reports a failure or a refusal."
  [text]
  (boolean (and (string? text)
                (or (str/starts-with? text "Error:") (str/starts-with? text "REFUSED")))))

(defrecord BridgeDispatch [ctx]
  IToolDispatch
  (dispatch-call [_ tool args]
    (let [clean (if (map? args) (dissoc args :agent_id :agent-id "agent_id" "agent-id") {})
          {:keys [content]} (bridge/execute-tool-call
                             ctx {:id "run-tools" :function {:name tool :arguments clean}})
          text (if (string? content) content (str content))]
      {:text text :error? (error-text? text)})))

(defn bridge-dispatch
  "The production dispatch for a run whose host workspace is CWD. The context
   names no agent: the run's scope is its grant, and a model-written agent_id
   is never trusted."
  [cwd]
  (->BridgeDispatch (bridge/make-context {:cwd cwd})))

(def catalog-surface
  "The production surface: the host catalog, read live on every call."
  (reify IToolSurface
    (tool-schemas [_]
      (try (catalog/tool-schemas (catalog/current-source)) (catch Throwable _ nil)))))

(m/=> error-text? [:=> [:cat :any] :boolean])
(m/=> bridge-dispatch [:=> [:cat [:maybe :string]] [:fn #(satisfies? IToolDispatch %)]])
