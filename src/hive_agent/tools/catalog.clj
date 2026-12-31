;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.tools.catalog
  "The live catalog of DELEGATED tools — the ones the HOST executor dispatches.

   hive-agent tells the LLM which tools exist; the host actually runs them.
   The advertised set is therefore a PROJECTION of the executable set, never a
   second list maintained beside it.

   Contract:
   - `delegated-schemas` returns OpenRouter-shaped schemas for exactly those
     tools the installed source reports as dispatchable.
   - The default source reads hive-mcp's agent registry by LATE symbol
     resolution, so hive-agent still compiles, tests and ships with no hive-mcp
     on the classpath. Absence is empty, never an exception.
   - Resolution is LIVE on every call. The host registry fills as addons mount,
     so a value captured at load time freezes the wrong set.
   - `IToolCatalog` is the seam: a caller with a different host — or a test
     that needs a known surface — installs its own source rather than reaching
     for the concrete registry."
  (:require [clojure.string :as str]
            [hive-addon.registry.commands :as addon-commands]
            [malli.core :as m]))

;; =============================================================================
;; The port
;; =============================================================================

(defprotocol IToolCatalog
  "Where the dispatchable tool surface comes from."
  (tool-schemas [this]
    "MCP-shaped tool schemas {:name :description :inputSchema}, or nil when
     no host answers. Must not throw."))

(defn- rr
  "requiring-resolve, or nil. Never throws: off-host the namespace is absent."
  [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(def hive-mcp-source
  "The default source: hive-mcp's live agent registry, reached late.

   Answers nil when hive-mcp is not on the classpath, and an empty seq when it
   is present but has registered nothing yet (a JVM where the server never
   booted) — both mean 'advertise the native tier only'."
  (reify IToolCatalog
    (tool-schemas [_]
      (when-let [get-schemas (rr 'hive-mcp.agent.registry/get-schemas)]
        (when-let [ensure! (rr 'hive-mcp.agent.registry/ensure-registered!)]
          (try (ensure!) (catch Throwable _ nil)))
        (try (get-schemas nil) (catch Throwable _ nil))))))

(def empty-source
  "A source that owns nothing. The off-host baseline, and what a test installs
   to assert the degraded path."
  (reify IToolCatalog
    (tool-schemas [_] nil)))

(defonce ^:private -source (atom nil))

(defn install-source!
  "Install `src` as the catalog's tool source. Idempotent by overwrite."
  [src]
  (when-not (satisfies? IToolCatalog src)
    (throw (ex-info "install-source! expects an IToolCatalog" {:src (type src)})))
  (reset! -source src)
  src)

(defn uninstall-source!
  "Forget the installed source; the hive-mcp default takes over again."
  []
  (reset! -source nil))

(defn current-source
  "The installed source, or the hive-mcp default."
  []
  (or @-source hive-mcp-source))

;; =============================================================================
;; Shape adaptation — MCP tool schema -> OpenRouter function schema
;; =============================================================================

(def ^:private empty-parameters
  {:type "object" :properties {} :required []})

(def extra-params-property
  "Declared home for a compact schema's command-specific params. Models pass
   only declared properties, so an open schema whose own params are not
   listed gets this object; the bridge merges it into the call."
  {:type        "object"
   :description (str "Command-specific parameters this compact schema does not list"
                     " (e.g. new-body, new-text, start-line, apply?). Keys are"
                     " merged into the call as top-level params.")})

(defn ->openrouter
  "Adapt one MCP tool schema {:name :description :inputSchema} to the
   OpenRouter/OpenAI function shape the LLM wire expects. An open schema
   (additionalProperties true) also declares `extra_params`."
  [{:keys [name description inputSchema]}]
  {:type "function"
   :function {:name        name
              :description (or description "")
              :parameters  (let [p (or inputSchema empty-parameters)]
                             (cond-> p
                               (nil? (:type p))     (assoc :type "object")
                               (nil? (:required p)) (assoc :required [])
                               (not (vector? (:required p)))
                               (update :required vec)
                               (true? (:additionalProperties p))
                               (assoc-in [:properties :extra_params] extra-params-property)))}})

;; =============================================================================
;; The catalog
;; =============================================================================

(defn delegated-schemas
  "OpenRouter schemas for every tool the host executor can dispatch, ordered by
   name. Empty vector when no host answers.

   The ORDER is load-bearing for prompt caching, not cosmetic: tools sit at the
   very front of the cached prefix, so a registry that hands back the same set
   in a different iteration order would invalidate the whole cached request —
   tools, system prompt and conversation alike. Sorting by name makes the
   advertised array a function of the SET, which is what actually changed."
  []
  (vec (sort-by (comp :name :function)
                (mapv ->openrouter (tool-schemas (current-source))))))

(defn delegated-names
  "Set of delegated tool names. Empty set when no host answers."
  []
  (into #{} (map (comp :name :function)) (delegated-schemas)))

(defn populated?
  "True when the source reports at least one dispatchable tool.

   Distinct from 'hive-mcp is on the classpath': a JVM that loaded the registry
   but never booted the server resolves the namespace fine and still has no
   tools. Callers that need a real delegated surface must test THIS."
  []
  (boolean (seq (delegated-schemas))))

(defn accepts-agent-id?
  "True when delegated tool `tool-name` declares an `agent_id` parameter.

   Attribution is read off the schema rather than a hand-listed set. The list
   this replaced still named hivemind/session/kanban — folded into swarm and
   project long ago — so ling actions were reaching those tools unattributed."
  [tool-name]
  (boolean
   (some (fn [s]
           (when (= tool-name (get-in s [:function :name]))
             (let [p (get-in s [:function :parameters :properties])]
               (or (contains? p "agent_id") (contains? p :agent_id)))))
         (delegated-schemas))))

(defn- answers?
  "True when the contributed COMMAND answers the call text ASKED: the command
   itself, or a verb under it (`repl` answers `repl eval`). PURE."
  [command asked]
  (or (= command asked) (str/starts-with? asked (str command " "))))

(defn command-accepts?
  "True when the addon command answering COMMAND of delegated tool TOOL-NAME
   declares param PARAM. Read off the contribution, not the tool's schema: a
   compact schema names no command's own params, and a param one command
   declares is not for its siblings."
  [tool-name command param]
  (let [asked (str/trim (str command))]
    (boolean
     (some (fn [[cmd {:keys [params]}]]
             (and (map? params)
                  (answers? cmd asked)
                  (some #(= param (name %)) (keys params))))
           (addon-commands/get-commands tool-name)))))

;; =============================================================================
;; Contracts — inert data until a scoped malli.instrument enables them
;; =============================================================================

(m/=> ->openrouter [:=> [:cat :map] :map])
(m/=> delegated-schemas [:=> [:cat] [:vector :map]])
(m/=> delegated-names [:=> [:cat] [:set :string]])
(m/=> populated? [:=> [:cat] :boolean])
(m/=> command-accepts? [:=> [:cat :string :any :string] :boolean])
