;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.tools.observation
  "Tool observations for a ling's tool calls.

   hive-mcp reports every finished route-middleware call to its tool observers
   (`hive-mcp.server.routes.middleware/emit-observation!`). A headless ling's
   calls never pass that middleware: native tools run in the ling JVM and
   delegated ones go to the raw executor. `hive-agent.tools.bridge/execute-tool-call`
   is the one choke point for both, so it builds the same observation here and
   hands it to the emitter.

   The emitter is soft: `ctx` `:emit-observation` (a 1-arg fn, or nil for
   none) when present, else the host's emit-observation!, resolved late
   because hive-agent does not require hive-mcp. Absent, nothing happens.
   Emitting never throws, so it can never change a tool result."
  (:require [clojure.string :as str]
            [hive-agent.tools.grant-gate :as grant-gate]
            [hive-dsl.resolve :refer [try-resolve]]
            [taoensso.timbre :as log]
            [hive-agent.loop.observe :as observe]))

(def host-emitter-sym
  "The host fn every observer is reached through."
  'hive-mcp.server.routes.middleware/emit-observation!)

(defn error-content?
  "True when a tool result's text reports a failure (`Error:` prefix)."
  [content]
  (and (string? content) (str/starts-with? content "Error:")))

(defn- outcome-of
  "{:outcome :ok :result r} | {:outcome :error :result/:error ...} for the
   content text or the throwable a call ended with."
  [content-or-throwable]
  (cond
    (instance? Throwable content-or-throwable) {:outcome :error :error content-or-throwable}
    (error-content? content-or-throwable)      {:outcome :error :error content-or-throwable}
    :else                                      {:outcome :ok :result content-or-throwable}))

(defn- trace-context-fn
  "The (fn [agent-id] -> {:trace-id :span-id} or nil) a call draws its W3C
   ids from: ctx's `:trace-context` when ctx carries the key (nil = none),
   else hive-agent.loop.observe/tool-trace-context, which asks the installed
   OTel run tracer and answers nil when none runs."
  [ctx]
  (if (contains? ctx :trace-context) (:trace-context ctx) observe/tool-trace-context))

(defn start-call
  "The start facts of one tool call, taken when it STARTS: {:tool :input
   :started-at (epoch ms)} plus :trace-id / :span-id, the ids its OTel
   execute_tool span will carry, when a tracer answers valid ones. The ONE
   place a tool call's span id is minted; both the tool observation (Tool
   Flow) and the history-bound result record (OTel) read it from here.
   Never throws: a failing trace source leaves the ids absent."
  [ctx tool-name parsed-args]
  (let [ids (try (when-let [f (trace-context-fn ctx)]
                   (observe/trace-ids (f (:agent-id ctx))))
                 (catch Throwable _ nil))]
    (merge {:tool tool-name :input parsed-args
            :started-at (System/currentTimeMillis)}
           ids)))

(defn end-call
  "`call` (from `start-call`) ended now: :at (epoch ms) assoc'd, unless it
   already carries one. The one place a call's end instant is taken, so the
   tool observation (:at) and the stamped result (:ended-at) agree."
  [call]
  (if (integer? (:at call)) call (assoc call :at (System/currentTimeMillis))))

(defn stamp-result
  "Tool result message `result` carrying the facts of `call` (:started-at,
   the W3C ids when present, and :ended-at from the call's :at when it ended)
   as metadata under observe/tool-trace-meta-key, so
   observe/tool-result-record reads the same ids and instants the
   observation carried; the call's guard/permission :decision rides as
   :tool/decision metadata (never a message key: the result goes to the
   provider wire). A non-map result is returned unchanged."
  [result call]
  (if (map? result)
    (cond-> (vary-meta result assoc observe/tool-trace-meta-key
                       (cond-> (select-keys call [:started-at :trace-id :span-id])
                         (integer? (:at call)) (assoc :ended-at (:at call))))
      (map? (:decision call)) (vary-meta assoc :tool/decision (:decision call)))
    result))

(defn stamped?
  "True when tool result `result` already carries a call's facts
   (`stamp-result`)."
  [result]
  (contains? (meta result) observe/tool-trace-meta-key))

(def decision-keys
  "The :decision/* keys an observation may carry (see `tool-observation`)."
  [:decision/verdict :decision/source :decision/wait-ms :decision/reason
   :decision/rule-id :decision/would-verdict :decision/granted])

(defn tool-observation
  "The observation of one finished tool call, the shape of hive-mcp's
   `tool-observation`: :tool :input (parsed args) :agent-id and
   :verified-caller-id (ctx's agent) :cwd :command (`grant-gate/command-of`)
   :at (epoch ms, end) :started-at (epoch ms), :outcome :ok|:error and
   :result (content) or :error (error text or the throwable). :outcome is
   :error when the content starts with \"Error:\" or the call threw.

   The guard/permission decision of the call (`hive-agent.tools.guard-gate/
   decision-of`) is merged in, `decision-keys` only: :decision/verdict
   (:allow :warn :ask :deny :answered :unjudged), :decision/source (rule id,
   :user, :hook, :permission, :guard, or the hive-agent gate that refused:
   :grant :sandbox :carto-redirect :carto-translate), :decision/wait-ms (the
   seam's time, the operator's consent wait for an ask, apart from
   execution) and, when present, :decision/reason :decision/rule-id
   :decision/would-verdict :decision/granted. A refused call is observed too:
   its verdict is :deny and :outcome keeps its meaning (the refusal text).

   `call` is {:tool tool-name :input parsed-args :started-at ms :at ms
   :decision {:decision/... }}, plus the W3C :trace-id / :span-id
   `start-call` drew for it when a tracer runs: those are copied as they
   are and are absent when the call has none."
  [ctx {:keys [tool input started-at at decision] :as call} content-or-throwable]
  (merge {:tool               tool
          :input              input
          :agent-id           (:agent-id ctx)
          :verified-caller-id (:agent-id ctx)
          :cwd                (:cwd ctx)
          :command            (some-> (grant-gate/command-of input) name)
          :at                 at
          :started-at         started-at}
         (observe/trace-ids call)
         (outcome-of content-or-throwable)
         (when (map? decision)
           (select-keys decision decision-keys))))

(defn emitter
  "The 1-arg observation fn for `ctx`, or nil: `:emit-observation` when ctx
   carries the key (nil disables), else the host's."
  [ctx]
  (if (contains? ctx :emit-observation)
    (:emit-observation ctx)
    (try-resolve host-emitter-sym)))

(defn emit!
  "Hand `observation` to ctx's emitter. Nil when there is none. A throwing
   emitter is logged and ignored."
  [ctx observation]
  (when-let [emit (emitter ctx)]
    (try
      (emit observation)
      nil
      (catch Throwable t
        (log/debug t "[bridge] tool observation emitter threw; ignored"
                   {:tool (:tool observation)})
        nil))))

(defn observe!
  "Report one finished call: build its observation from the content text or
   throwable and emit it. `call` is {:tool :input :started-at} and, when the
   caller already ended it (`end-call`), :at; otherwise it ends now.
   Never throws; returns nil."
  [ctx call content-or-throwable]
  (try
    (when (emitter ctx)
      (emit! ctx (tool-observation ctx (end-call call) content-or-throwable)))
    (catch Throwable t
      (log/debug t "[bridge] tool observation suppressed" {:tool (:tool call)})
      nil)))
