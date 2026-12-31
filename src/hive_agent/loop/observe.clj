;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.observe
  "Per-call observation port. The loop publishes facts; hosts own sinks."
  (:require [clojure.data.json :as json]
            [hive-agent.loop.transcript.entry :as entry]
            [hive-agent.llm.message :as msg]
            [hive-dsl.result :as r]
            [hive-ttracking.trace.context :as w3c]
            [taoensso.timbre :as log]))

(defprotocol ICallObserver
  (on-llm-call [this call])
  (on-tool-result [this result]))

(defprotocol ISpawnObserver
  "Optional second face of an observer: the resolved config of each spawn,
   published before the run mints its run-id. Kept apart from ICallObserver
   so a call-only sink implements nothing new."
  (on-spawn [this spawn]))

(defprotocol ITraceSource
  "Optional third face of an observer: the W3C ids one tool call of an agent
   gets when it STARTS. `tool-span-context` answers {:trace-id 32-hex
   :span-id 16-hex}, the ids its execute_tool span will carry, or nil when
   the observer traces no live run of that agent. The OTel run tracer
   (hive-agent.sixth-sense.otel.run) is the one production source."
  (tool-span-context [this agent-id]))

(defonce ^:private registry (atom {}))

(defonce ^:private trace-sources
  ;; The registered observers that are ITraceSources, by id: kept apart at
  ;; register! time so a tool call asks only them, with no satisfies? scan
  ;; of every observer per call.
  (atom {}))

(defn register!
  "Install an observer under id, replacing any previous registration."
  [id observer]
  (swap! registry assoc id observer)
  (if (satisfies? ITraceSource observer)
    (swap! trace-sources assoc id observer)
    (swap! trace-sources dissoc id))
  observer)

(defn unregister!
  "Remove an observer by id."
  [id]
  (swap! registry dissoc id)
  (swap! trace-sources dissoc id)
  nil)

(defn observers
  "Snapshot of registered observers."
  []
  (vals @registry))

(defn- notify!
  [method record]
  (doseq [observer (observers)]
    (let [out (r/try-effect* :observer/failed (method observer record))]
      (when (r/err? out)
        (log/warn "Call observer failed" {:kind (if (= method on-llm-call) :llm-call :tool-result)
                                          :agent-id (:agent-id record)}))))
  nil)

(defn notify-llm-call!
  "Publish one provider HTTP attempt; a failed observer cannot fail the call."
  [call]
  (when (seq @registry) (notify! on-llm-call call))
  nil)

(defn notify-tool-result!
  "Publish a history-bound tool result without clipping its text."
  [result]
  (when (seq @registry) (notify! on-tool-result result))
  nil)

(defn notify-spawn!
  "Publish one spawn, {:agent-id :config}, to every registered observer that
   satisfies ISpawnObserver; a failed observer cannot fail the spawn."
  [spawn]
  (doseq [observer (observers)
          :when (satisfies? ISpawnObserver observer)]
    (let [out (r/try-effect* :observer/failed (on-spawn observer spawn))]
      (when (r/err? out)
        (log/warn "Spawn observer failed" {:agent-id (:agent-id spawn)}))))
  nil)

(defn trace-ids
  "{:trace-id :span-id} of `m` when its :trace-id is 32 lower hex and its
   :span-id 16 lower hex, neither all zero; else nil. Both or neither. PURE."
  [m]
  (let [{:keys [trace-id span-id]} (when (map? m) m)]
    (when (and (w3c/trace-id? trace-id) (w3c/span-id? span-id))
      {:trace-id trace-id :span-id span-id})))

(defn tool-trace-context
  "The W3C ids a tool call of `agent-id` starting NOW gets: the first
   registered ITraceSource that answers valid ids (`trace-ids`), else nil.
   With no tracer installed (OTel off) this is nil and the call carries no
   ids. A failing source is skipped; never throws."
  [agent-id]
  (some (fn [o]
          (let [out (r/try-effect* :observer/failed (tool-span-context o agent-id))]
            (when (r/ok? out) (trace-ids (:ok out)))))
        (vals @trace-sources)))

(def tool-trace-meta-key
  "Metadata key of a tool result message carrying the call's start facts
   {:started-at epoch-ms :trace-id :span-id}, stamped by
   hive-agent.tools.bridge/execute-tool-call. Metadata: no wire codec sends it."
  :tool/trace)

(defn call-record
  "Project context and canonical provider response into a per-attempt record.
   Provider codecs normalize usage before it reaches this boundary (Anthropic's
   prompt_tokens already includes fresh, cache-write and cache-read tokens)."
  [{:keys [agent-id run-id turn attempt provider model-requested latency-ms]} response]
  (let [u (or (:usage response) {})]
    {:agent-id agent-id :run-id run-id :turn turn :attempt attempt
     :provider provider :model-requested model-requested
     :model-served (or (:model response) model-requested)
     :usage {:input (or (:prompt_tokens u) 0)
             :output (or (:completion_tokens u) 0)
             :cache-read (or (get-in u [:prompt_tokens_details :cached_tokens])
                             (:cache_read_input_tokens u) 0)
             :cache-write (or (:cache_creation_input_tokens u) 0)
             :reasoning (or (get-in u [:completion_tokens_details :reasoning_tokens]) 0)}
     :usage-raw (or (:usage-raw response) u)
     :latency-ms latency-ms :error? (boolean (:error response))}))

(defn tool-result-record
  "Project a tool result as actually appended to history; redact arguments
   with the transcript's existing redaction path before exposing them.
   The call's start facts, stamped on the result's metadata under
   `tool-trace-meta-key` when the call started, ride along: :started-at
   (epoch ms) when an integer, :ended-at (epoch ms, when the call ended,
   not when the batch did) when an integer, and :trace-id / :span-id when
   `trace-ids` admits them. Absent facts leave the keys absent.
   :decision is the guard/permission decision the bridge stamped on the
   result's metadata (:tool/decision, `hive-agent.tools.guard-gate/
   decision-of`), when it survived to here."
  [{:keys [agent-id run-id turn]} call result]
  (let [redacted (entry/redact-arguments
                  (or (msg/mget (msg/mget call :function) :arguments) "{}"))
        args (if (string? redacted)
               (try (json/read-str redacted) (catch Exception _ {})) {})
        text (msg/text-of (msg/content result))
        start (get (meta result) tool-trace-meta-key)
        decision (:tool/decision (meta result))]
    (cond-> (merge {:agent-id agent-id :run-id run-id :turn turn
                    :call-id (msg/tool-call-id result)
                    :tool (msg/mget (msg/mget call :function) :name)
                    :command (or (get args "command") (get args :command))
                    :args-redacted redacted
                    :text text :chars (count text)}
                   (trace-ids start))
      (integer? (:started-at start)) (assoc :started-at (long (:started-at start)))
      (integer? (:ended-at start)) (assoc :ended-at (long (:ended-at start)))
      (map? decision) (assoc :decision decision))))
