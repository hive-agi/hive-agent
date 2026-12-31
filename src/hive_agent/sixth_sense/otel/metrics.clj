;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.otel.metrics
  "The OTel METRICS side of Tool Flow: GenAI semantic-convention style
   counters and histograms over the same loop facts the run tracer
   (hive-agent.sixth-sense.otel.run) turns into spans, exported as OTLP/HTTP
   JSON ExportMetricsServiceRequests through the same port
   (otel/otlp-http-exporter) and the same bounded executor
   (otel/bounded-executor).

   INSTRUMENTS (cumulative temporality, explicit-bucket histograms):

     gen_ai.client.operation.duration  histogram s        one per provider attempt
                                       gen_ai.operation.name chat,
                                       gen_ai.provider.name, gen_ai.request.model,
                                       error.type _OTHER on a failed attempt
     gen_ai.client.token.usage         histogram {token}  one per metered response
                                       gen_ai.token.type input|output (input
                                       already includes the cache reads and
                                       writes, as in semconv)
     hive.client.token.cache           histogram {token}  the cache part of
                                       input, hive.token.cache read|write; its
                                       own instrument, so summing
                                       gen_ai.client.token.usage never double
                                       counts cache tokens
     hive.cost.usd                     sum {USD}          priced responses only
     hive.cost.unpriced_calls          sum {call}         a model with no known
                                       price: counted, NEVER exported as $0
     hive.tool.calls                   sum {call}         gen_ai.tool.name,
                                       hive.tool.outcome ok|error,
                                       hive.tool.decision.verdict (when judged)
     hive.tool.errors                  sum {call}         gen_ai.tool.name,
                                       error.type guard_refused|timeout|
                                       interrupted|tool_error
     hive.tool.duration                histogram s        the call's own time
     hive.tool.decision.wait           histogram s        the guard / consent
                                       wait, hive.tool.decision.verdict and
                                       hive.tool.decision.source
     hive.agent.runs                   sum {run}          hive.run.termination
     hive.agent.run.token.usage        histogram {token}  tokens of one whole
                                       run, gen_ai.token.type input|output
     hive.otel.export.dropped          sum {request}      export requests the
                                       bounded queue dropped (self-metric)

   The semconv names follow the GenAI metrics of
   open-telemetry/semantic-conventions-genai at otel/semconv-commit; the
   hive.* names are this namespace's own.

   BOUNDED CARDINALITY: no attribute ever carries an id (agent, run, card,
   call, trace or span), a reason text, tool arguments or results, or the
   endpoint. gen_ai.tool.name is a REGISTERED tool name (the tool bridge's
   available-tools, hive-agent.sixth-sense.otel.tool-names) or _OTHER: the
   model picks the name, so an unregistered one never mints a series nor
   exports its text. Tool, model and provider names are cut to 64 chars of
   [A-Za-z0-9._:/-]; verdicts, sources, outcomes and error types come from
   closed sets. A meter holds at most :max-series series (default 2000);
   past it a new series is folded into its instrument's overflow series,
   attributes {otel.metric.overflow true}, as the OTel SDK spec has it.

   SOURCES, the seams production already calls:
     observe/notify-llm-call!     -> on-llm-call      (duration)
     observe/notify-tool-result!  -> on-tool-result   (tool calls, errors,
                                                      duration, decision wait)
     :budget/cost-accumulated     -> event observer   (tokens, USD, unpriced),
       the payload hive-agent.cost/cost-event-payload builds from the run's
       Cost record, so the exported sums ARE the run's Cost record
     :loop/session-ended          -> event observer   (run counters, flush)

   NEVER BLOCKING: an observation is one swap! of an in-memory aggregate on
   the caller's thread; no I/O, no lock held across a call. Export runs on
   the bounded executor's ONE daemon worker: each flush (at run end, and every
   :interval-ms on one daemon scheduler thread) hands it one request; a full
   queue drops the request and counts it (export-status :dropped, exported
   as hive.otel.export.dropped).

   CONFIG (opt-in, DEFAULT OFF) — the same config.edn
   [:services :agent :sixth-sense :otel] section the run tracer reads, so the
   endpoint, :headers and :timeout-ms are shared:

     {:enabled? true
      :endpoint \"http://collector:4318/v1/traces\"
      :metrics? true                       ; required: metrics opt in apart
      ;; optional
      :metrics-endpoint \"http://collector:4318/v1/metrics\" ; default: the
                                           ; :endpoint with /v1/traces ->
                                           ; /v1/metrics
      :metrics-interval-ms 60000}          ; periodic flush, 1000..3600000

   Without :metrics? true (beside a section the tracer would accept) nothing
   is installed. hive-agent.addon initialize! calls install-from-config!,
   shutdown! calls uninstall!, and the addon's health summary reports
   :otel-metrics.

   Stratification (CPPB):
     L1 pure      : label, tool-error-type, call-points, tool-points,
                    cost-points, run-end-points, record-point, fold,
                    metrics-request, metrics-config
     L2 boundary  : metrics-meter (the observer), flush!
     L3 facade    : install-from-config!, uninstall!"
  (:require [clojure.string :as str]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.loop.observe :as observe]
            [hive-agent.sixth-sense.otel :as otel]
            [hive-agent.sixth-sense.otel.run :as run]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-agent.sixth-sense.otel.tool-names :as tn]))

;; =============================================================================
;; L1 — instruments
;; =============================================================================

(def duration-bounds
  "Explicit bucket bounds (s) of the duration histograms: the semconv
   advice for gen_ai.client.operation.duration."
  [0.01 0.02 0.04 0.08 0.16 0.32 0.64 1.28 2.56 5.12 10.24 20.48 40.96 81.92])

(def token-bounds
  "Explicit bucket bounds of the token histograms: the semconv advice for
   gen_ai.client.token.usage."
  [1 4 16 64 256 1024 4096 16384 65536 262144 1048576 4194304 16777216 67108864])

(def instruments
  "Instrument name -> {:kind :sum|:histogram :unit :description :bounds?
   :double?}. The closed set a meter records; a point naming any other
   instrument is ignored."
  {"gen_ai.client.operation.duration"
   {:kind :histogram :unit "s" :bounds duration-bounds
    :description "GenAI operation duration (one provider attempt)"}
   "gen_ai.client.token.usage"
   {:kind :histogram :unit "{token}" :bounds token-bounds
    :description "Tokens of one metered response, by gen_ai.token.type input|output"}
   "hive.client.token.cache"
   {:kind :histogram :unit "{token}" :bounds token-bounds
    :description "Cache tokens of one metered response, by hive.token.cache read|write (a part of input, not an addend)"}
   "hive.cost.usd"
   {:kind :sum :unit "{USD}" :double? true
    :description "USD of priced responses; unpriced ones are never counted as 0"}
   "hive.cost.unpriced_calls"
   {:kind :sum :unit "{call}" :description "Responses on a model with no known price"}
   "hive.tool.calls"
   {:kind :sum :unit "{call}" :description "Tool calls, by tool, outcome and decision verdict"}
   "hive.tool.errors"
   {:kind :sum :unit "{call}" :description "Failed tool calls, by tool and error.type"}
   "hive.tool.duration"
   {:kind :histogram :unit "s" :bounds duration-bounds
    :description "Wall time of one tool call"}
   "hive.tool.decision.wait"
   {:kind :histogram :unit "s" :bounds duration-bounds
    :description "Guard / consent wait before a tool call ran or was refused"}
   "hive.agent.runs"
   {:kind :sum :unit "{run}" :description "Ling runs ended, by termination"}
   "hive.agent.run.token.usage"
   {:kind :histogram :unit "{token}" :bounds token-bounds
    :description "Tokens of one whole run, by gen_ai.token.type"}
   "hive.otel.export.dropped"
   {:kind :sum :unit "{request}" :description "Metric export requests dropped by the bounded queue"}})

(def default-max-series
  "Series one meter holds before new ones fold into the overflow series."
  2000)

(def default-max-agents
  "Runs one meter keeps per-run state for at once; a run beyond is not
   tracked (its points are still recorded, its run-end totals are not)."
  4096)

(def overflow-attrs
  "The attributes of an instrument's overflow series (OTel SDK spec)."
  {"otel.metric.overflow" true})

;; =============================================================================
;; L1 — bounded attribute values
;; =============================================================================

(def ^:private max-label 64)

(defn- text [v]
  (cond (keyword? v) (subs (str v) 1)
        (some? v) (str v)))

(defn label
  "V as a bounded attribute value: its text cut to 64 chars, every char
   outside [A-Za-z0-9._:/-] replaced by `_`; nil for nil or blank. PURE."
  [v]
  (let [s (some-> (text v) str/trim)]
    (when-not (str/blank? s)
      (let [clean (str/replace s #"[^A-Za-z0-9._:/\-]" "_")]
        (subs clean 0 (min max-label (count clean)))))))

(m/=> label [:=> [:cat :any] [:maybe :string]])

(def ^:private verdicts
  "The closed set of hive.tool.decision.verdict values (guard-gate/decision-of)."
  #{"allow" "warn" "ask" "deny" "answered" "unjudged"})

(def ^:private sources
  "The closed set of named hive.tool.decision.source values; a rule id is
   exported as `rule`, anything else as `other`."
  #{"user" "hook" "permission" "guard" "ask-unresolved" "no-seam" "seam-threw"
    "interrupted" "grant" "sandbox" "carto-redirect"})

(defn- verdict-label [decision]
  (let [v (text (:decision/verdict decision))]
    (when (map? decision) (if (contains? verdicts v) v "other"))))

(defn- source-label [decision]
  (let [s (:decision/source decision)]
    (cond (contains? sources (text s)) (text s)
          (and (some? s) (= s (:decision/rule-id decision))) "rule"
          :else "other")))

;; =============================================================================
;; L1 — observations onto points {:name :attrs :value}
;; =============================================================================

(def ^:private timeout-re
  "The text bridge/lost-call-text answers a call the batch gave up on."
  #"^Error: tool '[^']*' timed out")

(defn tool-error-type
  "error.type of a tool-result-record, or nil when the call succeeded:
   interrupted when its worker was interrupted while the guard decided
   (guard-gate's :unjudged :interrupted decision: the call never ran),
   guard_refused when its guard :decision denied it, timeout when the batch
   gave up on it, tool_error for any other `Error:` result. The text is
   only matched, never exported. PURE."
  [record]
  (let [t (str (:text record))]
    (cond (= :interrupted (get-in record [:decision :decision/source])) "interrupted"
          (= :deny (get-in record [:decision :decision/verdict])) "guard_refused"
          (re-find timeout-re t) "timeout"
          (str/starts-with? t "Error:") "tool_error")))

(m/=> tool-error-type [:=> [:cat :map] [:maybe :string]])

(defn- chat-attrs [provider model]
  (cond-> {"gen_ai.operation.name" "chat"
           "gen_ai.provider.name" (or (label (otel/provider-name provider)) "unknown")}
    (label model) (assoc "gen_ai.request.model" (label model))))

(defn call-points
  "The points of one hive-agent.loop.observe/call-record: its duration on
   gen_ai.client.operation.duration (error.type _OTHER when it failed).
   Tokens are not taken here: they come from the metered cost event, so they
   sum to the run's Cost record. PURE."
  [call]
  (when (integer? (:latency-ms call))
    [{:name "gen_ai.client.operation.duration"
      :attrs (cond-> (chat-attrs (:provider call) (:model-requested call))
               (:error? call) (assoc "error.type" "_OTHER"))
      :value (/ (double (:latency-ms call)) 1000.0)}]))

(m/=> call-points [:=> [:cat :map] [:maybe [:vector :map]]])

(defn- tool-seconds [{:keys [started-at ended-at]}]
  (when (and (integer? started-at) (integer? ended-at) (<= started-at ended-at))
    (/ (double (- ended-at started-at)) 1000.0)))

(defn- wait-point [decision]
  (let [w (:decision/wait-ms decision)]
    (when (and (integer? w) (not (neg? w)))
      {:name "hive.tool.decision.wait"
       :attrs {"hive.tool.decision.verdict" (verdict-label decision)
               "hive.tool.decision.source" (source-label decision)}
       :value (/ (double w) 1000.0)})))

(defn- tool-name-label [tool tool-name?]
  (or (label (tn/bounded-name tool tool-name?)) tn/other-tool))

(defn tool-points
  "The points of one hive-agent.loop.observe/tool-result-record: one
   hive.tool.calls, one hive.tool.errors when it failed (`tool-error-type`),
   its hive.tool.duration when it carries both instants, and its
   hive.tool.decision.wait when the guard decision carries a wait.
   gen_ai.tool.name is the tool's name only when TOOL-NAME? (the registered
   tool names) admits it, else _OTHER. The decision's reason, the arguments
   and the result text are never attributes. PURE."
  [record tool-name?]
  (let [tool (tool-name-label (:tool record) tool-name?)
        err (tool-error-type record)
        decision (:decision record)
        verdict (verdict-label decision)
        base {"gen_ai.tool.name" tool "hive.tool.outcome" (if err "error" "ok")}
        secs (tool-seconds record)
        wait (wait-point decision)]
    (cond-> [{:name "hive.tool.calls" :value 1
              :attrs (cond-> base verdict (assoc "hive.tool.decision.verdict" verdict))}]
      err (conj {:name "hive.tool.errors" :value 1
                 :attrs {"gen_ai.tool.name" tool "error.type" err}})
      secs (conj {:name "hive.tool.duration" :attrs base :value secs})
      wait (conj wait))))

(m/=> tool-points [:=> [:cat :map :any] [:vector :map]])

(defn- n0 [x] (if (integer? x) (long x) 0))

(def ^:private token-types
  "[instrument type-attribute value cost-event key] of a cost event's
   :delta-tokens. input and output (gen_ai.token.type, semconv) are always
   recorded; the cache split rides on hive.client.token.cache under
   hive.token.cache, only when non-zero: input already includes the cache
   tokens, so they must not share an instrument summed across
   gen_ai.token.type."
  [["gen_ai.client.token.usage" "gen_ai.token.type" "input" :prompt-tokens]
   ["gen_ai.client.token.usage" "gen_ai.token.type" "output" :completion-tokens]
   ["hive.client.token.cache" "hive.token.cache" "read" :cache-read-tokens]
   ["hive.client.token.cache" "hive.token.cache" "write" :cache-write-tokens]])

(defn- token-points [attrs delta]
  (into []
        (keep (fn [[inst attr type k]]
                (let [n (n0 (get delta k))]
                  (when (or (pos? n) (= "gen_ai.client.token.usage" inst))
                    {:name inst :attrs (assoc attrs attr type) :value n}))))
        token-types))

(defn cost-points
  "The points of one :budget/cost-accumulated payload (hive-agent.cost/
   cost-event-payload) of a run on PROVIDER: this turn's tokens by type, its
   USD on hive.cost.usd when it was priced, and its UNPRICED calls (the
   turn's share of the run's :unpriced-calls, the run's count before this
   turn being PREV-UNPRICED) on hive.cost.unpriced_calls otherwise. An
   unpriced turn adds nothing to hive.cost.usd: unknown is never exported as
   0. PURE."
  [payload provider prev-unpriced]
  (let [attrs (chat-attrs provider (:model payload))
        delta (or (:delta-tokens payload) {})
        unpriced (max 0 (- (n0 (:unpriced-calls payload)) (n0 prev-unpriced)))
        usd (:delta-usd payload)]
    (cond-> (token-points attrs delta)
      (and (number? usd) (zero? unpriced))
      (conj {:name "hive.cost.usd" :attrs attrs :value (double usd)})
      (pos? unpriced)
      (conj {:name "hive.cost.unpriced_calls" :attrs attrs :value unpriced}))))

(m/=> cost-points [:=> [:cat :map :any] [:vector :map]])

(defn run-end-points
  "The points of a run that ended with TERMINATION, whose metered tokens
   were TOTALS {:input :output}: one hive.agent.runs, and the run's tokens on
   hive.agent.run.token.usage when it metered any response. PURE."
  [termination totals]
  (cond-> [{:name "hive.agent.runs" :value 1
            :attrs {"hive.run.termination" (or (label (some-> termination name)) "unknown")}}]
    (map? totals)
    (into (for [[type k] [["input" :input] ["output" :output]]]
            {:name "hive.agent.run.token.usage"
             :attrs {"gen_ai.token.type" type}
             :value (n0 (get totals k))}))))

(m/=> run-end-points [:=> [:cat :any :any] [:vector :map]])

;; =============================================================================
;; L1 — the aggregate
;; =============================================================================

(defn- new-agg [{:keys [kind bounds]}]
  (if (= :histogram kind)
    {:count 0 :sum 0.0 :min nil :max nil :buckets (vec (repeat (inc (count bounds)) 0))}
    {:sum 0}))

(defn- bucket-index
  "The OTLP explicit bucket of V: the first bound V is at most (upper bound
   inclusive), else the overflow bucket past the last bound."
  [bounds v]
  (or (first (keep-indexed (fn [i b] (when (<= v b) i)) bounds))
      (count bounds)))

(defn- add-value [agg {:keys [kind bounds]} v]
  (if (= :histogram kind)
    (-> agg
        (update :count inc)
        (update :sum + (double v))
        (update :min #(if % (min % v) v))
        (update :max #(if % (max % v) v))
        (update-in [:buckets (bucket-index bounds v)] inc))
    (update agg :sum + v)))

(defn- series-key
  "The series POINT lands in within SERIES: its own, unless that is new and
   the meter already holds MAX - 1 series; then its instrument's overflow
   series. The limit counts the overflow series, as in the OTel SDK spec, so
   a meter never holds more than MAX series (plus one overflow series per
   instrument at worst)."
  [series {:keys [name attrs]} max]
  (let [own [name attrs]]
    (if (or (contains? series own) (< (count series) (dec max)))
      own
      [name overflow-attrs])))

(defn record-point
  "STATE (a meter aggregate {:series {[name attrs] agg}}) with POINT
   {:name :attrs :value} folded in, under the :max-series cap. A point of an
   unknown instrument or with a non-numeric or negative value is ignored.
   PURE."
  [state {:keys [name value] :as point} max-series]
  (let [inst (get instruments name)]
    (if (and inst (number? value) (not (neg? value)))
      (let [k (series-key (:series state) point (or max-series default-max-series))]
        (update-in state [:series k] #(add-value (or % (new-agg inst)) inst value)))
      state)))

(m/=> record-point [:=> [:cat :map :map [:maybe :int]] :map])

(defn- record-all [state points max-series]
  (reduce #(record-point %1 %2 max-series) state points))

(defn- track-run
  "STATE with the run of AGENT-ID updated by F (its per-run state, nil when
   new), unless the meter already tracks :max-agents other runs."
  [state agent-id f max-agents]
  (if (and (some? agent-id)
           (or (contains? (:agents state) agent-id)
               (< (count (:agents state)) (or max-agents default-max-agents))))
    (update-in state [:agents agent-id] f)
    state))

(defn- add-run-tokens [run payload]
  (let [d (:delta-tokens payload)]
    (-> (or run {})
        (update-in [:tokens :input] (fnil + 0) (n0 (:prompt-tokens d)))
        (update-in [:tokens :output] (fnil + 0) (n0 (:completion-tokens d)))
        (assoc :unpriced (n0 (:unpriced-calls payload))))))

(defn- fold-run-end [state {:keys [agent-id termination]} max-series]
  (-> state
      (record-all (run-end-points termination (get-in state [:agents agent-id :tokens])) max-series)
      (update :agents dissoc agent-id)))

(defn fold
  "STATE with one observation OBS folded in. OBS is
     {:obs :call     :record call-record}
     {:obs :tool     :record tool-result-record}
     {:obs :cost     :agent-id :payload cost-event-payload}
     {:obs :run-end  :agent-id :termination}
   LIMITS is {:max-series :max-agents :tool-name?}, :tool-name? being the
   predicate over the registered tool names that bounds gen_ai.tool.name
   (absent: every tool name is _OTHER). The provider a run's cost is
   attributed to is the one its last LLM call named. PURE given a pure
   :tool-name?."
  [state obs {:keys [max-series max-agents tool-name?]}]
  (case (:obs obs)
    :call (let [r (:record obs)]
            (-> state
                (record-all (call-points r) max-series)
                (track-run (:agent-id r) #(assoc (or % {}) :provider (:provider r)) max-agents)))
    :tool (record-all state (tool-points (:record obs) tool-name?) max-series)
    :cost (let [run (get-in state [:agents (:agent-id obs)])]
            (-> state
                (record-all (cost-points (:payload obs) (:provider run) (:unpriced run)) max-series)
                (track-run (:agent-id obs) #(add-run-tokens % (:payload obs)) max-agents)))
    :run-end (fold-run-end state obs max-series)
    state))

(m/=> fold [:=> [:cat :map :map :map] :map])

;; =============================================================================
;; L1 — OTLP/JSON encoding (opentelemetry-proto ExportMetricsServiceRequest)
;; =============================================================================

(defn- otlp-value [v]
  (cond (string? v) {"stringValue" v}
        (boolean? v) {"boolValue" v}
        (integer? v) {"intValue" (str v)}
        :else {"doubleValue" (double v)}))

(defn- otlp-attributes [m]
  (mapv (fn [[k v]] {"key" k "value" (otlp-value v)}) (sort-by key m)))

(def ^:private cumulative
  "AGGREGATION_TEMPORALITY_CUMULATIVE."
  2)

(defn- data-point [inst attrs agg {:keys [start-ns now-ns]}]
  (let [common {"attributes" (otlp-attributes attrs)
                "startTimeUnixNano" (str start-ns)
                "timeUnixNano" (str now-ns)}]
    (cond
      (= :histogram (:kind inst))
      (cond-> (assoc common
                     "count" (str (:count agg))
                     "sum" (double (:sum agg))
                     "bucketCounts" (mapv str (:buckets agg))
                     "explicitBounds" (mapv double (:bounds inst)))
        (:min agg) (assoc "min" (double (:min agg)) "max" (double (:max agg))))
      (:double? inst) (assoc common "asDouble" (double (:sum agg)))
      :else (assoc common "asInt" (str (long (:sum agg)))))))

(defn- otlp-metric [name inst points]
  (let [body {"aggregationTemporality" cumulative "dataPoints" (vec points)}]
    (cond-> {"name" name "unit" (:unit inst) "description" (:description inst)}
      (= :histogram (:kind inst)) (assoc "histogram" body)
      (= :sum (:kind inst)) (assoc "sum" (assoc body "isMonotonic" true)))))

(defn- with-dropped
  "SERIES with the hive.otel.export.dropped series set to DROPPED, when the
   executor counted any."
  [series dropped]
  (if (and (integer? dropped) (pos? dropped))
    (assoc series ["hive.otel.export.dropped" {}] {:sum dropped})
    series))

(defn metrics-request
  "The OTLP/JSON ExportMetricsServiceRequest of the meter aggregate STATE at
   :now-ns (every series cumulative since :start-ns), one resource with
   service.name :service-name, one instrumentation scope; :dropped (the
   executor's drop count) adds hive.otel.export.dropped. nil when the meter
   holds no series. PURE."
  [state {:keys [service-name dropped] :as opts}]
  (let [series (with-dropped (:series state) dropped)]
    (when (seq series)
      {"resourceMetrics"
       [{"resource" {"attributes" (otlp-attributes {"service.name" (or service-name run/default-service-name)})}
         "scopeMetrics"
         [{"scope" {"name" "hive-agent.sixth-sense.otel.metrics"}
           "metrics" (vec (for [[name group] (sort-by key (group-by ffirst series))
                                :let [inst (get instruments name)]]
                            (otlp-metric name inst
                                         (for [[[_ attrs] agg] (sort-by (comp str second key) group)]
                                           (data-point inst attrs agg opts)))))}]}]})))

(m/=> metrics-request [:=> [:cat :map :map] [:maybe :map]])

;; =============================================================================
;; L1 — the config section
;; =============================================================================

(def default-interval-ms
  "Periodic flush interval of an installed meter."
  60000)

(def ^:private IntervalMs [:int {:min 1000 :max 3600000}])

(defn- metrics-url
  "The metrics URL of SECTION: its :metrics-endpoint, else its traces
   :endpoint with a trailing /v1/traces made /v1/metrics, else nil (metrics
   are never POSTed to a traces URL)."
  [section endpoint]
  (let [explicit (some-> (:metrics-endpoint section) str str/trim)]
    (cond (not (str/blank? explicit)) explicit
          (str/ends-with? endpoint "/v1/traces")
          (str (subs endpoint 0 (- (count endpoint) (count "/v1/traces"))) "/v1/metrics"))))

(defn metrics-config
  "The meter's options the :otel SECTION names, or nil when metrics are OFF:
   the section must be one run/read-config accepts (:enabled? true and an
   :endpoint) AND carry :metrics? true, and a metrics URL must be known
   (`metrics-url`). :headers, :timeout-ms, :queue-capacity and :service-name
   are the tracer's (shared). :metrics-interval-ms outside 1000..3600000
   falls back to `default-interval-ms`. PURE: never throws."
  [section]
  (when-let [cfg (run/read-config section)]
    (when (true? (:metrics? section))
      (when-let [url (metrics-url section (:endpoint cfg))]
        (let [iv (:metrics-interval-ms section)]
          (assoc cfg
                 :endpoint url
                 :interval-ms (if (m/validate IntervalMs iv) iv default-interval-ms)))))))

(m/=> metrics-config [:=> [:cat :any] [:maybe :map]])

;; =============================================================================
;; L2 — the meter: an event observer AND an observe/ICallObserver
;; =============================================================================

(defn- epoch-ns []
  (let [i (java.time.Instant/now)]
    (+ (* 1000000000 (.getEpochSecond i)) (.getNano i))))

(defn- event-obs
  "The observation an event vector names, or nil for one the meter does not
   read."
  [[event-id payload]]
  (case event-id
    :budget/cost-accumulated {:obs :cost :agent-id (:agent-id payload) :payload payload}
    :loop/session-ended {:obs :run-end :agent-id (:agent-id payload)
                         :termination (run/outcome->termination (:outcome payload))}
    nil))

(defn- fold!
  "Swap OBS into the meter's STATE*. Never throws."
  [state* limits obs]
  (try (swap! state* fold obs limits)
       (catch Throwable t
         (log/warn "metric observation dropped" {:obs (:obs obs) :error (.getName (class t))})))
  nil)

(defn- flush-request!
  "Hand the meter's current request to EXECUTOR, which POSTs it through
   EXPORTER off the caller's thread; a full queue drops it and counts it.
   Never throws. `ctx` is {:state* :executor :exporter :service-name
   :start-ns :now}."
  [{:keys [state* executor exporter service-name start-ns now]}]
  (try
    (when-let [req (metrics-request @state* {:service-name service-name :start-ns start-ns
                                             :now-ns (now)
                                             :dropped (:dropped (otel/export-status executor))})]
      (executor #(try (exporter req)
                      (catch Throwable t
                        (log/warn "OTLP metrics exporter threw" {:error (.getName (class t))})))))
    (catch Throwable t
      (log/warn "metrics flush dropped" {:error (.getName (class t))})))
  nil)

(defn- scheduler
  "One daemon thread running FLUSH every INTERVAL-MS, or nil when the
   interval is not positive."
  [flush interval-ms]
  (when (and (integer? interval-ms) (pos? interval-ms))
    (doto (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
           (reify java.util.concurrent.ThreadFactory
             (newThread [_ r]
               (doto (Thread. ^Runnable r "hive-agent-otel-metrics")
                 (.setDaemon true)))))
      (.scheduleAtFixedRate ^Runnable flush (long interval-ms) (long interval-ms)
                            java.util.concurrent.TimeUnit/MILLISECONDS))))

(defprotocol IFlush
  (flush! [this] "Hand the meter's cumulative request to its executor now."))

(defn metrics-meter
  "The meter of ling runs: ONE object that is an event observer for
   hive-agent.events.dispatch/observe! (a fn of an event vector), an
   observe/ICallObserver, and IFlush. Derefs to {:series n :agents n :export
   (otel/export-status of its executor)}; closes by stopping its scheduler
   and its executor. A run's end flushes.

   opts: :exporter (IOtlpExport, required, else nil), :executor (fn of a
   thunk; default a fresh otel/bounded-executor of :queue-capacity),
   :now-ns (clock, epoch nanos), :service-name, :max-series, :max-agents,
   :interval-ms (periodic flush; nil or 0 = none), :tool-names (0-arity fn
   answering the registered tool names; default tool-names/registered-names
   over the tool bridge): gen_ai.tool.name of any other name is _OTHER."
  [{:keys [exporter executor now-ns service-name max-series max-agents interval-ms
           queue-capacity tool-names]
    :or {now-ns epoch-ns queue-capacity otel/default-queue-capacity}}]
  (when exporter
    (let [state* (atom {:series {} :agents {}})
          names (or tool-names (tn/registered-names))
          limits {:max-series max-series :max-agents max-agents
                  :tool-name? (fn [tool] (contains? (names) tool))}
          executor (or executor (otel/bounded-executor {:capacity queue-capacity
                                                        :thread-name "hive-agent-otel-metrics-export"}))
          ctx {:state* state* :executor executor :exporter exporter
               :service-name service-name :start-ns (now-ns) :now now-ns}
          flush-fn #(flush-request! ctx)
          sched (scheduler flush-fn interval-ms)]
      (reify
        clojure.lang.IFn
        (invoke [_ event-v]
          (when-let [obs (event-obs event-v)]
            (fold! state* limits obs)
            (when (= :run-end (:obs obs)) (flush-fn)))
          nil)
        observe/ICallObserver
        (on-llm-call [_ record] (fold! state* limits {:obs :call :record record}))
        (on-tool-result [_ record] (fold! state* limits {:obs :tool :record record}))
        IFlush
        (flush! [_] (flush-fn))
        clojure.lang.IDeref
        (deref [_] (let [s @state*]
                     {:series (count (:series s)) :agents (count (:agents s))
                      :export (otel/export-status executor)}))
        java.io.Closeable
        (close [_]
          (when sched (.shutdownNow ^java.util.concurrent.ExecutorService sched))
          (otel/stop! executor))))))

;; =============================================================================
;; L3 — installation from the operator's config
;; =============================================================================

(defonce ^:private installed
  ;; The meter install-from-config! registered last, kept so a later install
  ;; or an uninstall stops its scheduler and export worker.
  (atom nil))

(defn- register! [meter]
  (if meter
    (do (dispatch/observe! ::metrics meter)
        (observe/register! ::metrics meter))
    (do (dispatch/unobserve! ::metrics)
        (observe/unregister! ::metrics)))
  nil)

(defn- build [cfg {:keys [make-exporter] :as opts}]
  (when cfg
    (when-let [exporter ((or make-exporter
                             (fn [c] (otel/otlp-http-exporter (:endpoint c)
                                                              (select-keys c [:headers :timeout-ms]))))
                         cfg)]
      (metrics-meter (merge (select-keys cfg [:queue-capacity :service-name :interval-ms])
                            (dissoc opts :config :make-exporter)
                            {:exporter exporter})))))

(defn install-from-config!
  "Install the meter from config.edn [:services :agent :sixth-sense :otel]
   (see the ns docstring). OPT-IN and OFF by default: nothing is installed
   unless that section is ON for the tracer AND carries :metrics? true;
   otherwise anything installed earlier is uninstalled and nil answered.
   opts: :config (the RAW section; default run/config-section),
   :make-exporter (cfg -> IOtlpExport, default otel/otlp-http-exporter over
   the metrics URL with the section's :headers and :timeout-ms); the rest
   goes to `metrics-meter` (:executor, :now-ns, :interval-ms, :max-series).
   Never throws into a mount. Returns the installed meter or nil."
  ([] (install-from-config! {}))
  ([{:keys [config] :as opts}]
   (let [section (if (contains? opts :config) config (run/config-section))
         meter (try (build (metrics-config section) opts)
                    (catch Throwable t
                      (log/warn "otel metrics not installed" {:error (.getName (class t))})
                      nil))]
     (locking installed
       (let [previous (first (reset-vals! installed meter))]
         (register! meter)
         (when previous (otel/stop! previous))
         meter)))))

(defn uninstall!
  "Remove the meter from both registries and stop its scheduler and export
   worker. Returns nil."
  []
  (locking installed
    (register! nil)
    (when-let [previous (first (reset-vals! installed nil))]
      (otel/stop! previous)))
  nil)

(m/=> install-from-config!
      [:function [:=> [:cat] :any] [:=> [:cat [:maybe :map]] :any]])
(m/=> uninstall! [:=> [:cat] :nil])
(m/=> metrics-meter [:=> [:cat :map] :any])
