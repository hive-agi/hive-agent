;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.otel
  "Pure projection of a finished ling run onto GenAI invoke_agent span data.

   Per-call GenAI spans (STD-04 O2). Span and attribute names follow the
   OpenTelemetry GenAI semantic conventions, which are still in Development,
   so they are pinned to one commit of
   open-telemetry/semantic-conventions-genai:
   ae8214a8f3a98786071736855093b74621174dc4 (2026-11-23), read from
   model/gen-ai/registry.yaml and model/gen-ai/spans.yaml at that commit.

   `llm-call-span` projects a hive-agent.loop.observe call record onto a
   `chat` inference span (gen_ai.client.inference, kind CLIENT, name
   `chat {gen_ai.request.model}`); `tool-result-span` projects a tool result
   record onto an `execute_tool` span (kind INTERNAL, name
   `execute_tool {gen_ai.tool.name}`). `span-observer` is the ICallObserver
   doing both for every call and handing each span, encoded as an OTLP/JSON
   ExportTraceServiceRequest, to the IOtlpExport port off the caller's
   thread. The port's one adapter, `otlp-http-exporter`, POSTs to the traces
   URL of config.edn [:services :agent :sixth-sense :otel :endpoint] (see
   `configured`) with that section's :headers; nil, the default, builds no
   exporter and sends nothing.

   Installation from that section is OPT-IN and OFF by default: it turns on
   only when the section carries :enabled? true beside a non-blank :endpoint:

     {:services {:agent {:sixth-sense
                         {:otel {:enabled? true
                                 :endpoint \"http://collector:4318/v1/traces\"
                                 ;; optional: collector auth headers (never logged)
                                 :headers {\"Authorization\" \"Bearer ...\"}
                                 :timeout-ms 5000      ;; connect and read each
                                 :queue-capacity 512   ;; spans held before drop
                                 :service-name \"hive-agent\"}}}}}

   hive-agent.addon initialize! installs the run tracer that reads it
   (hive-agent.sixth-sense.otel.run/install-from-config!): one root
   `invoke_agent` span per ling run (run-id), a `turn N` span per turn, and
   the chat and execute_tool spans above under their turn, exported as one
   OTLP/JSON request when the run ends. This namespace keeps the per-call
   projection, the port, the bounded executor and the single-span observer a
   host may still build with `span-observer` and `install-from-config!`.

   Export is bounded. By default each observer owns one `bounded-executor`:
   a fixed-capacity queue (512 spans unless :queue-capacity says otherwise)
   drained by one daemon worker thread. A span offered to a full queue is
   dropped and counted; the caller never blocks and never throws, so a dead
   or slow collector costs at most the queue, never a thread per span.
   `export-status` reads the counters and `stop!` ends the worker.

   Spans join the parent hop's W3C trace context when the caller supplies
   one in the step-8 context shape {:trace-id :parent-id :flags}; a missing
   or malformed context means no parent. A valid parent whose trace-flags
   clear the sampled bit is honoured: that span is not exported. With the
   default :parent-fn (no parent) every span roots its own one-span trace;
   a host that wants a run's spans in one trace must supply :parent-fn.
   This ns parses no traceparent header and reads no environment.

   gen_ai.agent.id carries the ling id, as invoke-agent-span does, because
   the plan asks for it, although the registry reserves the attribute for
   stable hosted-agent ids. gen_ai.agent.name is set only when the host
   supplies a name: the registry requires it to be low cardinality, which a
   ling id is not. Message content, tool arguments and tool results are
   opt-in in the convention and are never recorded here.

   Ids, the OTLP/JSON encoding and the POST itself are hive-ttracking-trace's,
   the span library every hive process shares. This ns owns what is GenAI."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-agent.loop.observe :as observe]
            [hive-ttracking.trace.context :as w3c]
            [hive-ttracking.trace.export.otlp-http :as otlp-http]
            [hive-ttracking.trace.json :as json]
            [hive-ttracking.trace.otlp :as otlp]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(defn- text [v]
  (when (some? v)
    (if (keyword? v) (subs (str v) 1) (str v))))

(defn invoke-agent-span
  "Project `run` and its terminal `exit` to span data, without recording a span.
   OpenTelemetry semantic-conventions-genai, GenAI agent spans (Development),
   https://github.com/open-telemetry/semantic-conventions-genai/blob/main/docs/gen-ai/gen-ai-agent-spans.md
   (consulted 2026-10-04; general recording-errors links v1.44.0).

   run: {:agent-id :name :run-id :model :provider :started-at :usage
         {:input-tokens :output-tokens}}. exit: {:termination :error/type
   :killed-by :ended-at}, optionally with :sense/detail carrying the exit
   contract's :termination and :error/type. Timestamps pass through unchanged;
   callers supply them (no clock). Token counts are included only when known.
   Agent id is the ling id, not a fabricated hosted-agent resource id. The
   run id is a conversation id only when the caller supplies one. A missing
   provider is recorded as `unknown` to satisfy the required provider key;
   it does not claim a particular upstream provider. This is a projection,
   not an exporter or an OpenTelemetry dependency."
  [run exit]
  (let [detail      (:sense/detail exit)
        termination (some-> (or (:termination exit) (:termination detail)) text keyword)
        failed?     (not (contains? #{:completed :parked} termination))
        agent-name  (text (:name run))
        error-type  (or (some-> (or (:error/type exit) (:error/type detail)) text keyword)
                        (when (= :aborted termination)
                          (some-> (or (:killed-by exit) (:killed-by detail)) text keyword))
                        termination)
        usage       (:usage run)
        attrs       (cond-> {"gen_ai.operation.name" "invoke_agent"
                             "gen_ai.agent.id" (text (:agent-id run))
                             "gen_ai.agent.name" agent-name
                             "gen_ai.provider.name" (or (text (:provider run)) "unknown")}
                      (:run-id run) (assoc "gen_ai.conversation.id" (text (:run-id run)))
                      (:model run) (assoc "gen_ai.request.model" (text (:model run)))
                      (some? (:input-tokens usage)) (assoc "gen_ai.usage.input_tokens" (:input-tokens usage))
                      (some? (:output-tokens usage)) (assoc "gen_ai.usage.output_tokens" (:output-tokens usage))
                      failed? (assoc "error.type" (or (text error-type) "_OTHER")))]
    {:name (if agent-name (str "invoke_agent " agent-name) "invoke_agent")
     :attributes attrs
     :status (if failed? "ERROR" "OK")
     :start (:started-at run)
     :end (:ended-at exit)}))

;; ---------------------------------------------------------------------------
;; Per-call spans: schema and ids
;; ---------------------------------------------------------------------------

(def semconv-commit
  "Commit of open-telemetry/semantic-conventions-genai the names come from."
  "ae8214a8f3a98786071736855093b74621174dc4")

(def AttrValue [:or :string :int :boolean :double])

(def ^:private required-attributes
  "Operation name -> the gen_ai attributes the convention requires of it.
   `turn` is a HIVE operation: semconv-genai at the pinned commit defines no
   turn span, so this ns names a turn `turn N` with gen_ai.operation.name
   `turn` and the turn index as hive.turn, and requires nothing of it."
  {"chat" #{"gen_ai.operation.name" "gen_ai.provider.name"}
   "execute_tool" #{"gen_ai.operation.name" "gen_ai.tool.name"}
   "invoke_agent" #{"gen_ai.operation.name" "gen_ai.provider.name"}
   "turn" #{}})

(def SpanMap
  "One finished GenAI span, before OTLP encoding. Attribute keys are the
   semconv names; the required ones per operation must be present."
  [:and
   [:map
    [:name :string]
    [:kind [:enum :client :internal]]
    [:trace-id w3c/TraceId]
    [:span-id w3c/SpanId]
    [:parent-span-id {:optional true} w3c/SpanId]
    [:trace-state {:optional true} :string]
    [:start-ns :int]
    [:end-ns :int]
    [:status [:enum "UNSET" "OK" "ERROR"]]
    [:attributes [:map-of :string AttrValue]]]
   [:fn {:error/message "required gen_ai attributes for the operation"}
    (fn [{:keys [attributes]}]
      (let [op (get attributes "gen_ai.operation.name")]
        (and (contains? required-attributes op)
             (every? #(contains? attributes %) (required-attributes op)))))]
   [:fn {:error/message "end before start"}
    (fn [{:keys [start-ns end-ns]}] (<= start-ns end-ns))]])

(def valid-span?
  "SpanMap compiled once: validating a span never recompiles the schema.
   Public so a run tracer (hive-agent.sixth-sense.otel.run) drops exactly the
   spans this ns would."
  (m/validator SpanMap))

(defn valid-context
  "The step-8 W3C context `ctx` when it is well formed, else nil: a
   missing or malformed parent is no parent, never an error."
  [ctx]
  (when (and (map? ctx) (w3c/trace-id? (:trace-id ctx)) (w3c/span-id? (:parent-id ctx)))
    ctx))

(def ^:private flags? (m/validator w3c/Flags))

(defn sampled?
  "false only when `ctx` is a valid W3C parent context whose trace-flags
   (two lower-hex digits, or an int 0-255) clear the sampled bit 0x01.
   A missing or malformed parent, or missing or malformed flags, counts as
   sampled, so such a span is exported as before."
  [ctx]
  (let [flags (:flags (valid-context ctx))]
    (cond
      (and (integer? flags) (<= 0 flags 255)) (odd? flags)
      (flags? flags) (w3c/sampled? {:flags flags})
      :else true)))

(defn- thread-local-digit
  "A hex digit's value from ThreadLocalRandom. Non-blocking: no lock, no
   syscall, no file read. A default SecureRandom is NativePRNG, which reads
   /dev/urandom under a global lock on the tool thread; W3C trace and span
   ids need uniqueness, not cryptographic randomness."
  []
  (.nextInt (java.util.concurrent.ThreadLocalRandom/current) 16))

(defn id-source
  "The id generator a host hands a span tree: (fn [n-bytes] -> lower-hex id)
   of 2*n-bytes digits, all-zero ids never returned. opts: :random-fn (no
   args, an int whose low 4 bits make one digit), the injectable seam;
   without it ids come from ThreadLocalRandom, which never locks or reads a
   file on the calling (tool) thread."
  ([] (id-source {}))
  ([{:keys [random-fn]}]
   (let [digit (if random-fn #(bit-and (long (random-fn)) 0xf) thread-local-digit)]
     (fn [n-bytes] (w3c/hex-id (* 2 (int n-bytes)) digit)))))

;; ---------------------------------------------------------------------------
;; Per-call spans: pure projections
;; ---------------------------------------------------------------------------

(def ^:private provider-names
  "hive-agent provider ids onto gen_ai.provider.name well-known values at the
   pinned commit. Any other provider passes through by name (the registry
   is open); a missing one is `unknown`, as in invoke-agent-span."
  {"anthropic" "anthropic" "claude" "anthropic"
   "openai" "openai" "chatgpt" "openai" "codex" "openai"
   "kimi" "moonshot_ai" "moonshot" "moonshot_ai"
   "vertex" "gcp.vertex_ai" "gemini" "gcp.gemini"
   "bedrock" "aws.bedrock" "groq" "groq" "mistral" "mistral"
   "deepseek" "deepseek" "xai" "x_ai" "perplexity" "perplexity"
   "cohere" "cohere" "ollama" "ollama"})

(defn provider-name
  "gen_ai.provider.name for a hive-agent provider id."
  [provider]
  (if-let [p (text provider)]
    (get provider-names (str/lower-case p) p)
    "unknown"))

(defn- span-ids
  "Trace placement: a valid parent context gives its trace-id, parent span
   and tracestate; otherwise `trace-id` (a fresh root) and no parent."
  [{:keys [parent trace-id span-id]}]
  (let [ctx (valid-context parent)
        ts (some->> (:tracestate ctx) seq (str/join ","))]
    (cond-> {:trace-id (or (:trace-id ctx) trace-id) :span-id span-id}
      ctx (assoc :parent-span-id (:parent-id ctx))
      ts (assoc :trace-state ts))))

(defn- common-attrs [record agent-name]
  (cond-> {}
    (:agent-id record) (assoc "gen_ai.agent.id" (text (:agent-id record)))
    agent-name (assoc "gen_ai.agent.name" (text agent-name))
    (:run-id record) (assoc "gen_ai.conversation.id" (text (:run-id record)))))

(defn- pos-count [n] (when (and (integer? n) (pos? n)) (long n)))

(defn llm-call-span
  "Project one hive-agent.loop.observe/call-record onto a `chat` inference
   span. opts: :span-id, :trace-id (root used when :parent is absent or
   malformed), :parent (step-8 W3C context), :agent-name, :end-ns (epoch
   nanos the call ended). Start is end minus the record's :latency-ms.
   Token counts are recorded only for a call that answered; cache and
   reasoning counts only when non-zero, as the convention recommends.
   call-record's input count already includes cache reads and writes."
  [call {:keys [agent-name end-ns] :as opts}]
  (let [model (text (:model-requested call))
        served (text (:model-served call))
        failed? (boolean (:error? call))
        usage (:usage call)
        start-ns (- end-ns (* 1000000 (long (or (:latency-ms call) 0))))
        attrs (cond-> (merge (common-attrs call agent-name)
                             {"gen_ai.operation.name" "chat"
                              "gen_ai.provider.name" (provider-name (:provider call))})
                model (assoc "gen_ai.request.model" model)
                (and served (not failed?)) (assoc "gen_ai.response.model" served)
                (and (not failed?) (integer? (:input usage)))
                (assoc "gen_ai.usage.input_tokens" (long (:input usage)))
                (and (not failed?) (integer? (:output usage)))
                (assoc "gen_ai.usage.output_tokens" (long (:output usage)))
                (and (not failed?) (pos-count (:cache-read usage)))
                (assoc "gen_ai.usage.cache_read.input_tokens" (pos-count (:cache-read usage)))
                (and (not failed?) (pos-count (:cache-write usage)))
                (assoc "gen_ai.usage.cache_write.input_tokens" (pos-count (:cache-write usage)))
                (and (not failed?) (pos-count (:reasoning usage)))
                (assoc "gen_ai.usage.reasoning.output_tokens" (pos-count (:reasoning usage)))
                failed? (assoc "error.type" "_OTHER"))]
    (merge (span-ids opts)
           {:name (if model (str "chat " model) "chat")
            :kind :client
            :start-ns start-ns
            :end-ns end-ns
            :status (if failed? "ERROR" "UNSET")
            :attributes attrs})))

(defn- decision-attrs
  "Span attributes for a tool record's :decision (hive-agent.tools.guard-gate/
   decision-of): verdict, source, rule id and the guard's wait in ms, under
   hive.tool.decision.*; a :deny also sets error.type guard_refused. The
   guard's reason text is not recorded (it may quote the call)."
  [decision]
  (when (map? decision)
    (let [kw (fn [k] (when-let [v (get decision k)] (if (keyword? v) (subs (str v) 1) (str v))))]
      (cond-> {}
        (kw :decision/verdict) (assoc "hive.tool.decision.verdict" (kw :decision/verdict))
        (kw :decision/source)  (assoc "hive.tool.decision.source" (kw :decision/source))
        (kw :decision/rule-id) (assoc "hive.tool.decision.rule_id" (kw :decision/rule-id))
        (int? (:decision/wait-ms decision))
        (assoc "hive.tool.decision.wait_ms" (:decision/wait-ms decision))
        (= :deny (:decision/verdict decision)) (assoc "error.type" "guard_refused")))))

(defn tool-result-span
  "Project one hive-agent.loop.observe/tool-result-record onto an
   `execute_tool` span. Same opts as llm-call-span. The span starts at the
   record's :started-at (epoch ms, taken when the call started) and ends at
   the record's :ended-at (epoch ms, taken when THAT call ended, so parallel
   calls of one batch do not all end at the batch's end), never later than
   `end-ns` (when the record was observed). A record without :ended-at ends
   at `end-ns`; one without :started-at, or one later than the end, starts
   at the end. Arguments and result text are opt-in in the convention and
   are not recorded. The record's guard :decision becomes
   hive.tool.decision.* attributes (`decision-attrs`); a refused call is an
   ERROR span with error.type guard_refused."
  [result {:keys [agent-name end-ns] :as opts}]
  (let [tool (or (text (:tool result)) "unknown")
        dattrs (decision-attrs (:decision result))
        started (:started-at result)
        ended (:ended-at result)
        end-ns (if (integer? ended)
                 (min end-ns (* 1000000 (long ended)))
                 end-ns)
        start-ns (if (integer? started)
                   (min end-ns (* 1000000 (long started)))
                   end-ns)
        attrs (cond-> (merge (common-attrs result agent-name)
                             {"gen_ai.operation.name" "execute_tool"
                              "gen_ai.tool.name" tool}
                             dattrs)
                (:call-id result) (assoc "gen_ai.tool.call.id" (text (:call-id result))))]
    (merge (span-ids opts)
           {:name (str "execute_tool " tool)
            :kind :internal
            :start-ns start-ns
            :end-ns end-ns
            :status (if (get dattrs "error.type") "ERROR" "UNSET")
            :attributes attrs})))

;; ---------------------------------------------------------------------------
;; OTLP/JSON encoding (opentelemetry-proto ExportTraceServiceRequest)
;; ---------------------------------------------------------------------------

(defn- ns->ms
  "Epoch nanoseconds as exact epoch milliseconds: a ratio loses no digit."
  [ns]
  (/ ns 1000000))

(defn- shared-span
  "SpanMap `s` as a hive-ttracking.trace.span/Span."
  [{:keys [parent-span-id start-ns end-ns status attributes] :as s}]
  (assoc (select-keys s [:trace-id :span-id :trace-state :name :kind])
         :parent-id parent-span-id
         :start (ns->ms start-ns)
         :end (ns->ms end-ns)
         :status ({"UNSET" :unset "OK" :ok "ERROR" :error} status)
         :attrs (update-keys attributes keyword)))

(defn export-request
  "OTLP/JSON ExportTraceServiceRequest for `spans` (SpanMap values), one
   resource with service.name `service-name`, one instrumentation scope, the
   spans in the order given. Keys are the wire's own names, as strings."
  ([spans] (export-request spans "hive-agent"))
  ([spans service-name]
   (walk/stringify-keys
    (otlp/request (mapv shared-span spans)
                  {:service service-name :scope "hive-agent.sixth-sense.otel" :as-given? true}))))

;; ---------------------------------------------------------------------------
;; Port IOtlpExport and its one adapter
;; ---------------------------------------------------------------------------

(def IOtlpExport
  "Port: a fn of one export-request map that delivers it somewhere. A fn
   contract, not a defprotocol, so this ns defines no protocol. Its return
   value is ignored and a throw is caught by the observer."
  [:fn {:error/message "a fn of one OTLP/JSON export request"} ifn?])

(defn- http-post [url {:keys [headers body timeout-ms]}]
  (otlp-http/http-post url headers body timeout-ms))

(defn- collector-headers
  "The entries of `headers` a collector is sent: strings onto strings, and
   never a content type, which is always JSON."
  [headers]
  (into {}
        (filter (fn [[k v]] (and (string? k) (string? v) (not= "content-type" (str/lower-case k)))))
        headers))

(defn otlp-http-exporter
  "IOtlpExport adapter: POST each request as OTLP/HTTP JSON to `endpoint`,
   the full traces URL (e.g. http://collector:4318/v1/traces). nil when
   `endpoint` is nil or blank: no endpoint, no exporter, nothing sent.
   opts: :post-fn (url {:headers :body :timeout-ms} -> {:status}, default the
   shared library's POST, which follows no redirect, so a header never reaches
   another host), :timeout-ms (connect and read timeout each, default 5000), :headers
   (a map of string keys onto string values sent with every POST, e.g. a
   collector's authorization; content-type is always application/json and
   wins over a :headers entry that means to change it). A failed POST is
   logged, never thrown. The log names the HTTP status or the exception
   class only, never the endpoint (which can carry credentials) and never a
   header value."
  ([endpoint] (otlp-http-exporter endpoint {}))
  ([endpoint {:keys [post-fn timeout-ms headers] :or {timeout-ms 5000}}]
   (when (and (string? endpoint) (not (str/blank? endpoint)))
     (let [post (or post-fn http-post)
           sent (collector-headers headers)]
       (fn [request]
         (try
           (let [resp (post endpoint {:headers sent
                                      :body (json/write request)
                                      :timeout-ms timeout-ms})]
             (when-not (<= 200 (or (:status resp) 0) 299)
               (log/warn "OTLP export refused" {:status (:status resp)}))
             resp)
           (catch Throwable t
             (log/warn "OTLP export failed" {:error (.getName (class t))})
             nil)))))))

;; ---------------------------------------------------------------------------
;; Bounded export executor
;; ---------------------------------------------------------------------------

(def default-queue-capacity
  "Spans an observer's export queue holds before new ones are dropped."
  512)

(def max-queue-capacity
  "The largest export queue a bounded-executor builds: a request is a whole
   run, so 65536 queued runs is already far past any sane collector backlog."
  65536)

(def QueueCapacity
  "A :queue-capacity an operator may configure: 1..max-queue-capacity."
  [:int {:min 1 :max max-queue-capacity}])

(defn clamp-capacity
  "CAPACITY held to 1..max-queue-capacity; the default for a non-integer.
   PURE: never throws, so no configured value can abort a mount or OOM."
  [capacity]
  (if (integer? capacity)
    (if (pos? capacity) (min capacity max-queue-capacity) 1)
    default-queue-capacity))

(defn bounded-executor
  "A bounded export executor: callable as a fn of one thunk, which it puts
   on a queue of :capacity (default 512) drained in order by ONE daemon
   worker thread. A thunk offered to a full queue, or after stop!, is
   DROPPED and counted; the caller never blocks and never throws. A thunk
   that throws is counted as failed and the worker goes on. A thunk that
   hangs holds only the worker: later thunks queue up to the capacity, then
   drop. So a dead collector costs at most the queue, never a thread.
   `export-status` reads {:capacity :queued :dropped :completed :failed
   :running?}; `stop!` ends the worker (waiting up to :stop-wait-ms,
   default 1000) and counts what was still queued as dropped; a submit
   racing stop! is counted as dropped too. A POST blocked in a socket read
   cannot be interrupted: the daemon worker then outlives stop! until the
   exporter's own timeout, and exits without taking more work.
   :completed counts thunks that returned, i.e. export attempts.
   opts: :capacity, :thread-name, :stop-wait-ms."
  ([] (bounded-executor {}))
  ([{:keys [capacity thread-name stop-wait-ms]
     :or {capacity default-queue-capacity
          thread-name "hive-agent-otel-export"
          stop-wait-ms 1000}}]
   (let [capacity (int (clamp-capacity capacity))
         queue (java.util.concurrent.ArrayBlockingQueue. capacity)
         dropped (java.util.concurrent.atomic.AtomicLong.)
         completed (java.util.concurrent.atomic.AtomicLong.)
         failed (java.util.concurrent.atomic.AtomicLong.)
         running (java.util.concurrent.atomic.AtomicBoolean. true)
         work (fn []
                (while (.get running)
                  (try
                    (let [thunk (.take queue)]
                      (try
                        (thunk)
                        (.incrementAndGet completed)
                        (catch Throwable _ (.incrementAndGet failed))))
                    (catch InterruptedException _ nil))))
         worker (doto (Thread. ^Runnable work (str thread-name))
                  (.setDaemon true)
                  (.start))
         status (fn []
                  {:capacity capacity
                   :queued (.size queue)
                   :dropped (.get dropped)
                   :completed (.get completed)
                   :failed (.get failed)
                   :running? (.isAlive worker)})
         submit (fn [thunk]
                  (try
                    (if (and (.get running) (.offer queue thunk))
                      ;; A stop! that ran between the check and the offer
                      ;; has already drained the queue: take the thunk back
                      ;; and count it, so no span is lost uncounted.
                      (when (and (not (.get running)) (.remove queue thunk))
                        (.incrementAndGet dropped))
                      (.incrementAndGet dropped))
                    (catch Throwable _ (.incrementAndGet dropped)))
                  nil)
         stop (fn []
                (.set running false)
                (.interrupt worker)
                (try (.join worker (long stop-wait-ms))
                     (catch InterruptedException _ nil))
                (let [left (java.util.ArrayList.)]
                  (.drainTo queue left)
                  (.addAndGet dropped (long (.size left))))
                nil)]
     (reify
       clojure.lang.IFn
       (invoke [_ thunk] (submit thunk))
       clojure.lang.IDeref
       (deref [_] (status))
       java.io.Closeable
       (close [_] (stop))))))

(defn export-status
  "Counters of a bounded-executor, or of a span-observer's executor:
   {:capacity :queued :dropped :completed :failed :running?}. nil for an
   executor without counters (a plain fn) and for nil."
  [x]
  (when (instance? clojure.lang.IDeref x) @x))

(defn stop!
  "End the worker of a bounded-executor, or of a span-observer's executor.
   Spans still queued are counted as dropped; later spans are dropped.
   A no-op for anything without a worker, nil included. Returns nil."
  [x]
  (when (instance? java.io.Closeable x) (.close ^java.io.Closeable x))
  nil)

;; ---------------------------------------------------------------------------
;; The observer
;; ---------------------------------------------------------------------------

(defn- epoch-ns []
  (let [i (java.time.Instant/now)]
    (+ (* 1000000000 (.getEpochSecond i)) (.getNano i))))

(defn span-observer
  "An observe/ICallObserver turning each LLM call into a `chat` span and
   each tool result into an `execute_tool` span, exported through the
   IOtlpExport port `exporter`. nil when `exporter` is nil.
   opts: :parent-fn (record -> step-8 W3C context or nil, default no parent),
   :agent-name-fn (record -> low-cardinality agent name or nil),
   :random-fn (default none: ThreadLocalRandom ids), :now-ns (clock, epoch nanos),
   :executor (fn of a thunk; default a fresh bounded-executor of
   :queue-capacity spans, default 512, so export runs off the loop's
   thread on one daemon worker and drops when full), :service-name.
   A span whose valid parent context is not sampled is not exported. A
   span that fails SpanMap is dropped with a warning, never exported.
   The observer derefs to its executor's export-status and closes by
   stopping it, so `export-status` and `stop!` accept the observer."
  [exporter & [{:keys [parent-fn agent-name-fn random-fn now-ns executor
                       queue-capacity service-name]
                :or {parent-fn (constantly nil) agent-name-fn (constantly nil)
                     now-ns epoch-ns queue-capacity default-queue-capacity
                     service-name "hive-agent"}}]]
  (when exporter
    (let [ids (id-source {:random-fn random-fn})
          executor (or executor (bounded-executor {:capacity queue-capacity}))
          emit (fn [project record]
                 (let [parent (parent-fn record)]
                   (when (sampled? parent)
                     (let [span (project record
                                         {:parent parent
                                          :agent-name (agent-name-fn record)
                                          :trace-id (ids 16)
                                          :span-id (ids 8)
                                          :end-ns (now-ns)})]
                       (if (valid-span? span)
                         (let [request (export-request [span] service-name)]
                           (executor #(try (exporter request)
                                           (catch Throwable t
                                             (log/warn "OTLP exporter threw"
                                                       {:error (.getName (class t))})))))
                         (log/warn "GenAI span dropped: invalid" {:name (:name span)}))))
                   nil))]
      (reify
        observe/ICallObserver
        (on-llm-call [_ call] (emit llm-call-span call))
        (on-tool-result [_ result] (emit tool-result-span result))
        clojure.lang.IDeref
        (deref [_] (export-status executor))
        java.io.Closeable
        (close [_] (stop! executor))))))

(defonce ^:private installed
  ;; The observer install-from-config! registered last, kept so a later
  ;; install or uninstall stops its export worker instead of leaking it.
  (atom nil))

(defn install-from-config!
  "Register the SINGLE-SPAN GenAI observer under ::spans when config.edn
   [:services :agent :sixth-sense :otel] names an endpoint (and, when the
   section is the one a host wrote, :enabled? true — see
   hive-agent.sixth-sense.otel.run, whose installer the addon calls); with
   none (the default) register nothing and unregister any earlier one. The
   earlier observer's export worker is stopped either way. Concurrent calls
   are serialized, so the registered observer is always the last one
   installed and is live.
   opts: :endpoint overrides the config read; :make-exporter (endpoint ->
   IOtlpExport, default otlp-http-exporter); the rest goes to
   span-observer. Returns the installed observer or nil."
  ([] (install-from-config! {}))
  ([{:keys [make-exporter] :as opts}]
   (let [endpoint (if (contains? opts :endpoint)
                    (:endpoint opts)
                    (when-let [read (requiring-resolve 'hive-agent.config/config-edn-value)]
                      (let [section (read [:services :agent :sixth-sense :otel])]
                        (when (and (map? section) (true? (:enabled? section)))
                          (:endpoint section)))))]
     (locking installed
       (let [exporter (when (and (string? endpoint) (not (str/blank? endpoint)))
                        ((or make-exporter otlp-http-exporter) endpoint))
             observer (span-observer exporter (dissoc opts :endpoint :make-exporter))
             previous (first (reset-vals! installed observer))]
         (if observer
           (observe/register! ::spans observer)
           (observe/unregister! ::spans))
         (stop! previous)
         observer)))))
