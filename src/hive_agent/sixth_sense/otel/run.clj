;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.otel.run
  "Installation and the run span tree of the GenAI telemetry.

   hive-agent.sixth-sense.otel projects ONE call (or tool result) onto a
   GenAI span. This namespace installs it from the operator's config and
   gives a ling run its tree, exported as ONE OTLP/JSON request when the run
   ends:

     invoke_agent            the run: otel/invoke-agent-span, trace root
     └─ turn N               one per turn (hive.turn N)
        ├─ chat <model>      otel/llm-call-span, one per provider attempt
        └─ execute_tool <t>  otel/tool-result-span, one per tool result

   Parent linkage is the existing step-8 W3C context shape
   {:trace-id :parent-id :flags}: the run joins the trace its host put in
   the environment (TRACEPARENT / TRACESTATE, as
   hive-mcp.agent.headless/trace-env stamps them on a child ling) when one is
   there — the root is then a child of that parent and the run's trace is the
   caller's trace — and otherwise roots its own trace. A parent context that
   clears the sampled bit starts a run that exports nothing and draws no id.

   CONFIG (opt-in, DEFAULT OFF) — config.edn
   [:services :agent :sixth-sense :otel]:

     {:enabled? true                                   ; required: opt in
      :endpoint \"http://collector:4318/v1/traces\"      ; required: the full
                                                       ; traces URL
      ;; optional, with their defaults
      :headers {\"Authorization\" \"Bearer ...\"}         ; sent with each POST,
                                                       ; NEVER logged
      :timeout-ms 5000                                 ; connect and read each
      :queue-capacity 512                              ; requests held before drop
      :service-name \"hive-agent\"}                     ; resource service.name

   Without :enabled? true and a non-blank :endpoint nothing is installed:
   install-from-config! registers nothing, unregisters what an earlier
   install left and builds no exporter. hive-agent.addon initialize! calls
   it and shutdown! calls uninstall!, so the host's config is the one switch.
   `read-config` is the pure projection of that section, applied ONCE to the
   raw section `*config-source*` answers (default config.edn; a test or a
   host binds another source). :queue-capacity must be an integer in
   1..65536 and :timeout-ms in 1..600000; anything else falls back to the
   default and is logged (the key, never the value), so no section can throw
   out of a mount or size an unbounded queue.

   RUN BOUNDS: a repeated :loop/session-started of a live run keeps the
   first start, and a repeated :loop/turn-started keeps that turn's spans;
   each repeat is counted and exported on the root span
   (hive.run.repeat_starts, hive.run.repeat_turn_starts). A run holds at
   most `default-max-spans` turn/chat/tool spans; past it a span is dropped
   and counted (hive.run.spans_dropped), its token usage still summed.

   BOUNDED EXPORT: the tracer hands one request per finished run to one
   otel/bounded-executor — a fixed-capacity queue drained by ONE daemon
   worker thread. A full queue drops the request and counts it; the loop
   thread never blocks and never throws; the state of a run beyond `max-runs`
   is dropped, not kept. The HTTP adapter logs the status or the exception
   class only, never the endpoint and never a header value.

   Stratification (CPPB):
     L1 pure      : read-config, parse-traceparent, outcome->termination,
                    apply-fact (the fold), run-export, run-tree
     L2 boundary  : traceparent-env, event-fact, fold!, export-run!, run-tracer
     L3 facade    : install-from-config!, uninstall!"

  (:require [clojure.string :as str]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.loop.observe :as observe]
            [hive-agent.sixth-sense.otel :as otel]
            [hive-ttracking.trace.context :as w3c]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; L1 — the config section (a pure read of an operator's map)
;; =============================================================================

(def config-key
  "The config.edn path of the run tracer's options."
  [:services :agent :sixth-sense :otel])

(def default-timeout-ms
  "Connect and read timeout of one export POST, each, in ms."
  5000)

(def default-service-name
  "resource service.name the exported spans carry."
  "hive-agent")

(def default-max-runs
  "Runs the tracer keeps state for at once. A run that never ends is dropped
   beyond this, never kept."
  4096)

(def max-queue-capacity
  "The largest :queue-capacity a section may ask for (otel/max-queue-capacity);
   a larger, non-integer or non-positive value falls back to the default."
  otel/max-queue-capacity)

(def default-max-spans
  "Spans one run keeps (turn, chat and execute_tool; the root is never
   counted). Past it a span is dropped and counted under the run's
   :anomalies :spans-dropped, exported as hive.run.spans_dropped."
  2048)

(defn- non-blank [v] (when (and (string? v) (not (str/blank? v))) (str/trim v)))

(defn- string-headers
  "The map of `m`'s string keys onto string values: a header a collector
   could be sent, any other entry dropped. PURE."
  [m]
  (into {} (filter (fn [[k v]] (and (string? k) (string? v)))) m))

(def ^:private TimeoutMs
  "A :timeout-ms an operator may configure: 1 ms .. 10 minutes."
  [:int {:min 1 :max 600000}])

(defn- bounded
  "V as a long when it (or the integer a string spells) satisfies SCHEMA,
   else nil. PURE: never throws, whatever V is."
  [schema v]
  (let [n (cond (integer? v) v
                (string? v) (parse-long (str/trim v))
                :else nil)]
    (when (and n (m/validate schema n)) (long n))))

(defn- option
  "[value rejected] of the option K of section M under SCHEMA: the valid
   value, else DEFAULT; `rejected` is the configured value it refused (nil
   when it was absent or valid). PURE."
  [m k schema default]
  (if-let [v (bounded schema (get m k))]
    [v nil]
    [default (get m k)]))

(defn read-config
  "The run tracer's options the :otel section `m` names, or nil when the
   section does not opt in — :enabled? true beside a non-blank :endpoint is
   what turns it ON, so an absent, empty or half-written section is OFF. The
   defaults of `default-timeout-ms`, otel/default-queue-capacity and
   `default-service-name` fill what the section leaves out; :headers carries
   string keys onto string values only. :queue-capacity is validated against
   otel/QueueCapacity (1..otel/max-queue-capacity) and :timeout-ms against
   1..600000: a value outside, or not an integer, falls back to the default
   and is named in the result's metadata under :rejected, so the installer
   can log it. PURE: never throws."
  [m]
  (when (map? m)
    (let [endpoint (non-blank (:endpoint m))]
      (when (and (true? (:enabled? m)) endpoint)
        (let [[timeout bad-timeout] (option m :timeout-ms TimeoutMs default-timeout-ms)
              [capacity bad-capacity] (option m :queue-capacity otel/QueueCapacity
                                              otel/default-queue-capacity)
              rejected (cond-> {}
                         (some? bad-timeout) (assoc :timeout-ms bad-timeout)
                         (some? bad-capacity) (assoc :queue-capacity bad-capacity))]
          (with-meta
            (cond-> {:endpoint endpoint
                     :timeout-ms timeout
                     :queue-capacity capacity
                     :service-name (or (non-blank (:service-name m)) default-service-name)}
              (map? (:headers m)) (assoc :headers (string-headers (:headers m))))
            (when (seq rejected) {:rejected rejected})))))))

(defn- config-edn-section
  "The raw config.edn [:services :agent :sixth-sense :otel] map, or nil.
   Boundary: reads the operator's config. Never throws."
  []
  (try (let [v ((requiring-resolve 'hive-agent.config/config-edn-value) config-key)]
         (when (map? v) v))
       (catch Throwable _ nil)))

(def ^:dynamic *config-source*
  "The port the RAW :otel section is read through: (fn [] -> map or nil),
   called at install time, never at load. Default reads config.edn; a host
   or a test binds another source. Its answer goes through `read-config`
   exactly once."
  config-edn-section)

(defn config-section
  "The RAW :otel section `*config-source*` answers now, or nil for anything
   that is not a map. Never throws."
  []
  (try (let [v (*config-source*)] (when (map? v) v))
       (catch Throwable _ nil)))

(defn configured
  "`read-config` of the section `*config-source*` answers (default config.edn
   [:services :agent :sixth-sense :otel]), or nil when the section is absent
   or OFF. Never throws."
  []
  (read-config (config-section)))

(m/=> read-config [:=> [:cat :any] [:maybe :map]])

;; =============================================================================
;; L1 — the W3C trace context a host hands a run
;; =============================================================================

(defn- tracestate-members
  "The non-blank members of a tracestate header value, as a vector; nil for
   anything that is not a non-blank string. PURE."
  [tracestate]
  (when (and (string? tracestate) (not (str/blank? tracestate)))
    (vec (remove str/blank? (map str/trim (str/split tracestate #","))))))

(defn parse-traceparent
  "The W3C trace context the `traceparent` header value names, in the step-8
   shape {:version :trace-id :parent-id :flags} — the shape otel/valid-context
   accepts and llm-call-span takes as :parent — with `tracestate` folded in
   as :tracestate, a vector of its members, when non-blank. nil for what
   hive-ttracking.trace.context/parse-traceparent does not admit, and for
   upper-case hex, which that reader forgives and the spec does not. PURE."
  [traceparent tracestate]
  (let [header (when (string? traceparent) (str/trim traceparent))
        {:keys [trace-id span-id flags]} (w3c/parse-traceparent header)]
    (when (and trace-id (= header (str/lower-case header)))
      (let [members (tracestate-members tracestate)]
        (cond-> {:version (subs header 0 2) :trace-id trace-id :parent-id span-id :flags flags}
          (seq members) (assoc :tracestate members))))))

(m/=> parse-traceparent [:=> [:cat :any :any] [:maybe :map]])

(defn traceparent-env
  "The step-8 context this process's environment carries in TRACEPARENT /
   TRACESTATE — hive-mcp.agent.headless/trace-env stamps them on a child ling
   — or nil. Boundary: reads the environment."
  []
  (parse-traceparent (System/getenv "TRACEPARENT") (System/getenv "TRACESTATE")))

(defn outcome->termination
  "The exit termination an outcome ADT variant names, for a run's root span:
   its name without the namespace (:outcome/completed -> :completed), a
   non-keyword as its keyword, nil for nil. PURE."
  [outcome]
  (cond (keyword? outcome) (keyword (name outcome))
        (some? outcome) (keyword (str outcome))))

(m/=> outcome->termination [:=> [:cat :any] [:maybe :keyword]])

;; =============================================================================
;; L1 — the run fold
;; =============================================================================
;;
;; A run is a fold of facts. Every fact is plain data with :fact, :agent-id
;; and :at (epoch nanos), so the fold is pure and a golden is a fact list:
;;
;;   :run-started  {:agent-id :at :name :parent :run-id :model :provider}
;;                 :parent is the step-8 context the run joins, or nil
;;   :turn-started {:turn}
;;   :call         {:record}  a hive-agent.loop.observe/call-record, :at its end
;;   :tool         {:record}  a tool-result-record
;;   :run-ended    {:termination :error/type :killed-by :turns}
;;
;; IDS is the one thing the fold reaches for: (fn [n-bytes] -> lower-hex id),
;; 16 bytes for a trace id and 8 for a span id (otel/id-source).

(declare apply-fact)

(defn- count-anomaly
  "STATE with the anomaly K counted once more under :anomalies. PURE."
  [state k]
  (update-in state [:anomalies k] (fnil inc 0)))

(defn- room?
  "True when STATE may still hold one more span under its :max-spans cap.
   PURE."
  [state]
  (< (:span-count state 0) (:max-spans state default-max-spans)))

(defn- held
  "STATE counting one more held span. PURE."
  [state]
  (update state :span-count (fnil inc 0)))

(defn- turn-known?
  "True when turn T of STATE has opened: it holds a span, or its span was
   dropped at the cap. PURE."
  [state t]
  (or (some? (get-in state [:turns t :span-id]))
      (contains? (:dropped-turns state) t)))

(defn- close-turn
  "STATE with its open turn closed at AT, its end stamped (a turn dropped at
   the cap has nothing to stamp). PURE."
  [state at]
  (if-let [t (:open-turn state)]
    (cond-> (dissoc state :open-turn)
      (get-in state [:turns t :span-id]) (assoc-in [:turns t :end-ns] at))
    state))

(defn- open-turn
  "STATE with turn N open at AT, its span id drawn from IDS; past the span
   cap the turn opens with no span, counted as dropped. PURE."
  [state n at ids]
  (if (room? state)
    (-> state
        (assoc-in [:turns n] {:span-id (ids 8) :start-ns at})
        held
        (assoc :open-turn n))
    (-> state
        (update :dropped-turns (fnil conj #{}) n)
        (count-anomaly :spans-dropped)
        (assoc :open-turn n))))

(defn- with-turn
  "STATE with turn T open (closing any other open turn at AT) when T has not
   opened yet. PURE."
  [state t at ids]
  (if (turn-known? state t)
    state
    (-> state (close-turn at) (open-turn t at ids))))

(defn- turn-started
  "STATE with turn T started at AT. A turn that already opened keeps its
   span, its start and the spans it collected; the repeat is counted under
   :anomalies :repeat-turn-start. PURE."
  [state t at ids]
  (if (turn-known? state t)
    (count-anomaly state :repeat-turn-start)
    (-> state (close-turn at) (open-turn t at ids))))

(defn- add-usage
  "STATE with the call `usage` counted into the run's token totals. PURE."
  [state usage]
  (if (map? usage)
    (update state :usage
            (fn [u]
              (cond-> (or u {})
                (integer? (:input usage))
                (update :input-tokens (fnil + 0) (long (:input usage)))
                (integer? (:output usage))
                (update :output-tokens (fnil + 0) (long (:output usage))))))
    state))

(defn- fill-identity
  "STATE with the run's identity taken from the first record that names it:
   :run-id, and the :model and :provider the run was on. PURE."
  [state record]
  (cond-> state
    (nil? (:run-id state)) (assoc :run-id (:run-id record))
    (nil? (:model state)) (assoc :model (:model-requested record))
    (nil? (:provider state)) (assoc :provider (:provider record))))

(defn- turn-of
  "The turn a record belongs to: its own :turn, else the open one. PURE."
  [state record]
  (or (:turn record) (:open-turn state) 0))

(defn- turn-parent
  "The step-8 parent context a span of turn T of STATE hangs under: the run's
   trace, the turn's span, sampled. PURE."
  [state t]
  {:trace-id (:trace-id state)
   :parent-id (get-in state [:turns t :span-id])
   :flags "01"})

(defn- record-span-id
  "The span id a record already carries for STATE's trace: a tool result
   whose call drew its ids from this run's tracer at start (`tool-context`)
   names its own span, so the execute_tool span and the Tool Flow frame
   share it. nil for any other record, or ids of another trace. PURE."
  [state record]
  (when-let [{:keys [trace-id span-id]} (observe/trace-ids record)]
    (when (= trace-id (:trace-id state)) span-id)))

(defn- hold-span
  "STATE with the span `project` draws from the fact's :record appended under
   turn T, or, past the run's span cap or under a turn whose span was
   dropped, the span counted as dropped. `ctx` is {:ids :project}. The span
   id is the record's own (`record-span-id`) when it names one of this
   trace, else drawn from IDS. PURE."
  [state t {:keys [at record]} {:keys [ids project]}]
  (if (and (room? state) (get-in state [:turns t :span-id]))
    (-> state
        (update-in [:turns t :spans] (fnil conj [])
                   (project record {:parent (turn-parent state t)
                                    :agent-name (:name state)
                                    :trace-id (:trace-id state)
                                    :span-id (or (record-span-id state record) (ids 8))
                                    :end-ns at}))
        held)
    (count-anomaly state :spans-dropped)))

(defn- add-span
  "STATE with the span `project` draws from the fact's :record appended under
   its turn's span, the turn opened from the fact when none had opened yet.
   A span dropped at the cap still counts its usage and identity. PURE."
  [state {:keys [at record] :as fact} ids project]
  (let [t (turn-of state record)]
    (-> state
        (with-turn t at ids)
        (hold-span t fact {:ids ids :project project})
        (add-usage (:usage record))
        (fill-identity record))))

(defn- start-from
  "The :run-started fact a first observation implies when no session-started
   was seen: the observation's own identity. PURE."
  [fact]
  (let [r (:record fact)]
    {:fact :run-started
     :agent-id (:agent-id fact)
     :at (:at fact)
     :run-id (:run-id r)
     :model (:model-requested r)
     :provider (:provider r)}))

(defn- run-started
  "The state a :run-started fact opens. A parent context that clears the
   sampled bit opens a run that draws no id and exports nothing. :max-spans
   (default `default-max-spans`) caps the spans the run holds. PURE."
  [{:keys [agent-id at name parent run-id model provider task max-spans]} ids]
  (let [ctx (otel/valid-context parent)
        cap (if (pos-int? max-spans) max-spans default-max-spans)]
    (if (otel/sampled? ctx)
      {:agent-id agent-id :sampled? true :parent ctx :name name :task task
       :run-id run-id :model model :provider provider
       :trace-id (or (:trace-id ctx) (ids 16))
       :root-span-id (ids 8)
       :start-ns at
       :max-spans cap
       :turns (sorted-map)}
      {:agent-id agent-id :sampled? false :start-ns at :turns (sorted-map)})))

(defn- restart
  "STATE after a :run-started FACT. A run already live (started, not ended)
   keeps its first start: its trace, its root span and what it collected;
   the repeat is counted under :anomalies :repeat-run-start. Otherwise the
   fact opens a fresh run. PURE."
  [state fact ids]
  (if (and (:start-ns state) (not (:ended? state)))
    (count-anomaly state :repeat-run-start)
    (run-started fact ids)))

(defn- end-run
  "STATE with the run ended at :at: its open turn closed and its exit kept
   for the root span. A run that never started stays as it was. PURE."
  [state {:keys [at] :as fact}]
  (if (:start-ns state)
    (-> state
        (close-turn at)
        (assoc :ended? true :end-ns at
               :exit (select-keys fact [:termination :error/type :killed-by :turns])))
    state))

(defn- started-or
  "STATE, started from FACT when no run had opened yet. PURE."
  [state fact ids]
  (if (:start-ns state) state (apply-fact state (start-from fact) ids)))

(defn- observe-fact
  "STATE with a :turn-started, :call or :tool fact folded in. A run not
   sampled folds nothing. PURE."
  [state fact ids]
  (if (false? (:sampled? state))
    state
    (case (:fact fact)
      :turn-started (turn-started state (:turn fact) (:at fact) ids)
      :call (add-span (started-or state fact ids) fact ids otel/llm-call-span)
      :tool (add-span (started-or state fact ids) fact ids otel/tool-result-span))))

(defn tool-context
  "The W3C ids a tool call starting now in the run STATE gets: the run's
   trace id and a fresh span id drawn from IDS, the very ids its execute_tool
   span is exported under (`hold-span` reuses them). nil when STATE is no
   live sampled run (never started, ended, or not sampled), so a call
   outside a traced run carries no ids. PURE but for IDS."
  [state ids]
  (when (and (map? state) (:start-ns state) (not (:ended? state))
             (true? (:sampled? state)) (:trace-id state))
    {:trace-id (:trace-id state) :span-id (ids 8)}))

(defn apply-fact
  "Fold one observed FACT into the run STATE of one agent; the fold of a run
   is (reduce #(apply-fact %1 %2 ids) {} facts). PURE: the only thing it
   reaches for is IDS, the id generator (fn [n-bytes] -> lower-hex id) the
   caller supplies. See the fact vocabulary above this var. A repeated
   :run-started of a live run or :turn-started of an opened turn never
   drops what was collected; it is counted under :anomalies."
  [state fact ids]
  (case (:fact fact)
    :run-started (restart state fact ids)
    :run-ended (end-run state fact)
    (observe-fact state fact ids)))

;; =============================================================================
;; L1 — the exported tree
;; =============================================================================

(defn- compact
  "ATTRS without its nil values: nil is not a GenAI attribute value. PURE."
  [attrs]
  (into {} (remove (comp nil? val)) attrs))

(defn- turn-span
  "The SpanMap of turn N of STATE. `hive.turn` and the operation name are
   the hive vocabulary of a turn span; semconv-genai defines none. PURE."
  [state n {:keys [span-id start-ns end-ns]}]
  {:name (str "turn " n)
   :kind :internal
   :trace-id (:trace-id state)
   :span-id span-id
   :parent-span-id (:root-span-id state)
   :start-ns start-ns
   :end-ns (max start-ns (or end-ns start-ns))
   :status "UNSET"
   :attributes (compact {"gen_ai.operation.name" "turn"
                         "hive.turn" (long n)
                         "gen_ai.agent.id" (some-> (:agent-id state) str)
                         "gen_ai.conversation.id" (some-> (:run-id state) str)})})

(def ^:private anomaly-attributes
  "The hive attribute each counted run anomaly is exported under, on the
   root span, only when it happened."
  {:repeat-run-start "hive.run.repeat_starts"
   :repeat-turn-start "hive.run.repeat_turn_starts"
   :spans-dropped "hive.run.spans_dropped"})

(defn- anomaly-attrs
  "The root-span attributes of STATE's counted :anomalies. PURE."
  [state]
  (into {}
        (keep (fn [[k attr]] (when-let [n (get-in state [:anomalies k])] [attr (long n)])))
        anomaly-attributes))

(defn- root-span
  "The SpanMap of STATE's run: otel/invoke-agent-span over what the run
   observed, placed on the run's own trace (a child of its parent context,
   when it has one), with the run's counted anomalies. PURE."
  [state]
  (let [projected (otel/invoke-agent-span
                   {:agent-id (:agent-id state) :name (:name state)
                    :run-id (:run-id state) :model (:model state)
                    :provider (:provider state)
                    :started-at (:start-ns state) :usage (:usage state)}
                   (assoc (:exit state) :ended-at (:end-ns state)))
        start (:start projected)
        end (max start (or (:end projected) start))]
    (cond-> {:name (:name projected)
             :kind :internal
             :trace-id (:trace-id state)
             :span-id (:root-span-id state)
             :start-ns start
             :end-ns end
             :status (:status projected)
             :attributes (merge (compact (:attributes projected)) (anomaly-attrs state))}
      (:parent state) (assoc :parent-span-id (:parent-id (:parent state))))))

(defn- turn-spans
  "The spans of the turn [N T] of STATE: its turn span, then its own spans,
   in the order they were observed. PURE."
  [state [n t]]
  (into [(turn-span state n t)] (:spans t)))

(defn run-export
  "The OTLP/JSON ExportTraceServiceRequest of one finished run STATE: the
   root invoke_agent span, then every turn span in turn order with the chat
   and execute_tool spans of that turn under it. nil when the run exports
   nothing — not sampled, or never started. A span that fails otel/SpanMap is
   dropped, never exported. PURE."
  ([state] (run-export state default-service-name))
  ([state service-name]
   (when (and (map? state) (:start-ns state) (not (false? (:sampled? state))))
     (let [spans (into [(root-span state)]
                       (mapcat #(turn-spans state %))
                       (sort-by key (:turns state)))]
       (otel/export-request (filterv otel/valid-span? spans)
                            (or service-name default-service-name))))))

(defn run-tree
  "`run-export` of the run FACTS make, folded with IDS — the whole pure
   pipeline in one call. PURE."
  ([facts ids] (run-tree facts ids default-service-name))
  ([facts ids service-name]
   (run-export (reduce #(apply-fact %1 %2 ids) {} facts) service-name)))

;; =============================================================================
;; L2 — the tracer: an event observer AND an observe/ICallObserver
;; =============================================================================

(defn- epoch-ns []
  (let [i (java.time.Instant/now)]
    (+ (* 1000000000 (.getEpochSecond i)) (.getNano i))))

(defn- event-fact
  "The fact an event vector names at NOW, in the ambient context (AMBIENT is
   called for a run start): a :run-started, :turn-started or :run-ended fact,
   or nil for an event the tracer does not read."
  [[event-id payload] now ambient]
  (case event-id
    :loop/session-started
    {:fact :run-started :agent-id (:agent-id payload) :at now
     :parent (ambient) :model (:model payload) :task (:task payload)}

    :loop/turn-started
    {:fact :turn-started :agent-id (:agent-id payload) :at now
     :turn (:turn payload)}

    :loop/session-ended
    {:fact :run-ended :agent-id (:agent-id payload) :at now
     :termination (outcome->termination (:outcome payload))
     :turns (:turns payload)}

    nil))

(defn- fold!
  "The effectful side of the fold: swap FACT into the run of its agent in
   RUNS*, capped at MAX-RUNS. Never throws; a fact that cannot be folded is
   dropped with a warning."
  [runs* max ids fact]
  (try
    (swap! runs*
           (fn [m]
             (if (or (contains? m (:agent-id fact)) (< (count m) max))
               (assoc m (:agent-id fact) (apply-fact (get m (:agent-id fact)) fact ids))
               m)))
    (catch Throwable t
      (log/warn "run span fact dropped" {:fact (:fact fact) :error (.getName (class t))})))
  nil)

(defn- export-run!
  "Take the run of AGENT-ID out of the tracer state; hand its one export
   request to the bounded EXECUTOR, which POSTs it off the caller's thread
   through the EXPORTER; a full queue drops it and counts it. Never throws.
   `ctx` is {:runs* :executor :exporter :service-name}."
  [{:keys [runs* executor exporter service-name]} agent-id]
  (try
    (let [[before _] (swap-vals! runs* dissoc agent-id)]
      (when-let [request (run-export (get before agent-id) service-name)]
        (executor #(try (exporter request)
                        (catch Throwable t
                          (log/warn "OTLP exporter threw" {:error (.getName (class t))}))))))
    (catch Throwable t
      (log/warn "run export dropped" {:error (.getName (class t))})))
  nil)

(defn- tracer-opts
  "The tracer's resolved ports from its OPTS map: id generator, clock, the
   ambient context fn, and the executor fn of a thunk. Pure."
  [{:keys [now-ns ambient-context id-source executor queue-capacity]
    :or {now-ns epoch-ns queue-capacity otel/default-queue-capacity}}]
  {:ids (or id-source (otel/id-source))
   :now now-ns
   :ambient (or ambient-context traceparent-env)
   :executor (or executor (otel/bounded-executor {:capacity queue-capacity}))})

(defn run-tracer
  "The tracer of ling runs: ONE object that is both an event observer for
   hive-agent.events.dispatch/observe! (callable as a fn of an event vector)
   and an observe/ICallObserver (on-llm-call, on-tool-result). It folds each
   fact into the run of its agent and, when the run ends (:loop/session-ended),
   hands the run's one OTLP/JSON request to :exporter through its bounded
   executor. Derefs to its executor's export-status and closes by stopping
   it, so otel/export-status and otel/stop! accept it.

   opts: :exporter (IOtlpExport), :now-ns (clock, epoch nanos),
   :ambient-context (fn -> step-8 context or nil, default traceparent-env),
   :id-source (fn [n-bytes] -> lower-hex id, default otel/id-source),
   :executor (fn of a thunk; default a fresh otel/bounded-executor of
   :queue-capacity requests), :queue-capacity, :service-name, :max-runs.
   nil when :exporter is nil. Also an observe/ITraceSource (`tool-context`)."
  [{:keys [exporter service-name max-runs]
    :or {service-name default-service-name max-runs default-max-runs}
    :as opts}]
  (when exporter
    (let [{:keys [ids now ambient executor]} (tracer-opts opts)
          runs* (atom {})
          emit! (partial fold! runs* max-runs ids)
          export! (partial export-run! {:runs* runs* :executor executor
                                        :exporter exporter :service-name service-name})
          on-event (fn [event-v]
                     (let [[event-id payload] event-v
                           fact (event-fact event-v (now) ambient)]
                       (when fact (emit! fact))
                       (when (and (= :loop/session-ended event-id) (:agent-id payload))
                         (export! (:agent-id payload)))
                       nil))]
      (reify
        clojure.lang.IFn
        (invoke [_ event-v] (on-event event-v))
        observe/ICallObserver
        (on-llm-call [_ record]
          (emit! {:fact :call :agent-id (:agent-id record) :at (now) :record record}))
        (on-tool-result [_ record]
          (emit! {:fact :tool :agent-id (:agent-id record) :at (now) :record record}))
        observe/ITraceSource
        (tool-span-context [_ agent-id]
          (try (tool-context (get @runs* agent-id) ids)
               (catch Throwable _ nil)))
        clojure.lang.IDeref
        (deref [_] (otel/export-status executor))
        java.io.Closeable
        (close [_] (otel/stop! executor))))))

;; =============================================================================
;; L3 — installation from the operator's config
;; =============================================================================

(defonce ^:private installed
  ;; The tracer install-from-config! registered last, kept so a later install
  ;; or an uninstall stops its export worker instead of leaking it.
  (atom nil))

(defn- register!
  "Register the installed tracer as the event observer and the call observer,
   both under ::events. Returns nil."
  []
  (dispatch/observe! ::events @installed)
  (observe/register! ::events @installed)
  nil)

(defn- deregister!
  "Remove the tracer from both registries. Returns nil."
  []
  (dispatch/unobserve! ::events)
  (observe/unregister! ::events)
  nil)

(defn- exporter-for
  "The IOtlpExport of the section CFG: (MAKE cfg), default the HTTP adapter
   over the section's :endpoint, :headers and :timeout-ms."
  [cfg make]
  ((or make (fn [c] (otel/otlp-http-exporter (:endpoint c)
                                              (select-keys c [:headers :timeout-ms]))))
   cfg))

(defn- install!
  "Build the tracer of CFG (nil = none), registering it and stopping the
   previous one. Answers the tracer or nil. Under the lock."
  [cfg opts]
  (let [tracer (when cfg
                 (when-let [exporter (exporter-for cfg (:make-exporter opts))]
                   (run-tracer (merge (dissoc opts :config :make-exporter)
                                      (select-keys cfg [:queue-capacity :service-name])
                                      {:exporter exporter}))))
        previous (first (reset-vals! installed tracer))]
    (if tracer (register!) (deregister!))
    (when previous (otel/stop! previous))
    tracer))

(defn- log-rejected!
  "Warn once per install about each option of CFG that `read-config`
   refused and replaced by its default. Names the key and the default only,
   never the value of a header or the endpoint. Returns nil."
  [cfg]
  (doseq [[k v] (:rejected (meta cfg))]
    (log/warn "otel config option invalid, default used"
              {:key k :value-type (some-> v class .getName) :used (get cfg k)}))
  nil)

(defn install-from-config!
  "Install the run tracer from config.edn [:services :agent :sixth-sense :otel]
   (see the ns docstring). OPT-IN and OFF by default: nothing is installed
   unless that section carries :enabled? true beside a non-blank :endpoint.
   With no such section — the default — anything installed earlier is
   uninstalled (its export worker stopped) and nil is answered.

   The 0-arity, the one a host calls (hive-agent.addon initialize!), reads
   the RAW section through `*config-source*` and projects it with
   `read-config` exactly once.

   opts: :config (the RAW section map; default the one `*config-source*`
   answers, nil = none), :make-exporter (cfg -> IOtlpExport, default
   otel/otlp-http-exporter with the section's :headers and :timeout-ms); the
   rest goes to `run-tracer` (:now-ns, :ambient-context, :id-source,
   :executor). An option outside its bounds is logged and replaced by its
   default; a failure to build the tracer is logged and answered as nil, so
   this never throws into a mount. Concurrent calls are serialized, so the
   installed tracer is the last one installed and is live; the earlier one
   is stopped. Returns the installed tracer or nil."
  ([] (install-from-config! {}))
  ([{:keys [config] :as opts}]
   (let [section (if (contains? opts :config) config (config-section))
         cfg (read-config section)]
     (log-rejected! cfg)
     (locking installed
       (try
         (install! cfg opts)
         (catch Throwable t
           (log/warn "otel tracer not installed" {:error (.getName (class t))})
           (install! nil opts)))))))

(defn uninstall!
  "Remove the run tracer from both registries and end its export worker.
   Spans still queued are counted as dropped. Returns nil."
  []
  (locking installed
    (deregister!)
    (let [previous (first (reset-vals! installed nil))]
      (when previous (otel/stop! previous))))
  nil)
