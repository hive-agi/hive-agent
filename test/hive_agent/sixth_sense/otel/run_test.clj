(ns hive-agent.sixth-sense.otel.run-test
  "Run span tree + opt-in install of the GenAI telemetry
   (hive-agent.sixth-sense.otel.run). The exporter is a stub port — a fn of
   one OTLP/JSON request — and the id source is deterministic, so every
   assertion is over values; no with-redefs, no network outside the stub
   server of the one HTTP adapter test."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.properties :as prop]
            [clojure.data.json :as json]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.loop.observe :as observe]
            [hive-agent.sixth-sense.otel :as otel]
            [hive-agent.sixth-sense.otel.run :as run]
            [hive-test.trifecta :refer [deftrifecta]]
            [taoensso.timbre :as log]))

;; ---------------------------------------------------------------------------
;; Deterministic ids: the k-th id asked for is k in lower hex, padded.
;; ---------------------------------------------------------------------------

(defn- counter-ids
  "An id source answering the k-th id drawn as k in lower hex, padded to
   2*n-bytes digits, never all zero. Deterministic per fresh counter; the
   nth draw is a function of n alone, which is what makes the golden stable."
  []
  (let [n (atom 0)]
    (fn [n-bytes]
      (let [digits (* 2 (int n-bytes))
            hex (format "%x" (swap! n inc))
            pad (apply str (repeat (max 0 (- digits (count hex))) \0))
            id (str pad hex)]
        (if (every? #(= \0 %) id) (str "1" (subs id 1)) id)))))

(def ^:private tid "4bf92f3577b34da6a3ce929d0e0e4736")
(def ^:private pid "00f067aa0ba902b7")
(def ^:private parent {:version "00" :trace-id tid :parent-id pid :flags "01"
                       :tracestate ["vendor=x"]})

(def ^:private call-1
  {:agent-id "ling-1" :run-id "run-7" :turn 1 :attempt 1 :provider :claude
   :model-requested "claude-sonnet" :model-served "claude-sonnet-4"
   :usage {:input 120 :output 30 :cache-read 100 :cache-write 0 :reasoning 5}
   :latency-ms 250 :error? false})

(def ^:private call-2
  {:agent-id "ling-1" :run-id "run-7" :turn 2 :attempt 1 :provider :claude
   :model-requested "claude-sonnet" :model-served "claude-sonnet-4"
   :usage {:input 200 :output 10 :cache-read 0 :cache-write 0 :reasoning 0}
   :latency-ms 100 :error? false})

(def ^:private tool-1
  {:agent-id "ling-1" :run-id "run-7" :turn 1 :call-id "call_1" :tool "bash"
   :command "ls" :args-redacted "{}" :text "secret output" :chars 13})

;; One fixed run: 2 turns, a tool result in turn 1, a call in each turn.
(def ^:private facts
  [{:fact :run-started :agent-id "ling-1" :at 1000000000 :name "researcher"
    :run-id "run-7" :model "claude-sonnet" :provider :anthropic :parent parent}
   {:fact :turn-started :agent-id "ling-1" :at 2000000000 :turn 1}
   {:fact :call :agent-id "ling-1" :at 3000000000 :record call-1}
   {:fact :tool :agent-id "ling-1" :at 3500000000 :record tool-1}
   {:fact :turn-started :agent-id "ling-1" :at 4000000000 :turn 2}
   {:fact :call :agent-id "ling-1" :at 5000000000 :record call-2}
   {:fact :run-ended :agent-id "ling-1" :at 6000000000 :termination :completed}])

(defn- spans-of
  "Every exported span of one OTLP/JSON export request, in order."
  [request]
  (get-in request ["resourceSpans" 0 "scopeSpans" 0 "spans"]))

(defn- attr-of
  "The attribute named `k` of an exported span, decoded from its OTLP value."
  [span k]
  (some (fn [a]
          (when (= k (get a "key"))
            (let [v (get a "value")]
              (cond (contains? v "stringValue") (get v "stringValue")
                    (contains? v "intValue") (parse-long (get v "intValue"))
                    (contains? v "boolValue") (get v "boolValue")
                    :else (get v "doubleValue")))))
        (get span "attributes")))

;; ---------------------------------------------------------------------------
;; The golden: the exported OTLP JSON of the fixed run
;; ---------------------------------------------------------------------------

(defn run-case
  "The exported request of the fixed run, folded with a fresh deterministic
   id source. The subject of the golden, the property and the mutants."
  [_]
  (run/run-tree facts (counter-ids)))

(def ^:private base-export
  "One computed export of the fixed run, kept so a mutant transforms a VALUE
   of the subject instead of calling it (which, under the mutant, would
   recurse)."
  (run-case :one))

(deftrifecta run-tree
  hive-agent.sixth-sense.otel.run-test/run-case
  {:golden-path "test/golden/sixth_sense_otel_run.edn"
   :cases {"fixed" :one}
   :gen (gen/elements [:one])
   :num-tests 5
   :pred (fn [request]
           (let [spans (spans-of request)]
             (and (= 1 (count (get request "resourceSpans")))
                  (= ["invoke_agent researcher" "turn 1" "chat claude-sonnet"
                      "execute_tool bash" "turn 2" "chat claude-sonnet"]
                     (mapv #(get % "name") spans)))))
   :mutations [["roots-each-span"
                (fn [_] (assoc-in base-export
                                  ["resourceSpans" 0 "scopeSpans" 0 "spans" 0]
                                  (dissoc (first (spans-of base-export)) "parentSpanId")))]
               ["drops-the-turns"
                (fn [_] (assoc-in base-export
                                  ["resourceSpans" 0 "scopeSpans" 0 "spans"]
                                  (vec (remove #(= "turn" (attr-of % "gen_ai.operation.name"))
                                               (spans-of base-export)))))]
               ["one-trace-per-span"
                (fn [_] (assoc-in base-export
                                  ["resourceSpans" 0 "scopeSpans" 0 "spans" 1 "traceId"]
                                  (apply str (repeat 32 "c"))))]]
   :assert (fn []
             (let [req (run-case :one)
                   spans (spans-of req)
                   by-id (into {} (map (juxt #(get % "spanId") identity)) spans)]
               (is (= 6 (count spans)))
               (is (= 1 (count (remove #(contains? by-id (get % "parentSpanId")) spans)))
                   "exactly one span hangs outside this run: the root, under the caller's parent")
               (is (= tid (get (first spans) "traceId")) "the run joins the parent trace")
               (is (= pid (get (first spans) "parentSpanId"))
                   "the root hangs under the caller's parent context")
               (is (every? #(= tid (get % "traceId")) spans) "one trace per run")
               (doseq [s (rest spans)]
                 (is (contains? by-id (get s "parentSpanId"))
                     (str (get s "name") " names a real parent")))
               (is (= {"code" 1} (get (first spans) "status")) "a completed run is OK")))})

;; ---------------------------------------------------------------------------
;; Unit: the config section (opt-in, default OFF)
;; ---------------------------------------------------------------------------

(deftest read-config-is-off-unless-opted-in
  (is (nil? (run/read-config nil)))
  (is (nil? (run/read-config {})))
  (is (nil? (run/read-config {:endpoint "http://c/v1/traces"})) "no :enabled? is OFF")
  (is (nil? (run/read-config {:enabled? true})) "no endpoint is OFF")
  (is (nil? (run/read-config {:enabled? true :endpoint "  "})) "blank endpoint is OFF")
  (is (nil? (run/read-config {:enabled? "true" :endpoint "http://c/v1/traces"}))
      "only the boolean :enabled? true opts in")
  (testing "an opted-in section with its defaults filled"
    (is (= {:endpoint "http://c/v1/traces"
            :timeout-ms 5000 :queue-capacity 512 :service-name "hive-agent"}
           (run/read-config {:enabled? true :endpoint " http://c/v1/traces "}))))
  (testing "every option is read, headers kept to string->string"
    (is (= {:endpoint "http://c/v1/traces" :timeout-ms 900
            :queue-capacity 8 :service-name "ling-otel"
            :headers {"Authorization" "Bearer t"}}
           (run/read-config {:enabled? true :endpoint "http://c/v1/traces"
                             :timeout-ms 900 :queue-capacity 8
                             :service-name "ling-otel"
                             :headers {"Authorization" "Bearer t" :drop 1 "k" :v}})))))

(deftest configured-reads-the-config-edn-key
  (binding [run/*config-source* (constantly nil)]
    (is (nil? (run/configured)) "no section is OFF"))
  (binding [run/*config-source* (constantly {:enabled? true :endpoint "http://c/v1/traces"})]
    (is (= {:endpoint "http://c/v1/traces" :timeout-ms 5000 :queue-capacity 512
            :service-name "hive-agent"}
           (run/configured))
        "the RAW section is read once: an :enabled? section is ON"))
  (binding [run/*config-source* (fn [] (throw (ex-info "config unreadable" {})))]
    (is (nil? (run/configured)) "a source that throws is OFF, never a throw"))
  (is (= [:services :agent :sixth-sense :otel] run/config-key)))

;; ---------------------------------------------------------------------------
;; Finding 1+2: the 0-arity install, the production path, reads the RAW
;; section through the *config-source* port bound at call time.
;; ---------------------------------------------------------------------------

(deftest the-0-arity-install-opts-in-from-the-config-source
  (try
    (let [t (binding [run/*config-source*
                      (constantly {:enabled? true
                                   :endpoint "http://127.0.0.1:1/v1/traces"})]
              (run/install-from-config!))]
      (testing "an :enabled? section with an endpoint installs a live tracer"
        (is (some? t) "the 0-arity installs: read-config sees :enabled?")
        (is (:running? (otel/export-status t)))
        (is (some #(identical? t %) (observe/observers))))
      (testing "an OFF section uninstalls through the same 0-arity"
        (is (nil? (binding [run/*config-source* (constantly {:enabled? false
                                                             :endpoint "http://c/v1/traces"})]
                    (run/install-from-config!))))
        (is (not-any? #(identical? t %) (observe/observers)))
        (is (false? (:running? (otel/export-status t))) "its worker is stopped")))
    (finally (run/uninstall!))))

;; ---------------------------------------------------------------------------
;; Finding 3: :queue-capacity is validated, never throws, never OOMs
;; ---------------------------------------------------------------------------

(deftest a-bad-queue-capacity-falls-back-to-the-default
  (doseq [bad [0 -3 (inc Integer/MAX_VALUE) Long/MAX_VALUE (inc run/max-queue-capacity)
               "lots" 1.5 :k]]
    (is (= 512 (:queue-capacity (run/read-config {:enabled? true :endpoint "http://c"
                                                  :queue-capacity bad})))
        (pr-str bad)))
  (is (= run/max-queue-capacity
         (:queue-capacity (run/read-config {:enabled? true :endpoint "http://c"
                                            :queue-capacity run/max-queue-capacity}))))
  (is (= 7 (:queue-capacity (run/read-config {:enabled? true :endpoint "http://c"
                                              :queue-capacity "7"})))))

(deftest a-bad-queue-capacity-is-logged-and-never-throws-out-of-install
  (let [logged (atom [])
        capture {:enabled? true :min-level :warn
                 :fn (fn [data] (swap! logged conj (str (force (:msg_ data)) " "
                                                        (pr-str (:vargs data)))))}]
    (try
      (log/with-merged-config
        {:min-level :warn :appenders {:otel-cap-capture capture}}
        (let [t (binding [run/*config-source*
                          (constantly {:enabled? true :endpoint "http://127.0.0.1:1/v1/traces"
                                       :queue-capacity (inc Integer/MAX_VALUE)})]
                  (run/install-from-config!))]
          (is (some? t) "installed on the default capacity, not thrown")
          (is (= 512 (:capacity (otel/export-status t))))))
      (is (some #(re-find #"queue-capacity" %) @logged) "the invalid value is logged")
      (finally (run/uninstall!)))))

(deftest the-bounded-executor-clamps-its-capacity
  (doseq [[asked held] [[(inc Integer/MAX_VALUE) run/max-queue-capacity]
                        [Long/MAX_VALUE run/max-queue-capacity]
                        [0 1] [-5 1] [9 9]]]
    (let [ex (otel/bounded-executor {:capacity asked})]
      (try (is (= held (:capacity (otel/export-status ex))) (pr-str asked))
           (finally (otel/stop! ex))))))

;; ---------------------------------------------------------------------------
;; Finding 4: a repeated start never drops what a run collected
;; ---------------------------------------------------------------------------

(deftest a-repeat-turn-started-keeps-the-turns-spans
  (let [state (reduce #(run/apply-fact %1 %2 (counter-ids)) {}
                      [{:fact :run-started :agent-id "a" :at 1000 :run-id "r"}
                       {:fact :turn-started :agent-id "a" :at 2000 :turn 1}
                       {:fact :call :agent-id "a" :at 3000 :record call-1}
                       {:fact :turn-started :agent-id "a" :at 3500 :turn 1}
                       {:fact :run-ended :agent-id "a" :at 4000 :termination :completed}])
        spans (spans-of (run/run-export state))]
    (is (= ["invoke_agent" "turn 1" "chat claude-sonnet"] (mapv #(get % "name") spans)))
    (is (= (get (second spans) "spanId") (get (nth spans 2) "parentSpanId"))
        "the turn keeps its span id, so its chat span still hangs under it")
    (is (= "2000" (get (second spans) "startTimeUnixNano")) "the turn keeps its start")
    (is (= 1 (get-in state [:anomalies :repeat-turn-start])))))

(deftest a-second-run-started-keeps-the-live-run
  (let [ids (counter-ids)
        s1 (reduce #(run/apply-fact %1 %2 ids) {}
                   [{:fact :run-started :agent-id "a" :at 1000 :run-id "r" :name "first"}
                    {:fact :turn-started :agent-id "a" :at 2000 :turn 1}
                    {:fact :call :agent-id "a" :at 3000 :record call-1}])
        s2 (run/apply-fact s1 {:fact :run-started :agent-id "a" :at 3500 :run-id "r2"
                               :name "second"} ids)
        spans (spans-of (run/run-export
                         (run/apply-fact s2 {:fact :run-ended :agent-id "a" :at 4000} ids)))]
    (is (= (:trace-id s1) (:trace-id s2)))
    (is (= 1 (get-in s2 [:anomalies :repeat-run-start])))
    (is (= ["invoke_agent first" "turn 1" "chat claude-sonnet"] (mapv #(get % "name") spans)))
    (is (= 1 (attr-of (first spans) "hive.run.repeat_starts")) "the anomaly is exported")))

;; ---------------------------------------------------------------------------
;; Finding 5: a run holds at most :max-spans spans; the rest are counted
;; ---------------------------------------------------------------------------

(deftest a-run-holds-at-most-max-spans
  (let [state (reduce #(run/apply-fact %1 %2 (counter-ids)) {}
                      (concat [{:fact :run-started :agent-id "a" :at 1000 :run-id "r"
                                :max-spans 3}
                               {:fact :turn-started :agent-id "a" :at 2000 :turn 1}]
                              (for [i (range 5)]
                                {:fact :call :agent-id "a" :at (+ 3000 i) :record call-1})
                              [{:fact :run-ended :agent-id "a" :at 9000}]))
        spans (spans-of (run/run-export state))]
    (is (= ["invoke_agent" "turn 1" "chat claude-sonnet" "chat claude-sonnet"]
           (mapv #(get % "name") spans))
        "the turn and two calls fill the cap of 3; the root is never dropped")
    (is (= 3 (get-in state [:anomalies :spans-dropped])))
    (is (= 3 (attr-of (first spans) "hive.run.spans_dropped")))
    (is (= 600 (attr-of (first spans) "gen_ai.usage.input_tokens"))
        "a dropped span's usage still counts")))

(deftest the-default-span-cap-is-bounded
  (is (pos-int? run/default-max-spans))
  (is (<= run/default-max-spans 65536)))

;; ---------------------------------------------------------------------------
;; Unit: the trace context a host hands a run
;; ---------------------------------------------------------------------------

(deftest parse-traceparent-admits-only-a-valid-w3c-header
  (is (= {:version "00" :trace-id tid :parent-id pid :flags "01"}
         (run/parse-traceparent (str "00-" tid "-" pid "-01") nil)))
  (is (= {:version "00" :trace-id tid :parent-id pid :flags "01"
          :tracestate ["vendor=x" "other=y"]}
         (run/parse-traceparent (str "00-" tid "-" pid "-01") "vendor=x, other=y")))
  (is (not (contains? (run/parse-traceparent (str "00-" tid "-" pid "-01") "  ") :tracestate)))
  (doseq [bad [nil 5 "" "garbage" (str "00-" tid "-" pid) (str "00-" tid "-" pid "-01-02")
               (str "ff-" tid "-" pid "-01") (str "00-" (apply str (repeat 32 "0")) "-" pid "-01")
               (str "00-" tid "-" (apply str (repeat 16 "0")) "-01")
               (str "00-" (str/upper-case tid) "-" pid "-01")
               (str "0-" tid "-" pid "-01")]]
    (is (nil? (run/parse-traceparent bad nil)) (pr-str bad))))

(deftest outcome->termination-strips-the-variant-namespace
  (is (= :completed (run/outcome->termination :outcome/completed)))
  (is (= :error (run/outcome->termination :error)))
  (is (nil? (run/outcome->termination nil))))

;; ---------------------------------------------------------------------------
;; Unit: the fold
;; ---------------------------------------------------------------------------

(deftest a-run-roots-its-own-trace-without-a-parent
  (let [state (reduce #(run/apply-fact %1 %2 (counter-ids)) {}
                      (assoc-in (vec facts) [0 :parent] nil))]
    (is (= 32 (count (:trace-id state))))
    (is (some? (run/run-export state)))
    (let [root (first (spans-of (run/run-export state)))]
      (is (= (get root "traceId") (:trace-id state)))
      (is (not (contains? root "parentSpanId"))))))

(deftest a-unsampled-parent-exports-nothing
  (let [unsampled (assoc parent :flags "00")
        state (reduce #(run/apply-fact %1 %2 (counter-ids)) {}
                      (assoc-in (vec facts) [0 :parent] unsampled))]
    (is (false? (:sampled? state)))
    (is (nil? (:trace-id state)) "an unsampled run draws no id")
    (is (nil? (run/run-export state)))))

(deftest a-first-observation-opens-a-run-of-its-own
  (let [state (reduce #(run/apply-fact %1 %2 (counter-ids)) {}
                      [{:fact :call :agent-id "ling-9" :at 3000000000 :record call-1}])]
    (is (= "ling-9" (:agent-id state)))
    (is (= "run-7" (:run-id state)))
    (is (= "claude-sonnet" (:model state)))
    (is (= {:input-tokens 120 :output-tokens 30} (:usage state)))
    (let [spans (spans-of (run/run-export state))]
      (is (= ["invoke_agent" "turn 1" "chat claude-sonnet"] (mapv #(get % "name") spans))))))

(deftest the-exported-span-attributes-are-the-genai-ones
  (let [spans (spans-of (run/run-tree facts (counter-ids)))
        [root turn1 chat1 tool1 turn2 chat2] spans]
    (testing "the root is the invoke_agent span of the run"
      (is (= "invoke_agent researcher" (get root "name")))
      (is (= 1 (get root "kind")) "a hive agent span is INTERNAL")
      (is (= "invoke_agent" (attr-of root "gen_ai.operation.name")))
      (is (= "ling-1" (attr-of root "gen_ai.agent.id")))
      (is (= "run-7" (attr-of root "gen_ai.conversation.id")))
      (is (= "anthropic" (attr-of root "gen_ai.provider.name")))
      (is (= "claude-sonnet" (attr-of root "gen_ai.request.model")))
      (is (= 320 (attr-of root "gen_ai.usage.input_tokens")) "both calls' input tokens")
      (is (= 40 (attr-of root "gen_ai.usage.output_tokens")))
      (is (= "1000000000" (get root "startTimeUnixNano")))
      (is (= "6000000000" (get root "endTimeUnixNano"))))
    (testing "a turn span names its index and hangs under the root"
      (is (= "turn 1" (get turn1 "name")))
      (is (= "turn" (attr-of turn1 "gen_ai.operation.name")))
      (is (= 1 (attr-of turn1 "hive.turn")))
      (is (= (get root "spanId") (get turn1 "parentSpanId")))
      (is (= "2000000000" (get turn1 "startTimeUnixNano")))
      (is (= "4000000000" (get turn1 "endTimeUnixNano")) "closed when turn 2 opened"))
    (testing "the chat span hangs under its turn, CLIENT kind, and its usage"
      (is (= "chat claude-sonnet" (get chat1 "name")))
      (is (= 3 (get chat1 "kind")))
      (is (= (get turn1 "spanId") (get chat1 "parentSpanId")))
      (is (= "2750000000" (get chat1 "startTimeUnixNano")) "end minus latency")
      (is (= 120 (attr-of chat1 "gen_ai.usage.input_tokens")))
      (is (= "claude-sonnet-4" (attr-of chat1 "gen_ai.response.model"))))
    (testing "the execute_tool span hangs under its turn and records no text"
      (is (= "execute_tool bash" (get tool1 "name")))
      (is (= (get turn1 "spanId") (get tool1 "parentSpanId")))
      (is (= "bash" (attr-of tool1 "gen_ai.tool.name")))
      (is (not-any? #(str/includes? (pr-str %) "secret output")
                    (get tool1 "attributes"))))
    (testing "the last spans are turn 2 and its call"
      (is (= "turn 2" (get turn2 "name")))
      (is (= 2 (attr-of turn2 "hive.turn")))
      (is (= (get turn2 "spanId") (get chat2 "parentSpanId"))))))

(deftest an-invalid-span-is-dropped-never-exported
  ;; a negative latency puts the call's start AFTER its end: no SpanMap
  (let [bad (assoc call-1 :latency-ms -5)
        state (reduce #(run/apply-fact %1 %2 (counter-ids)) {}
                      [{:fact :run-started :agent-id "a" :at 1000 :run-id "r"}
                       {:fact :call :agent-id "a" :at 2000 :record bad}])]
    (is (some? (run/run-export state)))
    (is (= ["invoke_agent" "turn 1"]
           (mapv #(get % "name") (spans-of (run/run-export state)))))))

;; ---------------------------------------------------------------------------
;; Property: the span tree shape of generated runs
;; ---------------------------------------------------------------------------

(def ^:private gen-turn-count (gen/choose 1 4))

(defn- run-facts-for
  "A generated run of `n` turns, numbered 1..n, each with a call and a tool
   result; ends completed on an even count and failed on an odd one, so both
   root statuses are generated."
  [n]
  (vec
   (concat
    [{:fact :run-started :agent-id "gen-ling" :at 0 :name "gen"
      :run-id "gen-run" :model "m" :provider :test}]
    (mapcat (fn [t]
              (let [at (* 1000 t)]
                [{:fact :turn-started :agent-id "gen-ling" :at at :turn t}
                 {:fact :call :agent-id "gen-ling" :at (+ at 500)
                  :record (assoc call-1 :turn t :agent-id "gen-ling")}
                 {:fact :tool :agent-id "gen-ling" :at (+ at 600)
                  :record (assoc tool-1 :turn t)}]))
            (range 1 (inc n)))
    [{:fact :run-ended :agent-id "gen-ling" :at (* 1000 (inc n))
      :termination (if (even? n) :completed :error)}])))

(defn span-tree-shape-ok?
  "The shape invariants of one exported run: one root, one trace, every
   parent real, every chat/tool span under a turn span, every turn span
   under the root, ids of their W3C length, end never before start."
  [request turns]
  (let [spans (spans-of request)
        root (first spans)
        by-id (into {} (map (juxt #(get % "spanId") identity)) spans)
        turn-spans (filter #(= "turn" (attr-of % "gen_ai.operation.name")) spans)]
    (and (= 1 (count (get request "resourceSpans")))
         (= 1 (count (remove #(contains? % "parentSpanId") spans)))
         (every? #(= (get root "traceId") (get % "traceId")) spans)
         (every? #(re-matches #"[0-9a-f]{32}" (get % "traceId")) spans)
         (every? #(re-matches #"[0-9a-f]{16}" (get % "spanId")) spans)
         (every? #(or (contains? % "parentSpanId") (identical? % root)) spans)
         (every? #(contains? by-id (get % "parentSpanId")) (rest spans))
         (every? #(<= (parse-long (get % "startTimeUnixNano"))
                      (parse-long (get % "endTimeUnixNano")))
                 spans)
         (every? #(contains? by-id (get % "parentSpanId")) turn-spans)
         (every? #(= (get root "spanId") (get % "parentSpanId")) turn-spans)
         (= turns (count turn-spans))
         (= (inc (* 3 turns)) (count spans))
         (every? #(contains? #{"invoke_agent" "turn" "chat" "execute_tool"}
                             (attr-of % "gen_ai.operation.name"))
                 spans))))

(tc/defspec generated-runs-have-a-well-formed-span-tree 50
  (prop/for-all [n gen-turn-count]
    (span-tree-shape-ok? (run/run-tree (run-facts-for n) (counter-ids)) n)))

;; ---------------------------------------------------------------------------
;; The tracer: bounds, sampling, redaction, the stub exporter port
;; ---------------------------------------------------------------------------

(defn- rec-exporter []
  (let [seen (atom [])]
    [seen (fn [req] (swap! seen conj req) nil)]))

(defn- await-until
  "Poll `pred` every 5 ms for up to `ms`; its last value."
  [ms pred]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (or (pred)
          (if (< (System/currentTimeMillis) deadline)
            (do (Thread/sleep 5) (recur))
            (pred))))))

(deftest the-tracer-exports-once-per-run-through-the-port
  (let [[seen exporter] (rec-exporter)
        t (run/run-tracer {:exporter exporter
                           :id-source (counter-ids)
                           :ambient-context (constantly parent)
                           :executor (fn [thunk] (thunk))})]
    (is (nil? (t [:loop/session-started {:agent-id "ling-1" :model "m"
                                         :task "t"}])))
    (is (nil? (t [:loop/turn-started {:agent-id "ling-1" :turn 1}])))
    (is (nil? (observe/on-llm-call t (assoc call-1 :agent-id "ling-1"))))
    (is (empty? @seen) "nothing leaves before the run ends")
    (is (nil? (t [:loop/session-ended {:agent-id "ling-1" :outcome :outcome/completed}])))
    (is (= 1 (count @seen)))
    (let [spans (spans-of (first @seen))]
      (is (= ["invoke_agent" "turn 1" "chat claude-sonnet"] (mapv #(get % "name") spans)))
      (is (= tid (get (first spans) "traceId"))))
    (is (nil? (t [:loop/session-ended {:agent-id "ling-1" :outcome :outcome/completed}])))
    (is (= 1 (count @seen)) "an ended run exports once; a repeat is a no-op")))

(deftest an-exporter-that-throws-cannot-fail-the-loop
  (let [t (run/run-tracer {:exporter (fn [_] (throw (ex-info "collector down" {})))
                           :id-source (counter-ids)
                           :ambient-context (constantly nil)
                           :executor (fn [thunk] (thunk))})]
    (is (nil? (t [:loop/session-started {:agent-id "a"}])))
    (is (nil? (t [:loop/session-ended {:agent-id "a" :outcome :outcome/completed}])))))

(deftest a-unsampled-run-exports-nothing-through-the-tracer
  (let [[seen exporter] (rec-exporter)
        t (run/run-tracer {:exporter exporter :id-source (counter-ids)
                           :ambient-context (constantly (assoc parent :flags "00"))
                           :executor (fn [thunk] (thunk))})]
    (t [:loop/session-started {:agent-id "ling-1"}])
    (observe/on-llm-call t call-1)
    (t [:loop/session-ended {:agent-id "ling-1" :outcome :outcome/completed}])
    (is (empty? @seen))))

(deftest a-full-queue-drops-a-run-export-and-counts-it
  (let [entered (java.util.concurrent.CountDownLatch. 1)
        release (java.util.concurrent.CountDownLatch. 1)
        t (run/run-tracer
           {:exporter (fn [_]
                        (.countDown entered)
                        (.await release 10 java.util.concurrent.TimeUnit/SECONDS))
            :id-source (counter-ids)
            :ambient-context (constantly nil)
            :queue-capacity 1})]
    (try
      (let [ends (fn [id]
                   (t [:loop/session-started {:agent-id id}])
                   (t [:loop/session-ended {:agent-id id
                                            :outcome :outcome/completed}]))]
        (ends "l1")
        (is (.await entered 5 java.util.concurrent.TimeUnit/SECONDS))
        (let [result (deref (future (doseq [i (range 10)] (ends (str "l" i)))) 30000 ::blocked)]
          (is (not= ::blocked result) "the loop thread never waits on a hung collector"))
        (is (= {:queued 1 :dropped 9 :running? true}
               (select-keys (otel/export-status t) [:queued :dropped :running?]))
            "1 in flight, 1 queued, 9 dropped and counted (11 runs)")
        (is (= 1 (:capacity (otel/export-status t)))))
      (finally (.countDown release) (otel/stop! t)))))

(deftest install-is-off-by-default-and-opts-in-from-the-section
  (try
    (testing "no section (the default) installs nothing"
      (is (nil? (run/install-from-config! {:config nil})))
      (is (not-any? #(identical? @#'run/installed %) (observe/observers))))
    (testing "a disabled section installs nothing"
      (is (nil? (run/install-from-config! {:config {:enabled? false
                                                    :endpoint "http://c/v1/traces"}}))))
    (testing "an enabled section installs one live tracer on both registries"
      (let [[seen exporter] (rec-exporter)
            t (run/install-from-config!
               {:config {:enabled? true :endpoint "http://c/v1/traces"
                         :queue-capacity 4}
                :make-exporter (fn [_] exporter)
                :ambient-context (constantly nil)})]
        (is (some? t))
        (is (:running? (otel/export-status t)) "the default bounded executor runs")
        (is (= 4 (:capacity (otel/export-status t))) "the section's :queue-capacity bounds it")
        (is (some #(identical? t %) (observe/observers)))
        (dispatch/emit! [:loop/session-started
                         {:agent-id "ling-install" :model "m" :task "t"}])
        (observe/notify-llm-call! (assoc call-1 :agent-id "ling-install"))
        (dispatch/emit! [:loop/session-ended
                         {:agent-id "ling-install" :outcome :outcome/completed}])
        (is (await-until 5000 #(= 1 (count @seen)))
            "an event and a call both reach the installed tracer")
        (is (= ["invoke_agent" "turn 1" "chat claude-sonnet"]
               (mapv #(get % "name") (spans-of (first @seen)))))
        (testing "a second install replaces and stops the first"
          (let [t2 (run/install-from-config!
                    {:config {:enabled? true :endpoint "http://c/v1/traces"}
                     :make-exporter (fn [_] exporter)})]
            (is (not (identical? t t2)))
            (is (false? (:running? (otel/export-status t))) "the replaced tracer is stopped")
            (is (:running? (otel/export-status t2)))))
        (testing "uninstall! removes it and stops the worker"
          (is (nil? (run/uninstall!)))
          (is (not-any? #(identical? @#'run/installed %) (observe/observers)))
          (is (nil? (run/uninstall!)) "uninstall! twice is harmless"))))
    (finally (run/uninstall!))))

(deftest an-enabled-section-builds-the-http-adapter-by-default
  (let [t (run/install-from-config!
           {:config {:enabled? true :endpoint "http://127.0.0.1:1/v1/traces"
                     :headers {"Authorization" "Bearer s3cr3t"} :timeout-ms 200}
            :ambient-context (constantly nil)})]
    (try
      (is (some? t) "the default :make-exporter builds the OTLP/HTTP adapter")
      (is (:running? (otel/export-status t)))
      (dispatch/emit! [:loop/session-started {:agent-id "ling-http"}])
      (dispatch/emit! [:loop/session-ended {:agent-id "ling-http"
                                            :outcome :outcome/completed}])
      (is (true? (:running? (select-keys (otel/export-status t) [:running?]))))
      (finally (run/uninstall!)))))

;; ---------------------------------------------------------------------------
;; The HTTP adapter: headers are sent, never logged
;; ---------------------------------------------------------------------------

(deftest otlp-http-adapter-sends-configured-headers-and-never-logs-them
  (let [bodies (atom [])
        server (com.sun.net.httpserver.HttpServer/create
                (java.net.InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext server "/v1/traces"
                    (reify com.sun.net.httpserver.HttpHandler
                      (handle [_ ex]
                        (swap! bodies conj
                               {:auth (.getFirst (.getRequestHeaders ex) "Authorization")
                                :type (.getFirst (.getRequestHeaders ex) "Content-Type")
                                :body (slurp (.getRequestBody ex))})
                        (.sendResponseHeaders ex 200 -1)
                        (.close ex))))
    (.start server)
    (try
      (let [url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/v1/traces")]
        ((otel/otlp-http-exporter url {:headers {"Authorization" "Bearer s3cr3t"}})
         {"resourceSpans" []}))
      (is (= 1 (count @bodies)))
      (is (= "Bearer s3cr3t" (:auth (first @bodies))))
      (is (= "application/json" (:type (first @bodies))))
      (is (= {"resourceSpans" []} (json/read-str (:body (first @bodies)))))
      (finally (.stop server 0)))))

(deftest http-adapter-logs-neither-endpoint-nor-header
  (let [url "http://user:s3cr3t@collector:4318/v1/traces?token=t0k3n"
        logged (atom [])
        capture {:enabled? true :min-level :warn
                 :fn (fn [data]
                       (let [line (str (force (:msg_ data)) " " (pr-str (:vargs data)))]
                         (when (re-find #"OTLP export" line)
                           (swap! logged conj line))))}]
    (log/with-merged-config
      {:min-level :warn :appenders {:otel-run-test-capture capture}}
      ((otel/otlp-http-exporter url {:headers {"Authorization" "Bearer s3cr3t-auth"}
                                     :post-fn (fn [_ _] {:status 503})})
       {"resourceSpans" []}))
    (is (= 1 (count @logged)))
    (is (some #(re-find #"503" %) @logged))
    (doseq [line @logged]
      (is (not (re-find #"s3cr3t|t0k3n|collector|s3cr3t-auth" line)) line))))
