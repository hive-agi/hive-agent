(ns hive-agent.sixth-sense.otel.toolflow-join-test
  "One agentic tool call is traceable across two surfaces: its tool observation (what Tool Flow,
   hive-carto-flow's :trace view, records) and its OTel execute_tool span
   carry the same W3C trace id and span id, minted ONCE when the call starts
   (hive-agent.tools.observation/start-call), and the span lasts as long as
   the call ran.

   The end-to-end tests drive the production path: the tracer installed
   by run/install-from-config! (what hive-agent.addon initialize! calls), the
   real kernel (bb-ling/run-bb-ling) over bb-provider/provider->llm-fn, and a
   tool executor over bridge/execute-tool-calls (what
   bb-agentic/make-tool-executor builds). Ports, not with-redefs: a stub
   exporter, a synchronous executor, a stub eval target and the
   ToolContext :emit-observation sink."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.registry.commands :as addon-commands]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.observe :as observe]
            [hive-agent.sixth-sense.otel :as otel]
            [hive-agent.sixth-sense.otel.run :as run]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.eval-target :as et]
            [hive-agent.tools.observation :as observation]
            [hive-agent.tools.test-catalog :as stub]
            [hive-dsl.result :as r]
            [hive-ttracking.trace.context :as w3c]))

;; ---------------------------------------------------------------------------
;; Fixtures
;; ---------------------------------------------------------------------------

(def ^:private tool-ms
  "How long the stub tool runs, so the execute_tool span has a duration."
  25)

(defrecord SlowTarget [ms]
  et/IEvalTarget
  (target-kind [_] :project-nrepl)
  (location [_ ctx] (str "stub:" (:cwd ctx)))
  (eval! [_ _ _] (Thread/sleep (long ms)) (r/ok "=> 3")))

(defn- executor
  "The tool executor bb-agentic/make-tool-executor builds, over the real
   bridge, observations going to SINK."
  [agent-id sink]
  (fn [tool-calls]
    (vec (bridge/execute-tool-calls
          (assoc (bridge/make-context {:cwd "/work/proj" :agent-id agent-id
                                       :eval-target (->SlowTarget tool-ms)})
                 :grant-refusal nil
                 :emit-observation #(swap! sink conj %))
          tool-calls))))

(defn- scripted-provider
  "One call of TOOL (clojure_eval) with ARGUMENTS, then a final answer."
  [& [tool arguments]]
  (let [script (atom [{:model "m" :usage {:prompt_tokens 3 :completion_tokens 1}
                       :tool_calls [{:id "call_1" :type "function"
                                     :function {:name (or tool "clojure_eval")
                                                :arguments (or arguments "{\"code\":\"(+ 1 2)\"}")}}]}
                      {:model "m" :usage {:prompt_tokens 4 :completion_tokens 1}
                       :content "done"}])]
    (reify proto/ILLMProvider
      (chat-completion [_ _] (let [[h & t] @script] (reset! script (vec t)) h))
      (chat-completion-stream [_ _] nil))))

(defn- run-one-tool-call!
  "Run a ling with one tool call through the real kernel. Answers the
   observations the bridge emitted and the history-bound tool result records."
  [agent-id]
  (let [sink (atom [])
        records (atom [])
        recorder (reify observe/ICallObserver
                   (on-llm-call [_ _] nil)
                   (on-tool-result [_ rec] (swap! records conj rec)))]
    (observe/register! ::records recorder)
    (try
      (let [llm (bb-provider/provider->llm-fn
                 (scripted-provider) {:model "m" :provider :test}
                 (executor agent-id sink)
                 {:agent-id agent-id :run-id (str agent-id "-run")})
            outcome (bb-ling/run-bb-ling {:task "go" :llm-fn llm})]
        {:outcome outcome :observations @sink :records @records})
      (finally (observe/unregister! ::records)))))

(defn- spans-of [request]
  (get-in request ["resourceSpans" 0 "scopeSpans" 0 "spans"]))

(defn- tool-span [request]
  (first (filter #(= "execute_tool clojure_eval" (get % "name")) (spans-of request))))

(defn- install!
  "Install the tracer the way the addon does (enabled section), exporting
   synchronously into SEEN."
  [seen]
  (run/install-from-config!
   {:config {:enabled? true :endpoint "http://collector/v1/traces"}
    :make-exporter (fn [_] (fn [req] (swap! seen conj req) nil))
    :executor (fn [thunk] (thunk))
    :ambient-context (constantly nil)}))

;; ---------------------------------------------------------------------------
;; End to end: one run, one tool call
;; ---------------------------------------------------------------------------

(deftest one-tool-call-is-one-id-on-both-surfaces
  (let [seen (atom [])
        agent-id "ling-join"]
    (try
      (let [tracer (install! seen)
            _ (is (some? tracer))
            _ (tracer [:loop/session-started {:agent-id agent-id :model "m" :task "go"}])
            {:keys [outcome observations records]} (run-one-tool-call! agent-id)
            _ (tracer [:loop/session-ended {:agent-id agent-id :outcome :outcome/completed}])
            [obs & more-obs] observations
            [rec] records
            span (tool-span (first @seen))]
        (is (= :outcome/completed (:adt/variant outcome)))
        (is (nil? more-obs) "one call, one observation")
        (is (= 1 (count @seen)) "the run exported once")
        (testing "the observation (Tool Flow) carries W3C ids"
          (is (re-matches #"[0-9a-f]{32}" (str (:trace-id obs))))
          (is (re-matches #"[0-9a-f]{16}" (str (:span-id obs)))))
        (testing "the history-bound record (OTel) carries the SAME ids and the start"
          (is (= (select-keys obs [:trace-id :span-id :started-at])
                 (select-keys rec [:trace-id :span-id :started-at]))))
        (testing "the exported execute_tool span is that call"
          (is (some? span))
          (is (= (:span-id obs) (get span "spanId")))
          (is (= (:trace-id obs) (get span "traceId")))
          (is (every? #(= (:trace-id obs) (get % "traceId")) (spans-of (first @seen)))
              "the call's trace is the run's one trace"))
        (testing "the execute_tool span has a real duration"
          (let [start (parse-long (get span "startTimeUnixNano"))
                end (parse-long (get span "endTimeUnixNano"))]
            (is (< start end))
            (is (>= (- end start) (* tool-ms 1000000)) "at least as long as the tool ran")
            (is (= (* 1000000 (:started-at obs)) start)))))
      (finally (run/uninstall!)))))

(deftest what-a-command-records-hangs-under-its-call
  (let [seen (atom [])
        handed (atom nil)
        agent-id "ling-tree"
        ctx (assoc (bridge/make-context {:cwd "/work/proj" :agent-id agent-id})
                   :grant-refusal nil
                   :emit-observation nil
                   :resolve-executor (constantly (fn [_ args] (reset! handed args) {:success true :result "=> 3"})))]
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (addon-commands/contribute! "code" ::repl {"repl" {:handler identity :params {"traceparent" {:type "string"}}}})
    (try
      (let [tracer (install! seen)]
        (tracer [:loop/session-started {:agent-id agent-id :model "m" :task "go"}])
        (bb-ling/run-bb-ling
         {:task "go"
          :llm-fn (bb-provider/provider->llm-fn
                   (scripted-provider "code" "{\"command\":\"repl eval\",\"code\":\"(+ 1 2)\"}")
                   {:model "m" :provider :test}
                   #(vec (bridge/execute-tool-calls ctx %))
                   {:agent-id agent-id :run-id "ling-tree-run"})})
        (tracer [:loop/session-ended {:agent-id agent-id :outcome :outcome/completed}])
        (let [by-id (into {} (map (juxt #(get % "spanId") identity)) (spans-of (first @seen)))
              {:keys [trace-id span-id]} (w3c/parse-traceparent (:traceparent @handed))
              path (take-while some? (iterate #(by-id (get % "parentSpanId")) (by-id span-id)))]
          (is (= ["execute_tool" "turn" "invoke_agent"]
                 (map #(first (str/split (get % "name") #" ")) path))
              "tool call, turn, run")
          (is (every? #(= trace-id (get % "traceId")) path))))
      (finally
        (run/uninstall!)
        (addon-commands/retract! "code" ::repl)
        (catalog/uninstall-source!)))))

(deftest with-otel-off-the-call-carries-no-ids-and-nothing-breaks
  (run/uninstall!)
  (let [{:keys [outcome observations records]} (run-one-tool-call! "ling-off")
        [obs] observations
        [rec] records]
    (is (= :outcome/completed (:adt/variant outcome)))
    (is (= 1 (count observations)))
    (is (= 1 (count records)))
    (is (not-any? #(contains? obs %) [:trace-id :span-id]) "absent, never nil")
    (is (not-any? #(contains? rec %) [:trace-id :span-id]))
    (is (integer? (:started-at rec)) "the start is still carried")
    (is (= (:started-at obs) (:started-at rec)))))

;; ---------------------------------------------------------------------------
;; End to end: one batch, every way a call can end
;; ---------------------------------------------------------------------------

(defrecord ScriptedTarget [entered release]
  et/IEvalTarget
  (target-kind [_] :project-nrepl)
  (location [_ ctx] (str "stub:" (:cwd ctx)))
  (eval! [_ _ code]
    (case code
      "fast" (r/ok "=> fast")
      "slow" (r/ok "=> slow")
      "ex" (throw (ex-info "tool blew up" {:code code}))
      "error" (throw (AssertionError. "tool asserted"))
      "held" (do (deliver entered true) @release (r/ok "=> released")))))

(def ^:private batch-calls
  (array-map "c-fast" "fast", "c-slow" "slow", "c-ex" "ex"
             "c-error" "error", "c-timeout" "held"))

(def ^:private durations
  {"fast" 10, "slow" 300, "ex" 23, "error" 31, "held" 1000})

(defn- script-batch [entered f]
  ;; Keep the real observation/stamping code; supply per-call epoch instants.
  ;; Expire only the held call, after it actually enters the eval target.
  (let [start-call observation/start-call
        end-call observation/end-call
        deadline-var (ns-resolve 'hive-agent.tools.bridge 'call-deadline-ns)
        await-var (ns-resolve 'hive-agent.tools.bridge 'await-call)
        await-call @await-var
        await-script (fn [call]
                       (let [held? (= "c-timeout" (get-in call [:tc :id]))]
                         (when held? @entered)
                         (with-redefs-fn {deadline-var (constantly (if held? 0 Long/MAX_VALUE))}
                           #(await-call call))))]
    (with-redefs-fn
      {await-var await-script
       #'observation/start-call (fn [ctx tool args]
                                 (let [call (start-call ctx tool args)]
                                   (if (contains? durations (:code args))
                                     (assoc call :started-at 1000) call)))
       #'observation/end-call (fn [call]
                               (if-let [ms (get durations (get-in call [:input :code]))]
                                 (end-call (assoc call :at (or (:at call) (+ 1000 ms))))
                                 (end-call call)))}
      f)))

(defn- batch-provider
  "One response with every call of `batch-calls`, then a final answer."
  []
  (let [script (atom [{:model "m" :usage {:prompt_tokens 3 :completion_tokens 1}
                       :tool_calls (vec (for [[id code] batch-calls]
                                          {:id id :type "function"
                                           :function {:name "clojure_eval"
                                                      :arguments (str "{\"code\":\"" code "\"}")}}))}
                      {:model "m" :usage {:prompt_tokens 4 :completion_tokens 1}
                       :content "done"}])]
    (reify proto/ILLMProvider
      (chat-completion [_ _] (let [[h & t] @script] (reset! script (vec t)) h))
      (chat-completion-stream [_ _] nil))))

(defn- run-batch!
  "Run the scripted batch through the real kernel and bridge. The timed-out
   worker can report after the bridge returns; join its observation too."
  [agent-id]
  (let [sink (atom [])
        records (atom [])
        entered (promise)
        release (promise)
        observed (promise)
        recorder (reify observe/ICallObserver
                   (on-llm-call [_ _] nil)
                   (on-tool-result [_ rec] (swap! records conj rec)))
        exec (fn [tool-calls]
               (vec (bridge/execute-tool-calls
                     (assoc (bridge/make-context {:cwd "/work/proj" :agent-id agent-id
                                                  :eval-target (->ScriptedTarget entered release)})
                            :grant-refusal nil
                            :emit-observation (fn [o]
                                                (swap! sink conj o)
                                                (when (= "held" (get-in o [:input :code]))
                                                  (deliver observed true))))
                     tool-calls)))]
    (observe/register! ::records recorder)
    (try
      (script-batch entered
        (fn []
          (let [llm (bb-provider/provider->llm-fn
                     (batch-provider) {:model "m" :provider :test}
                     exec {:agent-id agent-id :run-id (str agent-id "-run") :llm-deadline-ms 0})
                outcome (bb-ling/run-bb-ling {:task "go" :llm-fn llm})]
            @observed
            {:outcome outcome :observations @sink :records @records})))
      (finally
        (deliver release true)
        (observe/unregister! ::records)))))

(defn- span-ms [span]
  (quot (- (parse-long (get span "endTimeUnixNano"))
           (parse-long (get span "startTimeUnixNano")))
        1000000))

(deftest every-call-of-a-batch-is-one-id-and-its-own-time-on-both-surfaces
  (let [seen (atom [])
        agent-id "ling-batch"]
    (try
      (let [tracer (install! seen)
            _ (tracer [:loop/session-started {:agent-id agent-id :model "m" :task "go"}])
            {:keys [outcome observations records]} (run-batch! agent-id)
            _ (tracer [:loop/session-ended {:agent-id agent-id :outcome :outcome/completed}])
            code->id (into {} (map (fn [[id code]] [code id])) batch-calls)
            obs-by-id (into {} (map (fn [o] [(code->id (get-in o [:input :code])) o])) observations)
            rec-by-id (into {} (map (juxt :call-id identity)) records)
            spans (filter #(= "execute_tool clojure_eval" (get % "name")) (spans-of (first @seen)))
            span-by-id (into {} (map (juxt #(get % "spanId") identity)) spans)
            span-of (fn [call-id] (span-by-id (:span-id (rec-by-id call-id))))]
        (is (= :outcome/completed (:adt/variant outcome)))
        (is (= (set (keys batch-calls)) (set (keys obs-by-id))) "one observation per call")
        (is (= (set (keys batch-calls)) (set (keys rec-by-id))) "one record per call")
        (is (= (count batch-calls) (count spans)) "one execute_tool span per call")
        (testing "span ids are distinct, one per call"
          (is (= (count batch-calls) (count (set (map #(get % "spanId") spans)))))
          (is (= (count batch-calls) (count (set (keep :span-id (vals obs-by-id)))))))
        (doseq [[id _] batch-calls
                :let [obs (obs-by-id id) rec (rec-by-id id)]]
          (testing (str id ": the observation, the record and the span are one call")
            (is (re-matches #"[0-9a-f]{16}" (str (:span-id obs))) "the observation carries ids")
            (is (= (select-keys obs [:trace-id :span-id :started-at])
                   (select-keys rec [:trace-id :span-id :started-at])))
            (is (contains? span-by-id (:span-id obs)) "its span id was exported")
            (is (= (:trace-id obs) (get (span-of id) "traceId")))
            (is (= (* 1000000 (:started-at obs))
                   (parse-long (get (span-of id) "startTimeUnixNano")))
                "the span starts when the call started")))
        (testing "a call that completes ends at ONE instant on every surface"
          (doseq [id ["c-fast" "c-slow" "c-ex" "c-error"]
                  :let [obs (obs-by-id id) rec (rec-by-id id)]]
            (is (= (:at obs) (:ended-at rec))
                (str id ": the record ends when the observation does"))
            (is (= (* 1000000 (:at obs))
                   (parse-long (get (span-of id) "endTimeUnixNano")))
                (str id ": the span ends at the observation's :at"))))
        (testing "each span lasts as long as its own call, not the batch"
          (doseq [[id code] batch-calls]
            (is (= (durations code) (span-ms (span-of id))) id))))
      (finally (run/uninstall!)))))

;; ---------------------------------------------------------------------------
;; Minting ids on the tool thread: no file read, no lock, unique
;; ---------------------------------------------------------------------------

(def ^:private thread-io
  "This thread's I/O counters (Linux procfs); absent elsewhere."
  (java.io.File. "/proc/thread-self/io"))

(defn- rchar
  "Bytes the CALLING thread has read so far (rchar of /proc/thread-self/io),
   or nil when the file is absent."
  []
  (when (.exists ^java.io.File thread-io)
    (with-open [r (java.io.BufferedReader. (java.io.FileReader. ^java.io.File thread-io))]
      (some #(some-> (re-find #"^rchar: (\d+)" %) second parse-long) (line-seq r)))))

(defn- with-live-run
  "Call (f ctx) with the addon-installed tracer running a sampled run for
   the agent of ctx, so start-call mints ids through the default id source."
  [f]
  (let [agent-id "ling-ids"
        tracer (install! (atom []))]
    (try
      (tracer [:loop/session-started {:agent-id agent-id :model "m" :task "go"}])
      (f {:agent-id agent-id})
      (finally
        (tracer [:loop/session-ended {:agent-id agent-id :outcome :outcome/completed}])
        (run/uninstall!)))))

(deftest minting-a-calls-ids-reads-no-file-on-the-tool-thread
  ;; Kills: putting SecureRandom back as the default id source (NativePRNG
  ;; reads /dev/urandom per byte under a global lock: ~32 B per call, so
  ;; ~320 KB over this loop).
  (if-not (.exists ^java.io.File thread-io)
    (println "SKIP minting-a-calls-ids-reads-no-file-on-the-tool-thread:"
             (str thread-io) "is absent (not Linux procfs)")
    (with-live-run
      (fn [ctx]
        (is (contains? (observation/start-call ctx "bash" {}) :span-id)
            "the run is live: start-call mints ids")
        (dotimes [_ 1000] (observation/start-call ctx "bash" {}))
        (let [b0 (rchar) b1 (rchar)
              r0 (rchar)
              _ (dotimes [_ 10000] (observation/start-call ctx "bash" {}))
              r1 (rchar)
              ;; the counter file's own read (b1 - b0) is in r1 - r0; it can
              ;; grow by a few digits while the loop runs, nothing more
              net (- r1 r0 (- b1 b0))]
          (is (<= net 16) (str "10k start-calls read " net " bytes on the tool thread")))))))

(deftest minted-ids-are-w3c-and-unique-across-threads
  (with-live-run
    (fn [ctx]
      (let [ids (->> (range 16)
                     (mapv (fn [_] (future (vec (repeatedly 5000 #(observation/start-call ctx "bash" {}))))))
                     (mapcat deref))
            span-ids (map :span-id ids)]
        (is (= 80000 (count ids)))
        (is (= 80000 (count (filter #(re-matches #"[0-9a-f]{16}" (str %)) span-ids)))
            "16 lower-hex")
        (is (zero? (count (filter #{"0000000000000000"} span-ids))) "never all zero")
        (is (= 80000 (count (filter #(re-matches #"[0-9a-f]{32}" (str %)) (map :trace-id ids))))
            "32 lower-hex")
        (is (= 80000 (count (set span-ids))) "16 threads x 5k: every span id distinct")))))

;; ---------------------------------------------------------------------------
;; The pieces
;; ---------------------------------------------------------------------------

(def ^:private tid "4bf92f3577b34da6a3ce929d0e0e4736")
(def ^:private sid "00f067aa0ba902b7")

(deftest trace-ids-admits-only-w3c-ids-both-or-neither
  (is (= {:trace-id tid :span-id sid} (observe/trace-ids {:trace-id tid :span-id sid :x 1})))
  (doseq [bad [nil "x" {} {:trace-id tid} {:span-id sid}
               {:trace-id (str/upper-case tid) :span-id sid}
               {:trace-id tid :span-id (apply str (repeat 16 \0))}
               {:trace-id (apply str (repeat 32 \0)) :span-id sid}
               {:trace-id (str tid "0") :span-id sid}
               {:trace-id tid :span-id 12345}]]
    (is (nil? (observe/trace-ids bad)) (pr-str bad))))

(deftest start-call-mints-once-and-stamp-result-carries-it
  (let [draws (atom 0)
        ctx {:agent-id "a" :trace-context (fn [_] (swap! draws inc) {:trace-id tid :span-id sid})}
        call (observation/start-call ctx "bash" {:command "ls"})
        res (observation/stamp-result {:role "tool" :tool_call_id "c1" :content "ok"} call)
        rec (observe/tool-result-record {:agent-id "a" :run-id "r" :turn 1}
                                        {:id "c1" :function {:name "bash" :arguments "{}"}}
                                        res)]
    (is (= 1 @draws) "one draw per call")
    (is (= {:trace-id tid :span-id sid} (select-keys call [:trace-id :span-id])))
    (is (integer? (:started-at call)))
    (is (= (select-keys call [:trace-id :span-id :started-at])
           (select-keys rec [:trace-id :span-id :started-at])))
    (testing "a malformed or throwing source leaves the ids absent"
      (doseq [f [(fn [_] {:trace-id "nope" :span-id sid})
                 (fn [_] (throw (ex-info "down" {})))
                 nil]]
        (let [c (observation/start-call {:agent-id "a" :trace-context f} "bash" {})]
          (is (not-any? #(contains? c %) [:trace-id :span-id])))))))

(deftest tool-context-only-for-a-live-sampled-run
  (let [ids (fn [n] (if (= 16 n) tid sid))
        live {:start-ns 1 :sampled? true :trace-id tid}]
    (is (= {:trace-id tid :span-id sid} (run/tool-context live ids)))
    (is (nil? (run/tool-context nil ids)))
    (is (nil? (run/tool-context (assoc live :ended? true) ids)))
    (is (nil? (run/tool-context (assoc live :sampled? false) ids)))))

(deftest the-fold-reuses-the-records-span-id-of-its-own-trace-only
  (let [n (atom 0)
        ids (fn [b] (let [k (swap! n inc)] (format (str "%0" (* 2 b) "x") k)))
        state (run/apply-fact {} {:fact :run-started :agent-id "a" :at 1000 :run-id "r"} ids)
        own (run/tool-context state ids)
        fold (fn [extra]
               (-> state
                   (run/apply-fact {:fact :tool :agent-id "a" :at 5000000
                                    :record (merge {:agent-id "a" :run-id "r" :turn 1
                                                    :tool "bash" :call-id "c1" :started-at 2}
                                                   extra)}
                                   ids)
                   (run/apply-fact {:fact :run-ended :agent-id "a" :at 6000000} ids)
                   run/run-export
                   spans-of
                   last))]
    (is (= (:span-id own) (get (fold own) "spanId")))
    (is (not= sid (get (fold {:trace-id tid :span-id sid}) "spanId"))
        "ids of another trace are not this run's span")
    (is (= "2000000" (get (fold own) "startTimeUnixNano")) ":started-at (ms) is the start")))

(deftest tool-result-span-starts-at-the-call-start
  (let [opts {:trace-id tid :span-id sid :end-ns 5000000000}
        rec {:tool "bash" :agent-id "a"}]
    (is (= 4000000000 (:start-ns (otel/tool-result-span (assoc rec :started-at 4000) opts))))
    (is (= 5000000000 (:start-ns (otel/tool-result-span rec opts))) "no start: start = end")
    (is (= 5000000000 (:start-ns (otel/tool-result-span (assoc rec :started-at 9000) opts)))
        "a start after the end never makes an invalid span")
    (is (otel/valid-span? (otel/tool-result-span (assoc rec :started-at 4000) opts)))))

(deftest tool-result-span-ends-at-the-call-end-never-past-the-observation
  (let [opts {:trace-id tid :span-id sid :end-ns 5000000000}
        rec {:tool "bash" :agent-id "a" :started-at 1000}]
    (is (= 1010000000 (:end-ns (otel/tool-result-span (assoc rec :ended-at 1010) opts)))
        "a call ended at 1010 ms ends its span there, not when the batch did")
    (is (= 5000000000 (:end-ns (otel/tool-result-span rec opts))) "no :ended-at: ends at end-ns")
    (is (= 5000000000 (:end-ns (otel/tool-result-span (assoc rec :ended-at 9000) opts)))
        "never later than the observation")
    (is (otel/valid-span? (otel/tool-result-span (assoc rec :ended-at 1010) opts)))))

(deftest trace-sources-live-in-their-own-slot
  (let [plain (reify observe/ICallObserver
                (on-llm-call [_ _] nil)
                (on-tool-result [_ _] nil))
        source (reify
                 observe/ICallObserver
                 (on-llm-call [_ _] nil)
                 (on-tool-result [_ _] nil)
                 observe/ITraceSource
                 (tool-span-context [_ _] {:trace-id tid :span-id sid}))]
    (try
      (observe/register! ::plain plain)
      (is (nil? (observe/tool-trace-context "a")) "a plain observer answers no ids")
      (observe/register! ::source source)
      (is (= {:trace-id tid :span-id sid} (observe/tool-trace-context "a")))
      (observe/register! ::source plain)
      (is (nil? (observe/tool-trace-context "a")) "re-registering the id as plain drops the source")
      (observe/register! ::source source)
      (observe/unregister! ::source)
      (is (nil? (observe/tool-trace-context "a")) "unregister! drops the source")
      (finally (observe/unregister! ::plain) (observe/unregister! ::source)))))
