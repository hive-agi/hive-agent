(ns hive-agent.sixth-sense.otel-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.sixth-sense.otel :as otel]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.properties :as prop]
            [clojure.data.json :as json]
            [hive-agent.loop.observe :as observe]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def run
  {:agent-id "ling-1" :name "researcher" :run-id "run-7"
   :provider :anthropic :model "claude-sonnet" :started-at 100
   :usage {:input-tokens 12 :output-tokens 3}})

(def exits
  (into (sorted-map)
        (mapcat (fn [[k exit]]
                  [[k exit]
                   [(keyword (str (name k) "-string"))
                    (cond-> (update exit :termination name)
                      (:error/type exit) (update :error/type name)
                      (:killed-by exit) (update :killed-by name)
                      (get-in exit [:sense/detail :error/type])
                      (update-in [:sense/detail :error/type] name))]]))
        {:completed     {:termination :completed :ended-at 200}
         :error         {:termination :error :error/type :rate-limit :ended-at 200}
         :truncated     {:termination :max-turns :ended-at 200}
         :context-death {:termination :error :sense/detail {:error/type :context-overflow} :ended-at 200}
         :aborted       {:termination :aborted :killed-by :coordinator :ended-at 200}}))

(def ^:private original-projection otel/invoke-agent-span)

(deftrifecta invoke-agent-projection otel/invoke-agent-span
  {:golden-path "test/golden/sixth_sense_otel.edn"
   :golden-expr (into (sorted-map)
                      (map (fn [[k exit]] [k (otel/invoke-agent-span run exit)]))
                      exits)
   :gen (gen/tuple (gen/return run) (gen/elements (vals exits)))
   :property-type :pred-fn
   :num-tests 100
   :pred (fn [span]
           (let [attrs (:attributes span)]
             (and (= "invoke_agent" (get attrs "gen_ai.operation.name"))
                  (every? #(contains? attrs %)
                          ["gen_ai.agent.id" "gen_ai.agent.name"
                           "gen_ai.provider.name"])
                  (= (contains? attrs "error.type") (= "ERROR" (:status span))))))
   :mutations [["drops termination normalization"
                (fn [run exit]
                  (original-projection run
                    (if (= "completed" (:termination exit))
                      (assoc exit :termination :error)
                      exit)))]
               ["inverts status"
                (fn [run exit]
                  (update (original-projection run exit) :status
                          {"OK" "ERROR" "ERROR" "OK"}))]]
   :assert (fn []
             (doseq [[_ exit] exits]
               (let [span (otel/invoke-agent-span run exit)
                     expected (if (= "completed" (name (:termination exit))) "OK" "ERROR")]
                 (is (= expected (:status span)))
                 (is (= (= expected "ERROR")
                        (contains? (:attributes span) "error.type"))))))})

(deftest error-iff-not-completed
  (doseq [[_ exit] exits]
    (let [span (otel/invoke-agent-span run exit)
          failed? (not= "completed" (name (:termination exit)))]
      (is (= failed? (= "ERROR" (:status span))))
      (is (= failed? (contains? (:attributes span) "error.type"))))))

(tc/defspec projection-required-attributes-and-error-status 100
  (clojure.test.check.properties/for-all [exit (gen/elements (vals exits))]
    (let [span (otel/invoke-agent-span run exit)
          attrs (:attributes span)]
      (and (= "invoke_agent" (get attrs "gen_ai.operation.name"))
           (every? #(contains? attrs %)
                   ["gen_ai.agent.id" "gen_ai.provider.name"])
           (= (= "ERROR" (:status span))
              (not= "completed" (name (:termination exit))))))))

;; ---------------------------------------------------------------------------
;; STD-04 O2: per-call GenAI spans
;; ---------------------------------------------------------------------------

(def ^:private tid "4bf92f3577b34da6a3ce929d0e0e4736")
(def ^:private pid "00f067aa0ba902b7")

(def ^:private call
  {:agent-id "ling-1" :run-id "run-7" :turn 2 :attempt 1 :provider :claude
   :model-requested "claude-sonnet" :model-served "claude-sonnet-4"
   :usage {:input 120 :output 30 :cache-read 100 :cache-write 0 :reasoning 5}
   :latency-ms 250 :error? false})

(def ^:private tool-result
  {:agent-id "ling-1" :run-id "run-7" :turn 2 :call-id "call_1" :tool "bash"
   :command "ls" :args-redacted "{}" :text "secret output" :chars 13})

(def ^:private opts
  {:trace-id (apply str (repeat 32 "a")) :span-id (apply str (repeat 16 "b"))
   :end-ns 5000000000})

(deftest llm-call-span-carries-pinned-genai-names
  (let [span (otel/llm-call-span call opts)
        a (:attributes span)]
    (is (m/validate otel/SpanMap span) (pr-str (m/explain otel/SpanMap span)))
    (is (= "ae8214a8f3a98786071736855093b74621174dc4" otel/semconv-commit))
    (is (= "chat claude-sonnet" (:name span)))
    (is (= :client (:kind span)))
    (is (= {"gen_ai.operation.name" "chat"
            "gen_ai.provider.name" "anthropic"
            "gen_ai.request.model" "claude-sonnet"
            "gen_ai.response.model" "claude-sonnet-4"
            "gen_ai.usage.input_tokens" 120
            "gen_ai.usage.output_tokens" 30
            "gen_ai.usage.cache_read.input_tokens" 100
            "gen_ai.usage.reasoning.output_tokens" 5
            "gen_ai.conversation.id" "run-7"
            "gen_ai.agent.id" "ling-1"}
           a)
        "zero cache-write is omitted; no agent name without a host-supplied one")
    (is (= 4750000000 (:start-ns span)) "start is end minus latency")
    (is (= "UNSET" (:status span)))
    (is (= "planner" (get-in (otel/llm-call-span call (assoc opts :agent-name "planner"))
                             [:attributes "gen_ai.agent.name"])))))

(deftest failed-llm-call-is-an-error-span-without-usage
  (let [span (otel/llm-call-span (assoc call :error? true) opts)]
    (is (m/validate otel/SpanMap span))
    (is (= "ERROR" (:status span)))
    (is (= "_OTHER" (get-in span [:attributes "error.type"])))
    (is (not-any? #(re-find #"usage" %) (keys (:attributes span))))))

(deftest tool-result-is-an-execute-tool-span
  (let [span (otel/tool-result-span tool-result opts)
        a (:attributes span)]
    (is (m/validate otel/SpanMap span))
    (is (= "execute_tool bash" (:name span)))
    (is (= :internal (:kind span)))
    (is (= "execute_tool" (get a "gen_ai.operation.name")))
    (is (= "bash" (get a "gen_ai.tool.name")))
    (is (= "call_1" (get a "gen_ai.tool.call.id")))
    (is (not-any? #(= "secret output" %) (vals a)) "tool result text is opt-in, never recorded")))

(deftest span-joins-the-parent-trace-context-and-ignores-a-bad-one
  (let [parent {:version "00" :trace-id tid :parent-id pid :flags "01"
                :tracestate ["vendor=x"]}
        child (otel/llm-call-span call (assoc opts :parent parent))]
    (is (= tid (:trace-id child)))
    (is (= pid (:parent-span-id child)))
    (is (= "vendor=x" (:trace-state child)))
    (is (m/validate otel/SpanMap child)))
  (doseq [bad [nil {} {:trace-id "nope" :parent-id pid}
               {:trace-id (apply str (repeat 32 "0")) :parent-id pid}
               {:trace-id tid :parent-id "0000000000000000"} "00-garbage"]]
    (let [span (otel/llm-call-span call (assoc opts :parent bad))]
      (is (= (:trace-id opts) (:trace-id span)) (pr-str bad))
      (is (not (contains? span :parent-span-id)) (pr-str bad))
      (is (m/validate otel/SpanMap span)))))

(deftest span-map-schema-rejects-a-span-missing-required-attributes
  (let [span (otel/llm-call-span call opts)]
    (is (not (m/validate otel/SpanMap (update span :attributes dissoc "gen_ai.provider.name"))))
    (is (not (m/validate otel/SpanMap (assoc-in span [:attributes "gen_ai.operation.name"] "bogus"))))
    (is (not (m/validate otel/SpanMap (assoc span :trace-id "ABC"))))))

(defn- recording-exporter []
  (let [seen (atom [])]
    [seen (fn [req] (swap! seen conj req) nil)]))

(def ^:private sync-opts
  {:executor (fn [thunk] (thunk)) :now-ns (constantly 5000000000)
   :random-fn (let [n (atom 0)] (fn [] (swap! n inc)))})

(deftest observer-exports-valid-spans-through-the-port
  (let [[seen exporter] (recording-exporter)
        o (otel/span-observer exporter sync-opts)]
    (observe/on-llm-call o call)
    (observe/on-tool-result o tool-result)
    (is (= 2 (count @seen)))
    (let [spans (mapcat #(get-in % ["resourceSpans" 0 "scopeSpans" 0 "spans"]) @seen)]
      (is (= ["chat claude-sonnet" "execute_tool bash"] (map #(get % "name") spans)))
      (is (every? #(re-matches #"[0-9a-f]{32}" (get % "traceId")) spans))
      (is (every? #(re-matches #"[0-9a-f]{16}" (get % "spanId")) spans)))))

(deftest with-the-endpoint-nil-the-port-sees-no-call
  (let [[seen exporter] (recording-exporter)
        made (atom 0)
        make (fn [_] (swap! made inc) exporter)]
    (try
      (is (nil? (otel/install-from-config! (merge sync-opts {:endpoint nil :make-exporter make}))))
      (is (nil? (otel/install-from-config! (merge sync-opts {:endpoint "  " :make-exporter make}))))
      (observe/notify-llm-call! call)
      (observe/notify-tool-result! tool-result)
      (is (zero? @made))
      (is (empty? @seen))
      (is (nil? (otel/otlp-http-exporter nil)))
      (is (nil? (otel/span-observer nil)))
      (finally (observe/unregister! ::otel/spans)))))

(deftest with-an-endpoint-the-installed-observer-exports
  (let [[seen exporter] (recording-exporter)]
    (try
      (is (some? (otel/install-from-config!
                  (merge sync-opts {:endpoint "http://collector/v1/traces"
                                    :make-exporter (constantly exporter)}))))
      (observe/notify-llm-call! call)
      (is (= 1 (count @seen)))
      (finally (observe/unregister! ::otel/spans)))))

(defn- with-stub-server
  "Run f with the URL of a local HTTP server recording each POST body."
  [f]
  (let [bodies (atom [])
        server (com.sun.net.httpserver.HttpServer/create
                (java.net.InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext server "/v1/traces"
                    (reify com.sun.net.httpserver.HttpHandler
                      (handle [_ ex]
                        (swap! bodies conj
                               {:method (.getRequestMethod ex)
                                :content-type (.getFirst (.getRequestHeaders ex) "Content-Type")
                                :body (slurp (.getRequestBody ex))})
                        (.sendResponseHeaders ex 200 -1)
                        (.close ex))))
    (.start server)
    (try
      (f (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/v1/traces") bodies)
      (finally (.stop server 0)))))

(deftest otlp-http-adapter-posts-resource-spans-json-to-a-stub-server
  (with-stub-server
    (fn [url bodies]
      (let [o (otel/span-observer (otel/otlp-http-exporter url) sync-opts)]
        (observe/on-llm-call o call)
        (observe/on-tool-result o tool-result)
        (is (= 2 (count @bodies)))
        (doseq [{:keys [method content-type body]} @bodies]
          (is (= "POST" method))
          (is (= "application/json" content-type))
          (let [req (json/read-str body)
                rs (get req "resourceSpans")
                span (get-in rs [0 "scopeSpans" 0 "spans" 0])]
            (is (= 1 (count rs)))
            (is (= [{"key" "service.name" "value" {"stringValue" "hive-agent"}}]
                   (get-in rs [0 "resource" "attributes"])))
            (is (re-matches #"[0-9a-f]{32}" (get span "traceId")))
            (is (re-matches #"[0-9a-f]{16}" (get span "spanId")))
            (is (re-matches #"\d+" (get span "startTimeUnixNano")))
            (is (contains? #{1 3} (get span "kind")))
            (is (some #(= "gen_ai.operation.name" (get % "key")) (get span "attributes")))))))))

(deftest a-failing-exporter-cannot-fail-the-observer
  (let [o (otel/span-observer (fn [_] (throw (ex-info "down" {}))) sync-opts)]
    (is (nil? (observe/on-llm-call o call)))
    (is (nil? ((otel/otlp-http-exporter "http://127.0.0.1:1/v1/traces"
                                         {:post-fn (fn [_ _] (throw (ex-info "refused" {})))})
               {"resourceSpans" []})))))

;; ---------------------------------------------------------------------------
;; Bounded async export (review fix): injected fake senders, no network
;; ---------------------------------------------------------------------------

(defn- await-until
  "Poll `pred` every 5 ms for up to `ms`; its last value."
  [ms pred]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (or (pred)
          (if (< (System/currentTimeMillis) deadline)
            (do (Thread/sleep 5) (recur))
            (pred))))))

(defn- hanging-sender
  "A fake IOtlpExport that blocks until `release` counts down (at most 10 s),
   counting down `entered` when the first call arrives."
  [entered release calls]
  (fn [_]
    (swap! calls inc)
    (.countDown ^java.util.concurrent.CountDownLatch entered)
    (.await ^java.util.concurrent.CountDownLatch release 10 java.util.concurrent.TimeUnit/SECONDS)
    nil))

(deftest a-hanging-sender-overflows-the-queue-drops-and-counts-without-blocking
  (let [entered (java.util.concurrent.CountDownLatch. 1)
        release (java.util.concurrent.CountDownLatch. 1)
        calls (atom 0)
        o (otel/span-observer (hanging-sender entered release calls)
                              (-> sync-opts (dissoc :executor) (assoc :queue-capacity 2)))]
    (try
      (is (= 2 (:capacity (otel/export-status o))))
      (observe/on-llm-call o call)
      (is (.await entered 5 java.util.concurrent.TimeUnit/SECONDS) "the worker holds span 1")
      ;; The sender stays hung until `release`, so a caller that waited on
      ;; it could never return: the bounded deref proves it does not wait.
      (let [results (deref (future (doall (repeatedly 9 #(observe/on-llm-call o call))))
                           30000 ::caller-blocked)]
        (is (not= ::caller-blocked results) "the caller never waits on a hung sender")
        (is (every? nil? results))
        (is (= {:queued 2 :dropped 7 :running? true}
               (select-keys (otel/export-status o) [:queued :dropped :running?]))
            "1 in flight, 2 queued, the other 7 dropped and counted"))
      (.countDown release)
      (is (await-until 5000 #(= 3 (:completed (otel/export-status o)))))
      (is (= 3 @calls) "a dropped span never reaches the sender")
      (finally
        (.countDown release)
        (otel/stop! o)))))

(deftest a-throwing-sender-neither-reaches-the-caller-nor-kills-the-worker
  (let [calls (atom 0)
        o (otel/span-observer (fn [_] (swap! calls inc) (throw (ex-info "collector down" {})))
                              (dissoc sync-opts :executor))]
    (try
      (is (nil? (observe/on-llm-call o call)))
      (is (nil? (observe/on-tool-result o tool-result)))
      (is (await-until 5000 #(= 2 @calls)))
      (is (:running? (otel/export-status o)) "the worker survives a throwing sender")
      (is (zero? (:dropped (otel/export-status o))))
      (finally (otel/stop! o))))
  (let [ex (otel/bounded-executor {:capacity 4})
        ran (atom [])]
    (try
      (ex #(throw (Error. "boom")))
      (ex #(swap! ran conj :after))
      (is (await-until 5000 #(= [:after] @ran)))
      ;; The worker counts a thunk after it returns, so poll the counters.
      (is (await-until 5000 #(= {:failed 1 :completed 1}
                                (select-keys (otel/export-status ex) [:failed :completed])))
          (pr-str (otel/export-status ex)))
      (finally (otel/stop! ex)))))

(deftest stop-ends-the-worker-and-later-spans-are-dropped
  (let [entered (java.util.concurrent.CountDownLatch. 1)
        release (java.util.concurrent.CountDownLatch. 1)
        calls (atom 0)
        ex (otel/bounded-executor {:capacity 8 :stop-wait-ms 2000})]
    (is (:running? (otel/export-status ex)))
    (ex #((hanging-sender entered release calls) nil))
    (is (.await entered 5 java.util.concurrent.TimeUnit/SECONDS))
    (ex (fn [] (swap! calls inc)))
    (is (nil? (otel/stop! ex)) "stop interrupts even a hung sender")
    (is (await-until 10000 #(false? (:running? (otel/export-status ex)))) "the worker ends")
    (is (= 1 (:dropped (otel/export-status ex))) "the span still queued at stop is counted as dropped")
    (is (nil? (ex (fn [] (swap! calls inc)))) "a submit after stop does not throw")
    (is (= {:dropped 2 :queued 0} (select-keys (otel/export-status ex) [:dropped :queued]))
        "a submit after stop is counted as dropped and never queued")
    (is (= 1 @calls) "nothing runs after stop")
    (is (nil? (otel/stop! ex)) "stop twice is harmless")
    (is (nil? (otel/stop! nil)))
    (is (nil? (otel/export-status nil))))
  (let [[_ exporter] (recording-exporter)
        o (otel/span-observer exporter (dissoc sync-opts :executor))]
    (otel/stop! o)
    (is (await-until 10000 #(false? (:running? (otel/export-status o))))
        "an observer stops its own worker")))

(deftest reinstalling-stops-the-previous-observers-worker
  (let [[_ exporter] (recording-exporter)
        opts (merge (dissoc sync-opts :executor)
                    {:endpoint "http://collector/v1/traces" :make-exporter (constantly exporter)})]
    (try
      (let [o1 (otel/install-from-config! opts)
            o2 (otel/install-from-config! opts)]
        (is (await-until 3000 #(false? (:running? (otel/export-status o1)))))
        (is (:running? (otel/export-status o2)))
        (is (nil? (otel/install-from-config! (assoc opts :endpoint nil))))
        (is (await-until 3000 #(false? (:running? (otel/export-status o2))))))
      (finally
        (otel/install-from-config! {:endpoint nil})
        (observe/unregister! ::otel/spans)))))

(deftest concurrent-installs-leave-exactly-one-live-registered-observer
  (let [[seen exporter] (recording-exporter)
        opts (merge (dissoc sync-opts :executor)
                    {:endpoint "http://collector/v1/traces" :make-exporter (constantly exporter)})
        registered #(get @@#'observe/registry ::otel/spans)]
    (try
      (dotimes [_ 10]
        (let [n 6
              gate (java.util.concurrent.CountDownLatch. 1)
              installs (doall (repeatedly n #(future (.await gate) (otel/install-from-config! opts))))
              _ (.countDown gate)
              observers (mapv #(deref % 10000 ::timeout) installs)
              live (registered)]
          (is (not-any? #{::timeout} observers))
          (is (some #(identical? live %) observers) "the registered observer is one just installed")
          (is (:running? (otel/export-status live)) "the registered observer is live")
          (is (await-until 10000 #(= 1 (count (filter (fn [o] (:running? (otel/export-status o)))
                                                       observers))))
              "every other observer of the round is stopped")))
      (reset! seen [])
      (observe/notify-llm-call! call)
      (is (await-until 5000 #(= 1 (count @seen))) "the one live observer exports")
      (finally
        (otel/install-from-config! {:endpoint nil})
        (observe/unregister! ::otel/spans)))))

(deftest a-submit-racing-stop-is-run-or-counted-never-lost
  (dotimes [_ 20]
    (let [ex (otel/bounded-executor {:capacity 64})
          ran (java.util.concurrent.atomic.AtomicLong.)
          n 200
          gate (java.util.concurrent.CountDownLatch. 1)
          submitters (doall (for [_ (range 4)]
                              (future (.await gate)
                                      (dotimes [_ n] (ex #(.incrementAndGet ran))))))]
      (.countDown gate)
      (Thread/yield)
      (otel/stop! ex)
      (run! #(deref % 10000 nil) submitters)
      (is (await-until 10000 #(false? (:running? (otel/export-status ex)))))
      (let [{:keys [dropped completed failed queued]} (otel/export-status ex)]
        (is (= (* 4 n) (+ dropped completed failed queued))
            (pr-str (otel/export-status ex)))
        (is (zero? queued) "nothing is left queued after stop")
        (is (= completed (.get ran)))))))

(deftest the-w3c-sampled-flag-is-honoured
  (let [ctx (fn [flags] {:version "00" :trace-id tid :parent-id pid :flags flags})]
    (is (false? (otel/sampled? (ctx "00"))))
    (is (false? (otel/sampled? (ctx "02"))))
    (is (false? (otel/sampled? (ctx 0))))
    (is (true? (otel/sampled? (ctx "01"))))
    (is (true? (otel/sampled? (ctx "03"))))
    (is (true? (otel/sampled? (ctx 1))))
    (doseq [kept [nil {} "00-garbage" (ctx nil) (ctx "zz") (ctx "0") (ctx "FF") (ctx 999)
                  (assoc (ctx "00") :trace-id "nope")]]
      (is (true? (otel/sampled? kept)) (str "missing or malformed keeps export: " (pr-str kept))))
    (doseq [[flags exported] [["00" 0] ["01" 2] ["zz" 2] [nil 2]]]
      (let [[seen exporter] (recording-exporter)
            o (otel/span-observer exporter (assoc sync-opts :parent-fn (constantly (ctx flags))))]
        (observe/on-llm-call o call)
        (observe/on-tool-result o tool-result)
        (is (= exported (count @seen)) (str "flags " (pr-str flags)))))
    (let [[seen exporter] (recording-exporter)
          o (otel/span-observer exporter (assoc sync-opts :parent-fn (constantly (assoc (ctx "00") :parent-id "bad"))))]
      (observe/on-llm-call o call)
      (is (= 1 (count @seen)) "a malformed parent is no parent and is exported as a root"))))

(deftest export-logs-never-name-the-endpoint
  (let [url "http://user:s3cr3t@collector:4318/v1/traces?token=t0k3n"
        logged (atom [])
        capture {:enabled? true :min-level :warn
                 :fn (fn [data]
                       (let [line (str (force (:msg_ data)) " " (pr-str (:vargs data)))]
                         (when (re-find #"OTLP export" line)
                           (swap! logged conj line))))}]
    (log/with-merged-config {:min-level :warn :appenders {:otel-test-capture capture}}
      ((otel/otlp-http-exporter url {:post-fn (fn [_ _] {:status 503})}) {"resourceSpans" []})
      ((otel/otlp-http-exporter url {:post-fn (fn [_ _] (throw (ex-info (str "refused " url) {})))})
       {"resourceSpans" []}))
    (is (= 2 (count @logged)))
    (is (some #(re-find #"503" %) @logged) "the status is logged")
    (doseq [line @logged]
      (is (not (re-find #"s3cr3t|t0k3n|collector" line)) line))))
