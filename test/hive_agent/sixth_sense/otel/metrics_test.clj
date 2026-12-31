(ns hive-agent.sixth-sense.otel.metrics-test
  "OTel metrics of Tool Flow.

   The end-to-end tests drive the PRODUCTION seams: the meter installed by
   metrics/install-from-config! (what hive-agent.addon initialize! calls),
   the real loop factory (bb-agentic/make-bb-loop-factory, whose
   telemetry/meter-turn! emits :budget/cost-accumulated from the run's Cost
   record) and the real kernel plus tool bridge (bb-ling/run-bb-ling over
   bb-provider/provider->llm-fn and bridge/execute-tool-calls, which
   notify observe/notify-llm-call! and notify-tool-result!). Ports, not
   with-redefs: a stub exporter, a synchronous executor, a stub eval target.

   Fixtures are modelled on live usage: a Venice DeepSeek response whose
   usage carries prompt_cache_hit_tokens / prompt_cache_miss_tokens, and the
   bridge's own timeout text for a call the batch gave up on."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.observe :as observe]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.sixth-sense.otel :as otel]
            [hive-agent.sixth-sense.otel.metrics :as mx]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.eval-target :as et]
            [hive-contracts.agent.ports :as ports]
            [hive-dsl.result :as r]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-agent.cost :as cost]
            [hive-agent.sixth-sense.otel.tool-names :as tn]
            [hive-agent.tools.guard-gate :as guard-gate]))

;; ---------------------------------------------------------------------------
;; Harness
;; ---------------------------------------------------------------------------

(def ^:private section
  {:enabled? true :metrics? true :endpoint "http://collector:4318/v1/traces"})

(def ^:private registered
  "The registered tool names the harness meter admits."
  #{"clojure_eval" "bash"})

(defn- install!
  "Install the meter the way the addon does, exporting synchronously into
   SEEN. No periodic flush: a run's end flushes. The registered tool names
   are `registered` (the production default, the bridge's available-tools,
   is proved apart)."
  [seen]
  (mx/install-from-config!
   {:config section
    :make-exporter (fn [_] (fn [req] (swap! seen conj req) nil))
    :executor (fn [thunk] (thunk))
    :interval-ms 0
    :tool-names (constantly registered)}))

(defn- metrics-of [request]
  (get-in request ["resourceMetrics" 0 "scopeMetrics" 0 "metrics"]))

(defn- metric [request name]
  (first (filter #(= name (get % "name")) (metrics-of request))))

(defn- attrs [dp]
  (into {} (map (fn [{k "key" v "value"}] [k (first (vals v))])) (get dp "attributes")))

(defn- points [request name]
  (let [m (metric request name)]
    (get (or (get m "sum") (get m "histogram")) "dataPoints")))

(defn- int-sum [request name pred]
  (reduce + 0 (for [dp (points request name) :when (pred (attrs dp))]
                (parse-long (get dp "asInt")))))

(defn- hist-sum [request name pred]
  (reduce + 0.0 (for [dp (points request name) :when (pred (attrs dp))]
                  (double (get dp "sum")))))

(def ^:private usage
  "Venice DeepSeek usage as the provider answers it."
  {:prompt_tokens 1000 :completion_tokens 100
   :prompt_cache_hit_tokens 800 :prompt_cache_miss_tokens 200})

(defn- run-factory!
  "Run a one-turn ling through the real loop factory on MODEL; answers the
   run's Cost record (ports/cost)."
  [agent-id model]
  (let [factory (bba/make-bb-loop-factory
                 {:provider (bbp/->echo [{:role "assistant" :content "done" :usage usage}])})
        lp (factory agent-id {:task "say done" :max-turns 2 :chat-points? false
                              :model model :shout-fn (fn [& _])
                              :turn-end-gate nil :stall-ms 0 :inbox-consumer nil})]
    (ports/start! lp {})
    (ports/collect-response! lp {:timeout-ms 20000})
    (ports/cost lp)))

(defn- await-export
  "The last request SEEN holds, waiting for the first one up to 60 s: the
   exporter is synchronous, so this only waits on a slow (cold, loaded) run,
   never decides a verdict by time."
  [seen]
  (let [until (+ (System/currentTimeMillis) 60000)]
    (while (and (empty? @seen) (< (System/currentTimeMillis) until))
      (Thread/sleep 20))
    (last @seen)))

;; ---------------------------------------------------------------------------
;; Acceptance 1: token and cost sums equal the run's Cost record
;; ---------------------------------------------------------------------------

(deftest a-runs-token-and-usd-sums-are-its-cost-record
  ;; Kills: dropping cost-points from fold (no token / USD metric), recording
  ;; :prompt-tokens as output, or exporting the run total instead of the
  ;; turn's delta on every turn.
  (let [seen (atom [])]
    (try
      (is (some? (install! seen)))
      (let [cost (run-factory! "mx-priced" "venice:deepseek-v4-1-flash")
            req (await-export seen)
            tok (fn [type] (hist-sum req "gen_ai.client.token.usage"
                                     #(= type (get % "gen_ai.token.type"))))]
        (is (some? req) "the run's end flushed one request")
        (is (= (double (:prompt-tokens cost)) (tok "input")))
        (is (= (double (:completion-tokens cost)) (tok "output")))
        (is (= (double (:cache-read-tokens cost))
               (hist-sum req "hive.client.token.cache" #(= "read" (get % "hive.token.cache"))))
            "the cache split rides on its own instrument")
        (is (= #{"input" "output"}
               (set (map #(get (attrs %) "gen_ai.token.type")
                         (points req "gen_ai.client.token.usage"))))
            "gen_ai.token.type holds only semconv values, so the instrument sums to input + output")
        (is (< (Math/abs (- (:total-cost-usd cost)
                            (get (first (points req "hive.cost.usd")) "asDouble")))
               1e-12)
            "hive.cost.usd is the run's priced USD")
        (is (nil? (metric req "hive.cost.unpriced_calls")))
        (is (= 1 (int-sum req "hive.agent.runs" (constantly true))))
        (is (= (double (:prompt-tokens cost))
               (hist-sum req "hive.agent.run.token.usage" #(= "input" (get % "gen_ai.token.type"))))
            "the run histogram carries the whole run")
        (testing "the model and provider ride as attributes, never an id"
          (let [a (attrs (first (points req "hive.cost.usd")))]
            (is (= "venice:deepseek-v4-1-flash" (get a "gen_ai.request.model")))
            (is (not-any? #(str/includes? (str %) "mx-priced") (vals a))))))
      (finally (mx/uninstall!)))))

;; ---------------------------------------------------------------------------
;; Acceptance 2: an unknown model is unpriced, never $0
;; ---------------------------------------------------------------------------

(deftest an-unknown-model-counts-unpriced-and-never-exports-zero-usd
  ;; Kills: exporting (or 0.0 delta-usd) on hive.cost.usd, or dropping the
  ;; unpriced counter.
  (let [seen (atom [])]
    (try
      (install! seen)
      (let [cost (run-factory! "mx-unpriced" "venice:no-such-model")
            req (await-export seen)]
        (is (= 1 (:unpriced-calls cost)))
        (is (nil? (metric req "hive.cost.usd")) "no USD series at all, not a 0")
        (is (= 1 (int-sum req "hive.cost.unpriced_calls" (constantly true))))
        (is (= 1000.0 (hist-sum req "gen_ai.client.token.usage"
                                #(= "input" (get % "gen_ai.token.type"))))
            "its tokens are still counted"))
      (finally (mx/uninstall!)))))

;; ---------------------------------------------------------------------------
;; Tool calls through the real kernel and bridge
;; ---------------------------------------------------------------------------

(def ^:private hang
  "The latch a `hang` call blocks on: never delivered while the batch runs,
   so that call times out whatever the host's load (no sleep race)."
  (promise))

(def ^:private batch-timeout-ms
  "The batch's tool timeout. Generous: on a starved host (load ~100) a 30 ms
   call must still finish well inside it; only the `hang` call times out."
  20000)

(defrecord ScriptedTarget []
  et/IEvalTarget
  (target-kind [_] :project-nrepl)
  (location [_ ctx] (str "stub:" (:cwd ctx)))
  (eval! [_ _ code]
    (let [[verb arg] (str/split (str code) #":" 2)]
      (case verb
        "sleep" (do (Thread/sleep (parse-long arg)) (r/ok (str "=> slept " arg)))
        "hang"  (do (deref hang 120000 nil) (r/ok "=> released"))
        "ex"    (throw (ex-info "tool blew up" {:code code}))))))

(def ^:private calls
  "call id -> code: two that succeed, one that throws, one the batch times out."
  (array-map "c-ok" "sleep:30" "c-ok2" "sleep:1" "c-ex" "ex:1" "c-timeout" "hang:0"))

(defn- batch-provider []
  (let [script (atom [{:model "m" :usage {:prompt_tokens 3 :completion_tokens 1}
                       :tool_calls (vec (for [[id code] calls]
                                          {:id id :type "function"
                                           :function {:name "clojure_eval"
                                                      :arguments (str "{\"code\":\"" code "\"}")}}))}
                      {:model "m" :usage {:prompt_tokens 4 :completion_tokens 1}
                       :content "done"}])]
    (reify proto/ILLMProvider
      (chat-completion [_ _] (let [[h & t] @script] (reset! script (vec t)) h))
      (chat-completion-stream [_ _] nil))))

(defn- batch-ctx [agent-id timeout-ms]
  (assoc (bridge/make-context {:cwd "/work/proj" :agent-id agent-id
                               :eval-target (->ScriptedTarget)})
         :grant-refusal nil
         :tool-timeout-ms timeout-ms
         :emit-observation nil))

(defn- warm-bridge!
  "One unmeasured call through the same bridge path, with no meter
   installed. The first call in a cold JVM resolves the guard and executor
   seams (namespace loading, seconds on a loaded host), which would
   otherwise eat the measured batch's timeout."
  []
  (bridge/execute-tool-calls (batch-ctx "mx-warm" 120000)
                             [{:id "w" :type "function"
                               :function {:name "clojure_eval" :arguments "{\"code\":\"sleep:1\"}"}}]))

(defn- run-batch! [agent-id]
  (let [exec (fn [tool-calls]
               (vec (bridge/execute-tool-calls (batch-ctx agent-id batch-timeout-ms) tool-calls)))
        llm (bbp/provider->llm-fn (batch-provider) {:model "m" :provider :anthropic}
                                  exec {:agent-id agent-id :run-id (str agent-id "-run")})]
    (bb-ling/run-bb-ling {:task "go" :llm-fn llm})))

(deftest every-tool-call-is-counted-by-tool-and-outcome-with-its-duration
  ;; Kills: not calling tool-points from on-tool-result (no hive.tool.calls),
  ;; mis-classing the timeout text (error.type), a wrong outcome label, or a
  ;; duration taken from the batch instead of the call (c-ok < 300 ms).
  (let [seen (atom [])
        agent-id "mx-tools"]
    (warm-bridge!)
    (try
      (let [meter (install! seen)
            outcome (run-batch! agent-id)
            _ (meter [:loop/session-ended {:agent-id agent-id :outcome :outcome/completed}])
            req (last @seen)
            calls-by (fn [outcome] (int-sum req "hive.tool.calls"
                                            #(and (= "clojure_eval" (get % "gen_ai.tool.name"))
                                                  (= outcome (get % "hive.tool.outcome")))))]
        (is (= :outcome/completed (:adt/variant outcome)))
        (is (= 2 (calls-by "ok")))
        (is (= 2 (calls-by "error")))
        (is (= 1 (int-sum req "hive.tool.errors" #(= "timeout" (get % "error.type")))))
        (is (= 1 (int-sum req "hive.tool.errors" #(= "tool_error" (get % "error.type")))))
        (testing "the duration histogram counts every call that carries its instants"
          (let [ok (first (filter #(= "ok" (get (attrs %) "hive.tool.outcome"))
                                  (points req "hive.tool.duration")))]
            (is (= "2" (get ok "count")))
            ;; Robust on a loaded host: no upper time bound. A duration taken
            ;; from the batch gives both ok calls the SAME value; their own
            ;; times differ (30 ms vs 1 ms sleeps).
            (is (<= 0.03 (get ok "max")) "the 30 ms call took at least 30 ms")
            (is (< (get ok "min") (get ok "max")) "each call its own time, not the batch's")))
        (testing "each LLM attempt has a chat duration on the provider"
          (is (= "2" (get (first (points req "gen_ai.client.operation.duration")) "count")))
          (is (= "anthropic" (get (attrs (first (points req "gen_ai.client.operation.duration")))
                                  "gen_ai.provider.name")))))
      (finally (mx/uninstall!)))))

;; ---------------------------------------------------------------------------
;; The guard decision: verdict and consent wait, never the reason
;; ---------------------------------------------------------------------------

(def ^:private reason "refused: would print the secret sk-live-123 to the log")

(defn- decided-record
  "A history-bound tool result record as observe/tool-result-record builds
   it, carrying the guard :decision the bridge stamps (#383 shape,
   guard-gate/decision-of)."
  [verdict wait-ms]
  (assoc (observe/tool-result-record
          {:agent-id "mx-guard" :run-id "r" :turn 1}
          {:id "c1" :function {:name "bash" :arguments "{\"command\":\"cat .env\"}"}}
          {:role "tool" :tool_call_id "c1" :content (str "Error: " reason)})
         ;; guard-gate source-of answers the RULE ID for a rule's own deny
         :decision {:decision/verdict verdict :decision/source :guard/no-secrets
                    :decision/wait-ms wait-ms :decision/reason reason
                    :decision/rule-id :guard/no-secrets}))

(deftest a-refusal-is-counted-by-verdict-with-its-consent-wait-and-no-reason
  ;; Kills: dropping the verdict attribute, classing a deny as tool_error,
  ;; dropping wait-point, or letting any reason/args text into an attribute.
  (let [seen (atom [])]
    (try
      (let [meter (install! seen)]
        (observe/notify-tool-result! (decided-record :deny 1500))
        (observe/notify-tool-result! (decided-record :answered 250))
        (mx/flush! meter))
      (let [req (last @seen)
            all-values (for [m (metrics-of req)
                             dp (get (or (get m "sum") (get m "histogram")) "dataPoints")
                             v (vals (attrs dp))]
                         (str v))]
        (is (= 1 (int-sum req "hive.tool.calls" #(= "deny" (get % "hive.tool.decision.verdict")))))
        (is (= 1 (int-sum req "hive.tool.errors" #(= "guard_refused" (get % "error.type")))))
        (is (= 1.75 (hist-sum req "hive.tool.decision.wait" (constantly true))) "1.5 s + 0.25 s")
        (is (= #{"deny" "answered"}
               (set (map #(get (attrs %) "hive.tool.decision.verdict")
                         (points req "hive.tool.decision.wait")))))
        (is (= #{"rule"} (set (map #(get (attrs %) "hive.tool.decision.source")
                                   (points req "hive.tool.decision.wait"))))
            "a source that is the rule id exports as `rule`, never the id")
        (is (not-any? #(re-find #"secret|sk-live|\.env|mx-guard|c1|no-secrets" %) all-values)
            "no reason, argument, id or rule id in any attribute"))
      (finally (mx/uninstall!)))))

;; ---------------------------------------------------------------------------
;; Bounded cardinality and never blocking
;; ---------------------------------------------------------------------------

;; ---------------------------------------------------------------------------
;; An open tool name never mints a series nor exports its text
;; ---------------------------------------------------------------------------

(def ^:private fake-secret "sk-live-ZZ9fakeSECRET")

(defn- scripted-provider
  "An ILLMProvider answering RESPONSES in order."
  [responses]
  (let [script (atom (vec responses))]
    (reify proto/ILLMProvider
      (chat-completion [_ _] (let [[h & t] @script] (reset! script (vec t)) h))
      (chat-completion-stream [_ _] nil))))

(defn- run-scripted! [agent-id responses]
  (let [exec (fn [tool-calls]
               (vec (bridge/execute-tool-calls
                     (assoc (bridge/make-context {:cwd "/work/proj" :agent-id agent-id
                                                  :eval-target (->ScriptedTarget)})
                            :grant-refusal nil :tool-timeout-ms 30000 :emit-observation nil)
                     tool-calls)))
        llm (bbp/provider->llm-fn (scripted-provider responses) {:model "m" :provider :anthropic}
                                  exec {:agent-id agent-id :run-id (str agent-id "-run")})]
    (bb-ling/run-bb-ling {:task "go" :llm-fn llm})))

(deftest a-hallucinated-tool-name-is-exported-as-other-and-never-leaks
  ;; Kills: exporting the model-chosen name (label (:tool record)) instead of
  ;; bounding it to the registered names: the secret then rides in
  ;; gen_ai.tool.name, and each new name mints a series.
  (let [seen (atom [])
        agent-id "mx-open-name"
        bad (str "memory add " fake-secret)]
    (try
      (let [meter (install! seen)]
        (run-scripted! agent-id
                       [{:model "m" :usage {:prompt_tokens 3 :completion_tokens 1}
                         :tool_calls [{:id "h1" :type "function"
                                       :function {:name bad :arguments "{}"}}
                                      {:id "h2" :type "function"
                                       :function {:name "clojure_eval" :arguments "{\"code\":\"sleep:1\"}"}}]}
                        {:model "m" :usage {:prompt_tokens 4 :completion_tokens 1} :content "done"}])
        (meter [:loop/session-ended {:agent-id agent-id :outcome :outcome/completed}]))
      (let [req (await-export seen)
            values (for [r @seen m (metrics-of r)
                         dp (get (or (get m "sum") (get m "histogram")) "dataPoints")
                         v (vals (attrs dp))]
                     (str v))]
        (is (seq values))
        (is (not-any? #(str/includes? % "sk-live") values) "the secret is in no exported point")
        (is (not-any? #(str/includes? % "memory") values) "nor any part of the open name")
        (is (= 1 (int-sum req "hive.tool.calls" #(= "_OTHER" (get % "gen_ai.tool.name")))))
        (is (= 1 (int-sum req "hive.tool.calls" #(= "clojure_eval" (get % "gen_ai.tool.name"))))
            "a registered name is still exported as itself"))
      (finally (mx/uninstall!)))))

(deftest the-production-default-admits-only-the-bridges-tool-names
  ;; Kills: a default meter admitting every name, or reading the registry on
  ;; the observing thread.
  (let [names (tn/registered-names)
        until (+ (System/currentTimeMillis) 60000)]
    (while (and (empty? (names)) (< (System/currentTimeMillis) until)) (Thread/sleep 20))
    (is (= (bridge/available-tools) (names)) "the registered names are the bridge's")
    (is (= "clojure_eval" (tn/bounded-name "clojure_eval" (names))))
    (is (= "_OTHER" (tn/bounded-name (str "x " fake-secret) (names))))
    (is (= "_OTHER" (tn/bounded-name "clojure_eval" nil)) "no registry: fail closed"))
  (let [slow (promise)
        names (tn/registered-names {:source (fn [] (deref slow 120000 #{"late"}))})]
    (is (= #{} (names)) "a slow registry never blocks a call: nothing admitted yet")
    (deliver slow #{"late"})
    (let [until (+ (System/currentTimeMillis) 60000)]
      (while (and (empty? (names)) (< (System/currentTimeMillis) until)) (Thread/sleep 20)))
    (is (= #{"late"} (names)))))

;; ---------------------------------------------------------------------------
;; A multi-turn run: deltas, not totals; run state dropped at its end
;; ---------------------------------------------------------------------------

(defn- turn-payloads
  "The :budget/cost-accumulated payloads hive-agent.cost/cost-event-payload
   builds for a run whose calls were DELTAS (Cost-shaped), turn by turn."
  [agent-id deltas]
  (second (reduce (fn [[prev out] [i d]]
                    (let [now (cost/fold-totals prev d (:model d))]
                      [now (conj out (cost/cost-event-payload agent-id (inc i) prev now))]))
                  [nil []] (map-indexed vector deltas))))

(defn- run-meter-over! [meter agent-id deltas]
  (observe/on-llm-call meter {:agent-id agent-id :provider :venice :latency-ms 5})
  (doseq [p (turn-payloads agent-id deltas)]
    (meter [:budget/cost-accumulated p])))

(deftest a-multi-turn-run-exports-each-turns-delta-never-the-run-total
  ;; Kills M1 (USD from :total-usd), M2 (tokens from the run totals), M3 (the
  ;; unpriced count ignoring prev-unpriced) and M7 (run state never dropped).
  (let [seen (atom [])
        meter (mx/metrics-meter {:exporter (fn [req] (swap! seen conj req))
                                 :executor (fn [thunk] (thunk)) :interval-ms 0
                                 :tool-names (constantly #{})})
        priced {:model "venice:m" :total-usd 0.1 :prompt-tokens 10 :completion-tokens 1}
        priced2 {:model "venice:m" :total-usd 0.2 :prompt-tokens 20 :completion-tokens 2}
        unpriced {:model "venice:x" :prompt-tokens 5 :completion-tokens 1 :unpriced-calls 1}]
    (try
      (run-meter-over! meter "mx-multi" [priced priced2 priced])
      (run-meter-over! meter "mx-unpr" [unpriced unpriced unpriced])
      (is (= 2 (:agents @meter)) "both runs are tracked while they run")
      (meter [:loop/session-ended {:agent-id "mx-multi" :outcome :outcome/completed}])
      (meter [:loop/session-ended {:agent-id "mx-unpr" :outcome :outcome/completed}])
      (is (= 0 (:agents @meter)) "the run state is dropped at the session end")
      (let [req (last @seen)
            usd (get (first (points req "hive.cost.usd")) "asDouble")]
        (is (< (Math/abs (- 0.4 usd)) 1e-9) "0.1 + 0.2 + 0.1, not the running totals 0.1 + 0.3 + 0.4")
        (is (= 55.0 (hist-sum req "gen_ai.client.token.usage" #(= "input" (get % "gen_ai.token.type"))))
            "10 + 20 + 10 + 3 x 5 = 55, not the running totals (10 + 30 + 40 + 5 + 10 + 15 = 110)")
        (is (= 3 (int-sum req "hive.cost.unpriced_calls" (constantly true)))
            "one per unpriced turn, not 1 + 2 + 3")
        (let [run-in (first (filter #(= "input" (get (attrs %) "gen_ai.token.type"))
                                    (points req "hive.agent.run.token.usage")))]
          (is (= "2" (get run-in "count")) "one point per run")
          (is (= 55.0 (get run-in "sum")) "each run's whole input: 40 + 15")
          (is (= 40.0 (get run-in "max")) "the priced run's input is its turns summed")))
      (finally (.close ^java.io.Closeable meter)))))

;; ---------------------------------------------------------------------------
;; Closed sets and bucket counts, on the pure fold
;; ---------------------------------------------------------------------------

(defn- decision-record [decision text]
  {:agent-id "a" :tool "bash" :text text :decision decision})

(deftest verdicts-and-sources-outside-the-closed-sets-export-as-other
  ;; Kills M5 (a verdict passed through) and M4 (a rule id passed through),
  ;; and classes the #383 interrupted guard wait as interrupted, not
  ;; tool_error.
  (let [pts (fn [d text] (mx/tool-points (decision-record d text) #{"bash"}))
        attr-of (fn [ps inst k] (some #(when (= inst (:name %)) (get (:attrs %) k)) ps))
        odd (pts {:decision/verdict :maybe-later :decision/source :guard/rule-x
                  :decision/rule-id :guard/rule-x :decision/wait-ms 5} "ok")
        stray (pts {:decision/verdict :allow :decision/source :some-new-source :decision/wait-ms 5} "ok")
        intr (pts {:decision/verdict :unjudged :decision/source :interrupted :decision/wait-ms 7}
                  guard-gate/interrupted-text)]
    (is (= "other" (attr-of odd "hive.tool.calls" "hive.tool.decision.verdict")))
    (is (= "other" (attr-of odd "hive.tool.decision.wait" "hive.tool.decision.verdict")))
    (is (= "rule" (attr-of odd "hive.tool.decision.wait" "hive.tool.decision.source")))
    (is (= "other" (attr-of stray "hive.tool.decision.wait" "hive.tool.decision.source")))
    (is (= "interrupted" (attr-of intr "hive.tool.errors" "error.type")))
    (is (= "interrupted" (attr-of intr "hive.tool.decision.wait" "hive.tool.decision.source")))))

(deftest histogram-bucket-counts-follow-the-explicit-bounds
  ;; Kills M6 (every value in bucket 0) and an exclusive upper bound.
  (let [state (reduce #(mx/record-point %1 {:name "hive.tool.duration" :attrs {} :value %2} nil)
                      {:series {}} [0.005 0.01 0.25 1.5 1.5 100.0])
        req (mx/metrics-request state {:start-ns 1 :now-ns 2})
        dp (first (points req "hive.tool.duration"))
        counts (mapv parse-long (get dp "bucketCounts"))]
    (is (= 15 (count counts)) "14 bounds + the overflow bucket")
    (is (= 2 (counts 0)) "0.005 and 0.01: the upper bound is inclusive")
    (is (= 1 (counts 5)) "0.25 s in (0.16, 0.32]")
    (is (= 2 (counts 8)) "1.5 s in (1.28, 2.56]")
    (is (= 1 (counts 14)) "100 s past the last bound")
    (is (= "6" (get dp "count")))
    (is (= "{USD}" (get-in mx/instruments ["hive.cost.usd" :unit])))))

(deftest series-past-the-cap-fold-into-the-overflow-series
  ;; Kills: removing the cap in series-key (5 series, not 3).
  (let [state (reduce #(mx/record-point %1 {:name "hive.tool.calls" :value 1
                                            :attrs {"gen_ai.tool.name" (str "t" %2)}} 3)
                      {:series {}} (range 5))]
    (is (= 3 (count (:series state))))
    (is (= 3 (get-in state [:series ["hive.tool.calls" mx/overflow-attrs] :sum])))
    (is (= 64 (count (mx/label (apply str (repeat 200 "x"))))) "a long label is cut")
    (is (= "a_b" (mx/label "a b")))))

(deftest a-dead-collector-never-delays-a-tool-call-and-drops-are-counted
  ;; Kills: exporting on the caller's thread, or dropping without counting.
  ;; No wall-clock verdict: the collector HANGS on a latch that is only
  ;; released after the 50 calls returned, so a mutant exporting on the
  ;; caller's thread never returns, and the 60 s deref (generous on a loaded
  ;; host) answers ::blocked.
  (let [gate (promise)
        meter (mx/metrics-meter {:exporter (fn [_] (deref gate 120000 nil))
                                 :executor (otel/bounded-executor {:capacity 1})
                                 :interval-ms 0
                                 :tool-names (constantly #{"bash"})})
        rec {:agent-id "a" :tool "bash" :text "ok"}]
    (try
      (let [calls (future (dotimes [_ 50]
                            (observe/on-tool-result meter rec)
                            (mx/flush! meter))
                          ::returned)]
        (is (= ::returned (deref calls 60000 ::blocked)) "50 calls + flushes returned while the collector hangs")
        (is (pos? (get-in @meter [:export :dropped])) "the full queue dropped and counted")
        (is (= 1 (:series @meter))))
      (finally (deliver gate nil) (.close ^java.io.Closeable meter)))))

;; ---------------------------------------------------------------------------
;; Off by default; installed from the addon's seam
;; ---------------------------------------------------------------------------

(deftest metrics-are-off-unless-the-section-opts-in
  ;; Kills: treating a tracer-ON section as metrics-ON (no :metrics?).
  (try
    (doseq [cfg [nil {} (dissoc section :metrics?) (assoc section :enabled? false)
                 (assoc section :endpoint "http://c/otlp")]]
      (is (nil? (mx/install-from-config! {:config cfg :make-exporter (fn [_] (fn [_]))}))
          (pr-str cfg)))
    (is (= "http://collector:4318/v1/metrics" (:endpoint (mx/metrics-config section))))
    (is (= "http://m/x" (:endpoint (mx/metrics-config (assoc section :metrics-endpoint "http://m/x")))))
    (finally (mx/uninstall!))))

(deftest install-registers-on-both-seams-and-uninstall-removes-them
  (let [meter (install! (atom []))]
    (try
      (is (some #(identical? meter %) (observe/observers)) "the call-observer seam")
      (finally (mx/uninstall!)))
    (is (not-any? #(identical? meter %) (observe/observers)))
    (is (some? (resolve 'hive-agent.events.dispatch/observe!)))))

(deftest-contract-coverage metrics-contract-coverage
  {:paths  ["src/hive_agent/sixth_sense/otel/metrics.clj"]
   :exempt {}})
