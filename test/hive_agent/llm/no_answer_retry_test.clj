(ns hive-agent.llm.no-answer-retry-test
  "an earlier bug report: a model call without an answer ended the ling
   at its first attempt, because a spawn that named no llm_retries got none for
   this failure. The call is now tried again until its retries or the shared
   limit of one call are used up, a stream that still delivers is not cut, and
   a turn is recorded once whatever stalled on the way to it."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.chatgpt :as chatgpt]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.request-fsm :as request-fsm]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.observe :as observe]
            [hive-dsl.result :as r]
            [hive-agent.loop.bb-agentic :as bb-agentic]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.time-budget :as tb]
            [clojure.string :as str])
  (:import [java.io PipedInputStream PipedOutputStream]))

(defn- provider-of
  "A provider answering each call with (F n), n the 1-based call number."
  [calls f]
  (reify proto/ILLMProvider
    (chat-completion [_ _] (f (swap! calls inc)))
    (chat-completion-stream [_ _] (throw (ex-info "no stream" {})))))

(defn- hang! [] @(promise))

(def ^:private params {:provider :venice :model "qwen-4-max" :messages []})

(def ^:private quick
  {:agent-id "t" :credential-source nil :llm-deadline-ms 60 :sleep-fn (fn [_] nil)})

(defn- call! [provider opts]
  (bb-provider/chat-with-retry! provider params (merge quick opts)))

;; ------------------------------------------------------------ the default

(deftest a-call-that-stalls-once-is-tried-again-when-nobody-named-retries
  (let [calls (atom 0)
        res   (call! (provider-of calls #(if (= 1 %) (hang!) {:role "assistant" :content "here"})) {})]
    (is (= "here" (:content (:ok res))))
    (is (= 2 @calls))))

(deftest an-explicit-zero-stays-zero
  (let [calls (atom 0)
        res   (call! (provider-of calls (fn [_] (hang!))) {:max-retries 0})]
    (is (= :llm/turn-deadline (:reason res)))
    (is (= 1 @calls))))

;; ------------------------------------------------- how a silent call ends

(deftest a-call-that-never-answers-ends-on-its-retries-and-says-so
  (let [calls (atom 0)
        res   (call! (provider-of calls (fn [_] (hang!))) {:max-retries 2})]
    (is (= 3 @calls (:attempts res)) "every window's attempts are counted")
    (is (= :retries (:ended-by res)))
    (is (>= (:elapsed-ms res) 180) "the time of the whole call, not of its last window")
    (is (re-find #"3 attempt\(s\)" (:message res)))
    (is (re-find (re-pattern (str (:elapsed-ms res) " ms")) (:message res)))
    (is (re-find #"2 of 2 retries" (:message res)))
    (is (re-find #"not on a tool" (:message res)))))

(deftest a-call-that-never-answers-ends-on-the-shared-limit-and-says-so
  (let [calls (atom 0)
        res   (call! (provider-of calls (fn [_] (hang!))) {:max-retries 50 :llm-call-limit-ms 200})]
    (is (= 2 @calls) "60 ms, 120 ms, then less than one window is left of 200")
    (is (= :call-limit (:ended-by res)))
    (is (re-find #"limit of one call, 200 ms" (:message res)))))

;; ------------------------------------------------------ the run's clock

(deftest no-new-try-starts-once-the-run-is-out-of-time
  (let [calls (atom 0)
        res   (call! (provider-of calls (fn [_] (hang!)))
                     {:max-retries 3 :run-lapsed-fn (constantly true)})]
    (is (= 1 @calls))
    (is (= :run-clock (:ended-by res)))
    (is (re-find #"time budget" (:message res)))))

(deftest the-kernel-hands-its-clock-to-the-call
  (let [now    (atom 0)
        seen   (atom [])
        llm-fn (fn [_ state]
                 (let [lapsed? (:time/lapsed-fn state)]
                   (swap! seen conj [(lapsed?) (do (swap! now + 2000) (lapsed?))])
                   {:content "done"}))]
    (bb-ling/run-bb-ling {:task "t" :llm-fn llm-fn :time-budget-ms 1000 :clock #(deref now)})
    (is (= [false true] (first @seen)))))

(defn- run-on-clock
  "Run a ling with a time budget of 1000 ms on a fake clock over SCRIPT, one
   {:at ms :does k} per provider call: the clock is set to :at, then the call
   hangs (:hang), calls a tool (:tool) or answers its :does as text. Answers
   {:result :calls :asked}, :asked the message texts of each request."
  [script opts]
  (let [now      (atom 0)
        calls    (atom 0)
        asked    (atom [])
        provider (reify proto/ILLMProvider
                   (chat-completion [_ request]
                     (let [{:keys [at does]} (nth script (dec (swap! calls inc)))]
                       (swap! asked conj (mapv (comp str :content) (:messages request)))
                       (reset! now at)
                       (case does
                         :hang (hang!)
                         :tool {:role "assistant" :content ""
                                :tool_calls [{:id (str "c" at) :type "function"
                                              :function {:name "noop" :arguments "{}"}}]}
                         {:role "assistant" :content does})))
                   (chat-completion-stream [_ _] (throw (ex-info "no stream" {}))))
        llm-fn   (bb-provider/provider->llm-fn
                  provider {:model "m" :provider :venice}
                  (fn [tcs] (mapv (fn [tc] {:role "tool" :tool_call_id (:id tc) :content "ok"}) tcs))
                  (merge quick opts))
        ling     (bb-agentic/make-bb-agentic-loop
                  {:agent-id (str "clock-" (random-uuid)) :task "t" :chat-points? false :stall-ms 0
                   :time-budget-ms 1000 :clock #(deref now) :llm-fn llm-fn
                   :shout-fn (fn [_ _ _] nil) :tree-fn (constantly nil)})]
    (agentic/start! ling {})
    {:result (agentic/collect-response! ling {:timeout-ms 10000})
     :calls  @calls
     :asked  @asked}))

(deftest a-wrap-up-call-that-stalls-once-still-gives-the-report
  (let [{:keys [result calls]} (run-on-clock [{:at 1100 :does :tool}
                                              {:at 1200 :does :hang}
                                              {:at 1300 :does "REPORT: half done"}]
                                             {:max-retries 3})]
    (is (= 3 calls) "the wrap-up is tried again although the clock is out")
    (is (= :outcome/time-budget (:outcome-variant result)))
    (is (str/starts-with? (str (:result result)) "REPORT: half done"))))

(deftest a-run-whose-clock-runs-out-in-a-silent-call-gets-its-wrap-up-call
  (doseq [retries [0 3]]
    (testing (str "llm_retries " retries)
      (let [{:keys [result calls asked]} (run-on-clock [{:at 850 :does :tool}
                                                        {:at 1100 :does :hang}
                                                        {:at 1200 :does "REPORT: half done"}]
                                                       {:max-retries retries})]
        (is (= 3 calls) "the silent call is not tried again, the wrap-up call is made")
        (is (= :outcome/time-budget (:outcome-variant result)))
        (is (str/starts-with? (str (:result result)) "REPORT: half done"))
        (is (= tb/wrap-up-notice (peek (peek asked))))
        (is (some #(str/starts-with? % "Wall clock: ") (peek asked))
            "what the silent call was to tell the model is told now")))))

;; ---------------------------------------------------- a stream that lives

(def ^:private chatgpt-provider
  (chatgpt/make-provider
   {:access-fn (constantly {:token "test-token" :account-id "test-account"})
    :on-401    (fn [] nil)}))

(defn- drip
  "An SSE body delivering LINES, GAP-MS before each, then silence when
   STALL? else EOF."
  [lines gap-ms stall?]
  (let [in  (PipedInputStream. 65536)
        out (PipedOutputStream. in)]
    (future
      (try
        (doseq [^String l lines]
          (Thread/sleep (long gap-ms))
          (.write out (.getBytes (str l "\n\n") "UTF-8"))
          (.flush out))
        (when stall? (Thread/sleep 3000))
        (.close out)
        (catch Exception _ nil)))
    in))

(defn- text-event [s]
  (str "data: {\"type\":\"response.output_text.delta\",\"delta\":\"" s "\"}"))

(def ^:private done-event "data: {\"type\":\"response.completed\",\"response\":{\"output\":[]}}")

(defn- stream-call! [posts body-fn opts]
  (binding [request-fsm/*http-post* (fn [_ _]
                                      {:status 200 :headers {} :body (body-fn (swap! posts inc))})]
    (bb-provider/chat-with-retry!
     chatgpt-provider
     {:provider :chatgpt :model "gpt-6-sol" :messages [{:role "user" :content "q"}]}
     (merge quick {:llm-deadline-ms 400 :max-retries 0} opts))))

(deftest a-stream-that-still-delivers-is-not-cut-at-the-bound
  (let [posts (atom 0)
        t0    (System/nanoTime)
        res   (stream-call! posts
                            (fn [_] (drip (conj (mapv text-event ["a" "b" "c" "d" "e" "f"]) done-event) 150 false))
                            {})]
    (is (= "abcdef" (:content (:ok res))))
    (is (= 1 @posts))
    (is (> (quot (- (System/nanoTime) t0) 1000000) 400) "it ran past the bound")))

(deftest a-stream-that-falls-silent-is-ended-one-bound-after-its-last-event
  (let [posts (atom 0)
        res   (stream-call! posts (fn [_] (drip (mapv text-event ["a" "b" "c"]) 150 true)) {})]
    (is (= :llm/turn-deadline (:reason res)))
    (is (<= 800 (:elapsed-ms res) 2500))))

(deftest a-keepalive-is-not-a-sign-of-life
  (let [res (stream-call! (atom 0) (fn [_] (drip (repeat 12 ": ping") 100 false)) {})]
    (is (= :llm/turn-deadline (:reason res)))
    (is (< (:elapsed-ms res) 1000))))

(deftest an-event-the-codec-does-not-know-is-not-a-sign-of-life
  (let [res (stream-call! (atom 0)
                          (fn [_] (drip (repeat 12 "data: {\"type\":\"keepalive\"}") 100 false)) {})]
    (is (= :llm/turn-deadline (:reason res)))
    (is (< (:elapsed-ms res) 1000))))

(deftest a-stream-that-stalls-is-replaced-not-joined
  (let [res (stream-call! (atom 0)
                          (fn [n] (if (= 1 n)
                                    (drip [(text-event "lost ")] 10 true)
                                    (drip [(text-event "whole") done-event] 10 false)))
                          {:max-retries 1})]
    (is (= "whole" (:content (:ok res))) "nothing of the abandoned stream is in the answer")))

(deftest live-attempts-do-not-outrun-the-limit-of-one-call
  (testing "each attempt streams for 300 ms, then breaks: none is silent, yet the limit holds"
    (let [posts (atom 0)
          res   (stream-call! posts (fn [_] (drip [(text-event "a") (text-event "b")] 150 false))
                              {:max-retries 50 :llm-call-limit-ms 500})]
      (is (r/err? res))
      (is (= :call-limit (:ended-by res)))
      (is (not (contains? res :over-limit?)))
      (is (= 2 @posts) "the railway alone would have asked a third time"))))

;; ------------------------------------------------- nothing happens twice

(defn- deaf-hang!
  "A blocked socket read that is deaf to the interrupt which ends its window: it
   answers MS after that. So the answer is late however slow the host is."
  [ms answer]
  (try @(promise) (catch InterruptedException _ nil))
  (Thread/sleep (long ms))
  answer)

(deftest a-late-answer-reaches-nobody
  (let [seen  (atom [])
        calls (atom 0)]
    (observe/register! ::late (reify observe/ICallObserver
                                (on-llm-call [_ c] (when (= "late-t" (:agent-id c)) (swap! seen conj c)))
                                (on-tool-result [_ _] nil)))
    (try
      (let [res (call! (provider-of calls #(if (= 1 %)
                                             (deaf-hang! 200 {:role "assistant" :content "late" :model "late"})
                                             {:role "assistant" :content "second" :model "second"}))
                       {:agent-id "late-t" :max-retries 1})]
        (is (= "second" (:content (:ok res))))
        (Thread/sleep 300)
        (is (= ["second"] (mapv :model-served @seen)) "the abandoned call's answer is dropped")
        (is (= [2] (mapv :attempt @seen)) "attempts are numbered over the whole call"))
      (finally (observe/unregister! ::late)))))

(deftest an-answer-the-observers-were-told-of-is-the-answer
  (testing "the window closes while the observers are being told of its answer"
    (let [seen     (atom [])
          calls    (atom 0)
          returned (promise)]
      (observe/register! ::edge (reify observe/ICallObserver
                                  (on-llm-call [_ c]
                                    (when (= "edge-t" (:agent-id c))
                                      (swap! seen conj (:model-served c))
                                      (when (= "1" (:model-served c)) (deref returned 5000 nil))))
                                  (on-tool-result [_ _] nil)))
      (try
        (let [res (call! (provider-of calls (fn [n] {:role "assistant" :content (str n) :model (str n)}))
                         {:agent-id "edge-t" :max-retries 1})]
          (deliver returned true)
          (is (= "1" (:content (:ok res))))
          (is (= ["1"] @seen)))
        (finally (observe/unregister! ::edge))))))

(defn- run-script
  "Drive provider->llm-fn over SCRIPT, one {:stalls n :deaf? b :tool? b} per
   turn: n calls that give no answer, then the answer. Answers what the model,
   the tools and the recorder saw."
  [script]
  (let [plan     (vec (mapcat (fn [i {:keys [stalls deaf? tool?]}]
                                (concat (repeat stalls {:stall (if deaf? :deaf :hang) :i i})
                                        [{:i i :tool? tool?}]))
                              (range) script))
        calls    (atom 0)
        ran      (atom [])
        recorded (atom [])
        answer   (fn [{:keys [i tool?]} text]
                   (cond-> {:role "assistant" :content (str text i)}
                     tool? (assoc :tool_calls [{:id (str "c" i) :type "function"
                                                :function {:name "touch" :arguments "{}"}}])))
        provider (provider-of calls (fn [n]
                                      (let [{:keys [stall] :as p} (nth plan (dec n))]
                                        (case stall
                                          :hang (hang!)
                                          :deaf (deaf-hang! 5 (answer (assoc p :tool? true) "late"))
                                          (answer p "turn")))))
        llm-fn   (bb-provider/provider->llm-fn
                  provider {:model "m" :provider :venice}
                  (fn [tcs]
                    (swap! ran into (map :id tcs))
                    (mapv (fn [tc] {:role "tool" :tool_call_id (:id tc) :content "ok"}) tcs))
                  (assoc quick :llm-deadline-ms 20 :max-retries 3
                         :on-history (fn [h turn] (swap! recorded conj [turn h]))))]
    (doseq [t (range (count script))]
      (llm-fn {} {:turn t :task "go"}))
    {:ran @ran :recorded @recorded}))

(def ^:private gen-script
  (gen/vector (gen/hash-map :stalls (gen/choose 0 2) :deaf? gen/boolean :tool? gen/boolean) 1 4))

(deftest the-history-holds-each-turn-once
  (let [res (tc/quick-check
             25
             (prop/for-all [script gen-script]
               (let [{:keys [ran recorded]} (run-script script)
                     n     (count script)
                     tools (keep-indexed (fn [i s] (when (:tool? s) (str "c" i))) script)
                     hist  (second (peek recorded))
                     says  (map :content (filter #(= "assistant" (:role %)) hist))]
                 (and (= (map #(str "turn" %) (range n)) says)
                      (= tools ran)
                      (= tools (keep :tool_call_id hist))
                      (= (range 1 (inc n)) (map first recorded))))))]
    (is (true? (:pass? res)) (pr-str (select-keys res [:seed :shrunk])))))
