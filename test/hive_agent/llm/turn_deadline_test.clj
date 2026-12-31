(ns hive-agent.llm.turn-deadline-test
  "BRIDGE-HANG F1: one LLM call, every retry inside it included, ends within
   one deadline with a classified error that names the model call. A slow
   call that answers inside the deadline is not cut."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.turn-deadline :as td]
            [hive-agent.loop.bb-agentic :as bb-agentic]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.rate-limit-park :as rl-park]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Pure policy
;; =============================================================================

(deftest resolve-deadline-ms-layers-call-over-host-over-default
  (is (= td/default-deadline-ms (td/resolve-deadline-ms nil nil)))
  (is (= 9000 (td/resolve-deadline-ms nil 9000)))
  (is (= 500 (td/resolve-deadline-ms 500 9000)) "the call's own deadline wins")
  (testing "unbounded stays reachable, but has to be asked for"
    (is (nil? (td/resolve-deadline-ms 0 9000)))
    (is (nil? (td/resolve-deadline-ms nil -1)))))

(deftest the-default-sits-below-the-stall-watch
  (is (< td/default-deadline-ms 300000)
      "the ling hears the error before the coordinator reads it as blocked"))

(deftest an-expired-call-is-a-timeout-that-names-the-model
  (let [d (td/expired-detail {:provider :venice :model "qwen-4-max" :attempts 1
                              :elapsed-ms 270004 :deadline-ms 270000
                              :last-error nil})]
    (is (= :llm/turn-deadline (:reason d)))
    (is (= :llm (:phase d)))
    (is (= :timeout (:error/type d)))
    (is (= :overloaded (:recovery/rail d)))
    (is (true? (:recovery/exhausted d)))
    (is (= [:venice "qwen-4-max" 1] [(:provider d) (:model d) (:attempts d)]))
    (is (re-find #"LLM call venice/qwen-4-max" (:message d)))
    (is (re-find #"not on a tool" (:message d)))
    (is (bb-agentic/terminal-call-failure? {:error d})
        "the run's exit handles it at once instead of starting another turn")
    (is (= :fail (:decision (rl-park/decide d {:exhausted? true} 0))))))

(deftest time-spent-in-the-chat-point-recorder-is-not-blamed-on-the-model
  (let [facts {:provider :anthropic :model "claude-opus-5-5" :attempts 1
               :elapsed-ms 270000 :deadline-ms 270000}]
    (testing "most of the call's time went to append-messages!: the recorder is named"
      (let [d (td/expired-detail (assoc facts :recorder-ms 250000))]
        (is (re-find #"chat-point recorder" (:message d)))
        (is (re-find #"store lock" (:message d)))
        (is (not (re-find #"waiting on the model" (:message d))))
        (is (= :llm/turn-deadline (:reason d)) "the rail the run's exit handles is unchanged")))
    (testing "a recorder that took a small share, or none, leaves the model blamed"
      (is (re-find #"waiting on the model" (:message (td/expired-detail (assoc facts :recorder-ms 1000)))))
      (is (re-find #"waiting on the model" (:message (td/expired-detail facts))))
      (is (re-find #"waiting on the model" (:message (td/expired-detail (assoc facts :recorder-ms 0))))))
    (testing "the threshold is half the elapsed time"
      (is (td/recorder-blamed? {:recorder-ms 135000 :elapsed-ms 270000}))
      (is (not (td/recorder-blamed? {:recorder-ms 134999 :elapsed-ms 270000}))))))

(deftest a-stall-in-the-recorder-reads-as-the-recorder-not-the-llm-call
  (let [words (requiring-resolve 'hive-agent.loop.bb-agentic/phase-words)]
    (is (re-find #"chat-point recorder" (words {:phase :recorder :turn 3})))
    (is (not (re-find #"LLM call" (words {:phase :recorder :turn 3}))))))

(deftest a-rate-limit-before-the-deadline-stays-a-rate-limit
  (let [d (td/expired-detail {:provider :openrouter :model "m" :attempts 3
                              :elapsed-ms 1000 :deadline-ms 1000
                              :last-error {:status 429 :recovery/class :rate-limited
                                           :retry-after-ms 600000}})]
    (is (= :rate-limited (:recovery/rail d)))
    (is (= 429 (:status d)))
    (is (rl-park/rate-limited? d))
    (is (= :park (:decision (rl-park/decide d {:exhausted? true} 0)))
        "so the run parks until the quota resets")))

;; =============================================================================
;; Boundary: chat-with-retry! over an injected provider port
;; =============================================================================

(defn- never-answers
  "A provider whose call blocks until interrupted. `interrupted` is delivered
   when the deadline cancels the worker."
  [calls interrupted]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (swap! calls inc)
      (try @(promise)
           (catch InterruptedException e
             (deliver interrupted true)
             (throw e))))
    (chat-completion-stream [_ _] (throw (ex-info "no stream" {})))))

(defn- answers-after
  [ms]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (Thread/sleep (long ms))
      {:role "assistant" :content "slow but fine"})
    (chat-completion-stream [_ _] (throw (ex-info "no stream" {})))))

(defn- rate-limited-forever
  [calls]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (swap! calls inc)
      (throw (ex-info "HTTP 429 rate limited" {:status 429 :body "rate limited"})))
    (chat-completion-stream [_ _] (throw (ex-info "no stream" {})))))

(def ^:private params {:provider :venice :model "qwen-4-max" :messages []})

(defn- call! [provider opts]
  (let [t0 (System/nanoTime)
        res (bb-provider/chat-with-retry!
             provider params (merge {:agent-id "t" :credential-source nil} opts))]
    [res (quot (- (System/nanoTime) t0) 1000000)]))

(deftest a-call-that-never-answers-ends-inside-the-deadline
  (let [calls (atom 0)
        interrupted (promise)
        [res ms] (call! (never-answers calls interrupted) {:llm-deadline-ms 400 :max-retries 0})]
    (is (r/err? res))
    (is (< ms 3000) (str "released after " ms " ms"))
    (is (>= ms 400) "and not before the deadline")
    (let [e (dissoc res :ok)]
      (is (= :llm/turn-deadline (:reason e)))
      (is (= :llm (:phase e)))
      (is (= :timeout (:error/type e)))
      (is (= :venice (:provider e)))
      (is (= "qwen-4-max" (:model e)))
      (is (= 1 (:attempts e)))
      (is (bb-agentic/terminal-call-failure? {:error e})))
    (is (true? (deref interrupted 2000 false)) "the hung worker is cancelled")
    (Thread/sleep 100)
    (is (= 1 @calls) "and starts no further attempt")))

(deftest a-slow-call-that-answers-is-not-cut
  (let [[res ms] (call! (answers-after 300) {:llm-deadline-ms 3000})]
    (is (r/ok? res))
    (is (= "slow but fine" (:content (:ok res))))
    (is (>= ms 300))))

(deftest nested-retries-are-inside-the-one-deadline
  (testing "a 429 the railway keeps retrying ends at the deadline as a rate limit"
    (let [calls (atom 0)
          [res ms] (call! (rate-limited-forever calls)
                          {:llm-deadline-ms 600
                           :max-retries 50
                           :sleep-fn (fn [_] (Thread/sleep 100))})
          e (dissoc res :ok)]
      (is (r/err? res))
      (is (< ms 3000) (str "released after " ms " ms"))
      (is (> @calls 1) "retries ran inside the deadline")
      (is (= :llm/turn-deadline (:reason e)))
      (is (= :rate-limited (:recovery/rail e)))
      (is (= :park (:decision (rl-park/decide e {:exhausted? true} 0)))))))

(deftest a-non-positive-deadline-keeps-the-old-unbounded-path
  (let [[res _] (call! (answers-after 10) {:llm-deadline-ms 0})]
    (is (r/ok? res))))
