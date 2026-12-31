(ns hive-agent.llm.spawn-llm-errors-test
  "Frictions (llm_retries never retried a no-answer
   timeout), (no 402/403 preflight at spawn) and
   (a provider 400 dropped its body; resuming a
   0-turn run threw \"no chat point there\")."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.llm.entitlement-ledger :as ent]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.rate-limit-ledger :as rl]
            [hive-agent.llm.request-fsm :as fsm]
            [hive-agent.loop.bb-agentic :as bb-agentic]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.spawn-route :as spawn-route]
            [hive-agent.provider.vendors :as vendors]
            [hive-dsl.result :as r]
            [hive-spi.agent.spawn-route :as sr]))

(use-fixtures :each (fn [t] (ent/clear!) (rl/clear!) (try (t) (finally (ent/clear!) (rl/clear!)))))

;; ---------------------------------------------------------------- timeouts

(defn- hangs-then
  "A provider whose first HANGS calls never answer, then answers."
  [hangs calls]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (if (<= (swap! calls inc) hangs)
        (try @(promise) (catch InterruptedException e (throw e)))
        {:role "assistant" :content "recovered"}))
    (chat-completion-stream [_ _] (throw (ex-info "no stream" {})))))

(def ^:private params {:provider :venice :model "qwen-4-max" :messages []})

(defn- call! [provider opts]
  (bb-provider/chat-with-retry!
   provider params (merge {:agent-id "t" :credential-source nil :llm-deadline-ms 150
                           :sleep-fn (fn [_] nil)}
                          opts)))

(deftest a-no-answer-timeout-is-retried-under-llm-retries
  (let [calls (atom 0)
        res   (call! (hangs-then 2 calls) {:max-retries 3})]
    (is (r/ok? res))
    (is (= "recovered" (:content (:ok res))))
    (is (= 3 @calls) "two timed-out windows, then the answer")))

(deftest timeout-retries-are-bounded-by-llm-retries
  (let [calls (atom 0)
        res   (call! (hangs-then 100 calls) {:max-retries 2})]
    (is (r/err? res))
    (is (= 3 @calls) "the first window plus two retries")
    (is (= :llm/turn-deadline (:reason res)))
    (is (= 2 (:timeout-retries res)))
    (is (true? (:recovery/exhausted res)) "the run still ends on it once the retries are spent")
    (is (bb-agentic/terminal-call-failure? {:error res}))))

(deftest unnamed-llm-retries-are-the-schema-default
  (let [calls (atom 0)
        res   (call! (hangs-then 100 calls) {:llm-deadline-ms 50 :llm-call-limit-ms 60000})]
    (is (r/err? res))
    (is (= 4 @calls) "the first window plus three retries")
    (is (= 3 (:timeout-retries res)))))

(deftest however-many-retries-one-call-has-one-limit
  (let [calls (atom 0)
        told  (atom [])
        t0    (System/nanoTime)
        res   (call! (hangs-then 100 calls) {:max-retries 50 :llm-deadline-ms 100 :llm-call-limit-ms 500
                                             :progress-fn #(swap! told conj %)})]
    (is (= :llm/turn-deadline (:reason res)))
    (is (<= 2 @calls 3) "100 ms, 200 ms, then what is left of 500")
    (is (< (quot (- (System/nanoTime) t0) 1000000) 3000))
    (is (= (dec @calls) (count @told)) "each new window is announced")
    (is (= :llm/no-answer (:reason (first @told))))))

(deftest a-slow-reply-gets-a-longer-window-instead-of-the-same-one-again
  (let [slow (reify proto/ILLMProvider
               (chat-completion [_ _] (Thread/sleep 700) {:role "assistant" :content "long file"})
               (chat-completion-stream [_ _] (throw (ex-info "no stream" {}))))]
    (is (= "long file" (:content (:ok (call! slow {:max-retries 3 :llm-deadline-ms 500})))))))

;; ------------------------------------------------- 402/403 preflight

(defn- rejects [status body calls]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (swap! calls inc)
      (throw (ex-info (str "venice API error: " status) {:status status :body body})))
    (chat-completion-stream [_ _] (throw (ex-info "no stream" {})))))

(def ^:private env
  {:table vendors/seed-table
   :catalog (cat/catalog {:table vendors/seed-table
                          :subscriptions {:providers {:claude {} :codex {} :kimi {} :agy {}}}
                          :key-vendors [:anthropic :openai :moonshot :gemini-openai-shim
                                        :openrouter :venice :groq]
                          :direct-oauth-providers #{:anthropic :chatgpt :kimi :gemini}})
   :key-of (fn [_] "k")
   :fallbacks (constantly nil)
   :default-model (constantly nil)
   :default-request {:provider :anthropic}})

(deftest a-402-fails-fast-and-the-next-spawn-is-refused-with-the-provider-body
  (let [calls (atom 0)
        body  "{\"error\":{\"message\":\"Insufficient USD or Diem balance\"}}"
        res   (call! (rejects 402 body calls) {:max-retries 3 :llm-deadline-ms 10000})
        router (spawn-route/make-router env)]
    (is (r/err? res))
    (is (= 1 @calls) "an entitlement error is never retried")
    (testing "the next spawn onto that provider is refused up front"
      (let [refusal (sr/preflight router "venice")]
        (is (= :spawn-route/no-entitlement (:error refusal)))
        (is (re-find #"402" (:message refusal)))
        (is (re-find #"Insufficient USD or Diem balance" (:message refusal)))))
    (testing "another provider is unaffected"
      (is (nil? (sr/preflight router "anthropic"))))
    (testing "a later success clears the hold"
      (is (r/ok? (call! (hangs-then 0 (atom 0)) {:llm-deadline-ms 10000})))
      (is (nil? (sr/preflight router "venice"))))))

(deftest a-403-is-recorded-and-the-hold-lapses
  (let [calls (atom 0)
        t0    1000000]
    (binding [ent/*now* (fn [] t0)]
      (call! (rejects 403 "Your current subscription does not have access" calls)
             {:llm-deadline-ms 10000})
      (is (= 403 (:status (ent/current-verdict :venice))))
      (is (re-find #"does not have access"
                   (:message (sr/preflight (spawn-route/make-router env) "venice")))))
    (binding [ent/*now* (fn [] (+ t0 ent/default-hold-ms 1))]
      (is (nil? (ent/current-verdict :venice))))))

(deftest only-402-and-403-are-entitlement-errors
  (is (ent/entitlement-error? {:status 402}))
  (is (ent/entitlement-error? {:evidence {:status 403}}))
  (is (not (ent/entitlement-error? {:status 400})))
  (is (not (ent/entitlement-error? {:status 429})))
  (is (not (ent/entitlement-error? nil))))

;; ------------------------------------------------------------- 400 body

(defn- response [status body]
  {:status status :headers {} :body (java.io.ByteArrayInputStream. (.getBytes ^String body "UTF-8"))})

(deftest a-streamed-400-keeps-its-body
  (let [body "{\"error\":{\"message\":\"model gpt-5.5 is not supported\"}}"
        e    (try (binding [fsm/*http-post* (fn [_ _] (response 400 body))]
                    (fsm/do-request {} {} true {:url "https://x.test/v1" :label "ChatGPT" :sleep-fn (fn [_])}))
                  nil
                  (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e))
    (is (re-find #"ChatGPT API error: 400" (ex-message e)))
    (is (re-find #"model gpt-5.5 is not supported" (ex-message e)) "the provider's message is in the error")
    (is (= body (:body (ex-data e))) "and the body rides on the data")))

(deftest a-400-without-a-readable-body-keeps-the-stream-marker
  (let [e (try (binding [fsm/*http-post* (fn [_ _] (response 400 ""))]
                 (fsm/do-request {} {} true {:url "https://x.test/v1" :label "ChatGPT" :sleep-fn (fn [_])}))
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= "ChatGPT API error: 400" (ex-message e)))
    (is (= "<stream>" (:body (ex-data e))))))

;; ------------------------------------------------------- 0-turn resume

(deftest resuming-a-run-with-no-messages-falls-back-to-its-task
  (let [store (cp/memory-store)]
    (cp/put-run! store {:run/id "dead" :run/task "review the diff" :run/meta {}})
    (testing "the setup starts over from the recorded task instead of throwing"
      (let [plan (bb-agentic/chat-point-setup {:chat-point-store store
                                               :resume {:run-id "dead"}})]
        (is (= "review the diff" (:resume-task plan)))
        (is (empty? (:seed-history plan)))
        (is (= 0 (:start-turn plan)))))
    (testing "an unknown run stays an error"
      (is (thrown? clojure.lang.ExceptionInfo
                   (bb-agentic/chat-point-setup {:chat-point-store store
                                                 :resume {:run-id "nope"}}))))
    (testing "a run with messages still resumes from its chat point"
      (cp/put-run! store {:run/id "live" :run/task "t" :run/meta {}})
      (cp/append-messages! store "live" (cp/stamp 0 1 [{:role "user" :content "t"}
                                                       {:role "assistant" :content "done"}]))
      (let [plan (bb-agentic/chat-point-setup {:chat-point-store store :resume {:run-id "live"}})]
        (is (nil? (:resume-task plan)))
        (is (seq (:seed-history plan)))))
    (testing "an explicit point on an empty run stays strict"
      (is (thrown? clojure.lang.ExceptionInfo
                   (bb-agentic/chat-point-setup {:chat-point-store store
                                                 :resume {:run-id "dead" :at {:seq 3}}}))))))
