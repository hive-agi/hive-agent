(ns hive-agent.llm.model-rejection-test
  "A provider's 400 or 404 ends the call with an error that names the model
   sent, the provider, the name requested and the provider's configured
   models. Stubbed HTTP, no network."
  (:require [clj-http.lite.client :as http]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.chatgpt :as chatgpt]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.provider.collect :as collect]
            [hive-agent.llm.request-fsm :as request-fsm]
            [hive-agent.llm.resilience :as resilience]
            [hive-agent.llm.router :as router]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.provider.ling-route :as lr]
            [hive-dsl.result :as r]))

(defn- call!
  "One railway-wrapped call to PROVIDER with PARAMS and extra OPTS, no sleep,
   no deadline thread, no credential reload. Answers the Err detail or the Ok."
  [provider params opts]
  (let [res (bb-provider/chat-with-retry!
             provider (merge {:messages [{:role "user" :content "q"}]} params)
             (merge {:agent-id "model-rejection-test" :llm-deadline-ms 0
                     :credential-source nil :sleep-fn (fn [_])}
                    opts))]
    (if (r/err? res) res (:ok res))))

(defn- no-configured-models [f]
  (with-redefs [resilience/configured-models (constantly nil)] (f)))

(defn- answering-404 [body]
  (fn [_url _opts]
    {:status 404 :headers {}
     :body (java.io.ByteArrayInputStream. (.getBytes ^String body "UTF-8"))}))

(deftest a-chatgpt-404-names-the-model-sent-the-provider-and-the-name-requested
  (with-redefs [resilience/configured-models (constantly nil)]
    (binding [request-fsm/*http-post* (answering-404 "{\"detail\":\"Model not found\"}")]
      (let [provider (chatgpt/make-provider {:access-fn (fn [] {:token "t" :account-id "a"})
                                             :on-401 (fn [])})
            err (call! provider {:model "chatgpt:gpt-9-nope"}
                       {:available-models ["gpt-6-sol" "gpt-6.2-sol"]})]
        (is (= 404 (:status err)))
        (is (= :permanent (:recovery/rail err)) "a 404 stays terminal")
        (is (= "gpt-9-nope" (:model/sent err)))
        (is (= :chatgpt (:model/provider err)))
        (is (= "chatgpt:gpt-9-nope" (:model/requested err)))
        (is (= ["gpt-6-sol" "gpt-6.2-sol"] (:model/available err)))
        (is (str/includes? (:message err) "ChatGPT API error: 404"))
        (is (str/includes? (:message err) "model \"gpt-9-nope\" sent to provider chatgpt"))
        (is (str/includes? (:message err) "(requested \"chatgpt:gpt-9-nope\")"))
        (is (str/includes? (:message err) "configured models for chatgpt: gpt-6-sol, gpt-6.2-sol"))
        (is (not (str/includes? (:message err) "Bearer")) "no auth header in the message")))))

(deftest an-openai-compatible-404-names-the-model-and-provider
  (with-redefs [collect/config-providers (constantly {})
                resilience/configured-models (constantly nil)
                http/post (fn [_url _opts]
                            {:status 404
                             :body "{\"error\":{\"message\":\"model not found\"}}"})]
    (testing "the requested name is left out when it is the id sent"
      (let [err (call! (router/->OpenAICompatProvider)
                       {:provider :venice :model "nope-9" :api-key "k-secret"} {})]
        (is (= 404 (:status err)))
        (is (= "nope-9" (:model/sent err)))
        (is (= :venice (:model/provider err)))
        (is (not (contains? err :model/requested)))
        (is (str/includes? (:message err) "venice API error: 404: model not found"))
        (is (str/includes? (:message err) "model \"nope-9\" sent to provider venice"))
        (is (not (str/includes? (:message err) "requested")))
        (is (not (str/includes? (:message err) "k-secret")) "no key in the message")))
    (testing "an alias the spawn resolved is named as requested"
      (let [err (call! (router/->OpenAICompatProvider)
                       {:provider :venice :model "nope-9" :api-key "k"}
                       {:requested-model "deepseek"})]
        (is (= "deepseek" (:model/requested err)))
        (is (str/includes? (:message err) "(requested \"deepseek\")"))))))

(deftest a-400-on-the-malformed-rail-names-the-model-too
  (no-configured-models
   #(let [provider (reify proto/ILLMProvider
                     (chat-completion [_ _] (throw (ex-info "x API error: 400" {:status 400})))
                     (chat-completion-stream [_ _] nil))
          err (call! provider {:provider :venice :model "venice:bad"} {})]
      (is (= :malformed (:recovery/rail err)))
      (is (= "bad" (:model/sent err)))
      (is (= :venice (:model/provider err)))
      (is (str/includes? (:message err) "model \"bad\" sent to provider venice")))))

(deftest the-configured-model-list-is-capped
  (let [names (mapv #(str "m" %) (range 20))
        rej (resilience/model-rejection {:status 404}
                                        {:model "x" :provider :venice
                                         :available-models names :providers #{:venice}})
        line (resilience/model-rejection-line rej)]
    (is (= resilience/max-listed-models (count (:model/available rej))))
    (is (= 12 (count (:model/available rej))))
    (is (= 8 (:model/available-more rej)))
    (is (str/includes? line "m11 (+8 more)"))
    (is (not (str/includes? line "m12")))))

(defn- counting-provider [status calls]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (swap! calls inc)
      (throw (ex-info (str "x API error: " status) {:status status})))
    (chat-completion-stream [_ _] nil)))

(deftest transient-rails-are-classified-and-retried-as-before
  (no-configured-models
   #(doseq [[status rail] [[429 :rate-limited] [503 :overloaded] [500 :overloaded]]]
      (let [calls (atom 0)
            err (call! (counting-provider status calls)
                       {:provider :venice :model "m"} {:max-retries 2})]
        (is (= rail (:recovery/rail err)) (str status))
        (is (= 3 @calls) (str status " is retried within its budget"))
        (is (true? (:recovery/exhausted err)))
        (is (not (contains? err :model/sent)) (str status " is not a model rejection")))))
  (no-configured-models
   #(let [calls (atom 0)
          err (call! (counting-provider 404 calls) {:provider :venice :model "m"} {:max-retries 2})]
      (is (= 1 @calls) "a 404 is not retried")
      (is (= :permanent (:recovery/rail err))))))

(deftest a-routed-alias-keeps-the-name-it-was-asked-for
  (let [ctx (lr/apply-route {:model "opus"}
                            {:route/source :anthropic :route/model "claude-opus-5-5"
                             :route/auth :oauth :route/vendor :anthropic
                             :route/substrate :substrate/oauth-direct}
                            nil)]
    (is (= "claude-opus-5-5" (:model ctx)))
    (is (= "opus" (:requested-model ctx))))
  (let [ctx (lr/apply-route {:model "claude-opus-5-5"}
                            {:route/source :anthropic :route/model "claude-opus-5-5"
                             :route/auth :oauth :route/vendor :anthropic
                             :route/substrate :substrate/oauth-direct}
                            nil)]
    (is (not (contains? ctx :requested-model)))))
