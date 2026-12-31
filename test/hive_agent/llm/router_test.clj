(ns hive-agent.llm.router-test
  "Tests for multi-provider LLM router."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.router :as router]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.bedrock :as bedrock]
            [hive-agent.llm.vertex :as vertex]
            [clojure.string :as str]))

(deftest test-resolve-provider-key
  (testing "Claude models route to :anthropic"
    ;; resolve-provider-key now takes a map {:model ...}, not bare string.
    ;; Returns :openai-compat (not :openrouter) for non-Anthropic models.
    (is (= :anthropic (router/resolve-provider-key {:model "claude-sonnet-4-20250514"})))
    (is (= :anthropic (router/resolve-provider-key {:model "claude-opus-4-20250514"})))
    (is (= :anthropic (router/resolve-provider-key {:model "claude-haiku-4-5-20251001"})))
    (is (= :anthropic (router/resolve-provider-key {:model "claude-3-5-sonnet-20241022"}))))

  (testing "Anthropic-prefixed models route to :anthropic"
    (is (= :anthropic (router/resolve-provider-key {:model "anthropic/claude-sonnet-4"}))))

  (testing "OpenRouter models route to :openai-compat"
    (is (= :openai-compat (router/resolve-provider-key {:model "deepseek/deepseek-chat"})))
    (is (= :openai-compat (router/resolve-provider-key {:model "moonshotai/kimi-k2.5"})))
    (is (= :openai-compat (router/resolve-provider-key {:model "meta-llama/llama-3.1-405b"})))
    (is (= :openai-compat (router/resolve-provider-key {:model "openai/gpt-4o"}))))

  (testing "nil model defaults to :openai-compat"
    (is (= :openai-compat (router/resolve-provider-key {:model nil})))))

(deftest test-providers-registered
  (testing "Both providers available after init"
    ;; router auto-inits on load
    (is (some? (router/resolve-provider-key {:model "claude-sonnet-4-20250514"})))
    (is (some? (router/resolve-provider-key {:model "deepseek/deepseek-chat"})))))

(deftest cloud-routing-is-per-request
  (let [calls (atom [])
        fake-a {:region "fake-a" :access-key "fake-a-key" :secret-key "fake-a-secret"}
        fake-b {:region "fake-b" :project "fake-b-project" :credentials-file "fake-b-file"}
        defaults {:bedrock (reify hive-agent.llm.protocol/ILLMProvider
                             (chat-completion [_ p] (swap! calls conj [:default p]) {:content "default"})
                             (chat-completion-stream [_ p] (swap! calls conj [:default-stream p]) nil))}
        r (router/->llm-router {:providers defaults})]
    (with-redefs [hive-agent.llm.bedrock/make-provider
                  (fn [cred]
                    (is (= fake-a cred))
                    (reify hive-agent.llm.protocol/ILLMProvider
                      (chat-completion [_ p] (swap! calls conj [:a p]) {:content "a"})
                      (chat-completion-stream [_ p] (swap! calls conj [:a-stream p]) nil)))
                  hive-agent.llm.vertex/make-provider
                  (fn [cred]
                    (is (= fake-b cred))
                    (reify hive-agent.llm.protocol/ILLMProvider
                      (chat-completion [_ p] (swap! calls conj [:b p]) {:content "b"})
                      (chat-completion-stream [_ p] (swap! calls conj [:b-stream p]) nil)))]
      (is (= "a" (:content (hive-agent.llm.protocol/chat-completion
                            r {:provider :bedrock :model "fake-model" :llm-cred fake-a}))))
      (is (= "b" (:content (hive-agent.llm.protocol/chat-completion
                            r {:provider :vertex :model "fake-model" :llm-cred fake-b}))))
      (is (= "default" (:content (hive-agent.llm.protocol/chat-completion
                                  r {:provider :bedrock :model "fake-model"}))))
      (is (= [:a :b :default] (mapv first @calls)))
      (is (every? #(not (contains? (second %) :llm-cred)) @calls))
      (is (contains? (router/known-provider-keys) :bedrock))
      (is (contains? (router/known-provider-keys) :vertex)))))

(deftest cloud-error-redacts-credential-bearing-provider-exceptions
  (let [secret "fake-secret-not-for-errors"
        r (router/->llm-router)]
    (with-redefs [hive-agent.llm.bedrock/make-provider
                  (fn [_]
                    (reify hive-agent.llm.protocol/ILLMProvider
                      (chat-completion [_ _]
                        (throw (ex-info secret {:body secret})))
                      (chat-completion-stream [_ _]
                        (throw (ex-info secret {:body secret})))))]
      (doseq [call [hive-agent.llm.protocol/chat-completion
                    hive-agent.llm.protocol/chat-completion-stream]]
        (let [error (try (call r {:provider :bedrock :model "fake-model"
                                  :llm-cred {:secret-key secret}})
                         nil
                         (catch Exception e e))]
          (is (some? error))
          (is (not (str/includes? (pr-str [(ex-message error) (ex-data error)]) secret)))
          (is (nil? (ex-cause error))))))))

(defn- recording-providers
  "Stub providers for every top-level key; each records [key model]."
  [calls]
  (into {}
        (for [k [:openai-compat :anthropic :chatgpt :kimi :bedrock :vertex]]
          [k (reify proto/ILLMProvider
               (chat-completion [_ p] (swap! calls conj [k (:model p)]) {:content (name k)})
               (chat-completion-stream [_ p] (swap! calls conj [k (:model p)]) nil))])))

(deftest with-default-model-fills-only-bare-requests
  (testing "a request with neither :provider nor :model gets the default"
    (is (= {:model "venice:m"} (router/with-default-model {} "venice:m")))
    (is (= {:model "venice:m"} (router/with-default-model {:model " "} "venice:m"))))
  (testing "an explicit model or provider is untouched"
    (is (= {:model "claude-x"} (router/with-default-model {:model "claude-x"} "venice:m")))
    (is (= {:provider :groq} (router/with-default-model {:provider :groq} "venice:m"))))
  (testing "a nil or blank default leaves the request unchanged"
    (is (= {} (router/with-default-model {} nil)))
    (is (= {} (router/with-default-model {} "")))))

(deftest bare-request-follows-the-default-models-own-route
  (doseq [[default expected-key] [["venice:z-ai-glm" :openai-compat]
                                  ["kimi:k2" :kimi]
                                  ["chatgpt:gpt-x" :chatgpt]
                                  ["claude-sonnet-x" :anthropic]]]
    (testing default
      (let [calls (atom [])
            r (router/->llm-router {:providers (recording-providers calls)
                                    :default-model-fn (constantly default)})]
        (proto/chat-completion r {:messages []})
        (proto/chat-completion-stream r {:messages []})
        (is (= [[expected-key default] [expected-key default]] @calls))))))

(deftest explicit-requests-ignore-the-default
  (let [calls (atom [])
        r (router/->llm-router {:providers (recording-providers calls)
                                :default-model-fn (constantly "kimi:k2")})]
    (proto/chat-completion r {:model "claude-sonnet-x"})
    (proto/chat-completion r {:provider :venice})
    (is (= [[:anthropic "claude-sonnet-x"] [:openai-compat nil]] @calls))))

(deftest nil-default-keeps-the-bare-request
  (let [calls (atom [])
        r (router/->llm-router {:providers (recording-providers calls)
                                :default-model-fn (constantly nil)})]
    (proto/chat-completion r {:messages []})
    (is (= [[:openai-compat nil]] @calls))))
