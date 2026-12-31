(ns hive-agent.llm.openrouter-test
  "Tests for OpenRouter HTTP client layer.

   Mocks HTTP calls to test:
   - Request building (headers, body shape)
   - Response parsing (content, tool_calls)
   - SSE streaming (delta chunks via channel)
   - Rate-limit retry (429 backoff)"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [clojure.core.async :as async]
            [clojure.string :as str]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.llm.provider.collect :as collect]))

;; ---------------------------------------------------------------------------
;; Test helpers
;; ---------------------------------------------------------------------------

(defn- make-response-body
  "Build a mock OpenRouter response body string."
  [{:keys [content tool_calls model usage]}]
  (json/write-str
   {:id      "chatcmpl-test-123"
    :object  "chat.completion"
    :model   (or model "deepseek/deepseek-chat")
    :choices [{:index   0
               :message (cond-> {:role "assistant" :content content}
                          (seq tool_calls)
                          (assoc :tool_calls tool_calls))
               :finish_reason "stop"}]
    :usage   (or usage {:prompt_tokens 10
                        :completion_tokens 20
                        :total_tokens 30})}))

(defn- make-sse-stream
  "Build a mock SSE stream (as a string) from a sequence of delta maps."
  [deltas]
  (let [lines (mapv (fn [delta]
                      (str "data: "
                           (json/write-str
                            {:id      "chatcmpl-stream-123"
                             :object  "chat.completion.chunk"
                             :choices [{:index 0
                                        :delta delta}]})))
                    deltas)]
    (str (str/join "\n\n" lines)
         "\n\ndata: [DONE]\n\n")))

;; ---------------------------------------------------------------------------
;; parse-response tests
;; ---------------------------------------------------------------------------

(deftest test-parse-response-basic
  (testing "Parses simple text response"
    (let [body (make-response-body {:content "Hello, world!"})
          result (openrouter/parse-response body)]
      (is (= "assistant" (:role result)))
      (is (= "Hello, world!" (:content result)))
      (is (nil? (:tool_calls result)))
      (is (= 30 (get-in result [:usage :total_tokens]))))))

(deftest test-parse-response-with-tool-calls
  (testing "Parses response with tool_calls"
    (let [body (make-response-body
                {:content nil
                 :tool_calls [{:id "call_123"
                               :type "function"
                               :function {:name "read_file"
                                          :arguments "{\"path\":\"/foo.clj\"}"}}]})
          result (openrouter/parse-response body)]
      (is (= "assistant" (:role result)))
      (is (= 1 (count (:tool_calls result))))
      (let [tc (first (:tool_calls result))]
        (is (= "call_123" (:id tc)))
        (is (= "function" (:type tc)))
        (is (= "read_file" (get-in tc [:function :name])))
        (is (= "{\"path\":\"/foo.clj\"}" (get-in tc [:function :arguments])))))))

(deftest test-parse-response-with-model
  (testing "Parses model field from response"
    (let [body (make-response-body {:content "Hi" :model "anthropic/claude-3-haiku"})
          result (openrouter/parse-response body)]
      (is (= "anthropic/claude-3-haiku" (:model result))))))

(deftest test-parse-response-empty-choices
  (testing "Returns nil for empty choices"
    (let [body (json/write-str {:choices []})
          result (openrouter/parse-response body)]
      (is (nil? result)))))

;; ---------------------------------------------------------------------------
;; build-request-body tests (via round-trip through parse)
;; ---------------------------------------------------------------------------

(deftest test-build-request-body-defaults
  (testing "Default model and stream behavior"
    ;; build-request-body now requires (params model) or (params model registry)
    (let [body (#'openrouter/build-request-body
                {:messages [{:role "user" :content "Hi"}]}
                "deepseek/deepseek-chat")]
      (is (= "deepseek/deepseek-chat" (:model body)))
      (is (= [{:role "user" :content "Hi"}] (:messages body)))
      (is (nil? (:stream body)))
      (is (nil? (:tools body))))))

(deftest test-build-request-body-with-tools
  (testing "Tools and stream flag included when provided"
    (let [tools [{:type "function"
                  :function {:name "bash" :parameters {}}}]
          body (#'openrouter/build-request-body
                {:messages [{:role "user" :content "Run ls"}]
                 :tools tools
                 :stream true
                 :temperature 0.7}
                "anthropic/claude-3-haiku")]
      (is (= "anthropic/claude-3-haiku" (:model body)))
      (is (= true (:stream body)))
      (is (= tools (:tools body)))
      (is (= 0.7 (:temperature body))))))

;; ---------------------------------------------------------------------------
;; SSE parsing tests
;; ---------------------------------------------------------------------------

(deftest test-parse-sse-line-data
  (testing "Parses data: JSON line"
    (let [chunk {:id "c1" :choices [{:delta {:content "hello"}}]}
          line  (str "data: " (json/write-str chunk))
          result (#'openrouter/parse-sse-line line)]
      (is (some? result))
      (is (= "c1" (:id result))))))

(deftest test-parse-sse-line-done
  (testing "Returns nil for [DONE] signal"
    (is (nil? (#'openrouter/parse-sse-line "data: [DONE]")))))

(deftest test-parse-sse-line-non-data
  (testing "Returns nil for non-data lines"
    (is (nil? (#'openrouter/parse-sse-line "")))
    (is (nil? (#'openrouter/parse-sse-line ": keepalive")))
    (is (nil? (#'openrouter/parse-sse-line "event: ping")))))

(deftest test-parse-sse-line-bad-json
  (testing "Returns nil for malformed JSON"
    (is (nil? (#'openrouter/parse-sse-line "data: {bad json}")))))

;; ---------------------------------------------------------------------------
;; extract-delta tests
;; ---------------------------------------------------------------------------

(deftest test-extract-delta-content
  (testing "Extracts content delta"
    (let [chunk {:choices [{:delta {:role "assistant" :content "Hello"}}]}
          result (#'openrouter/extract-delta chunk)]
      (is (= "assistant" (:role result)))
      (is (= "Hello" (:content result))))))

(deftest test-extract-delta-tool-calls
  (testing "Extracts tool_calls delta"
    (let [chunk {:choices [{:delta {:tool_calls [{:id "tc1"
                                                  :function {:name "bash"
                                                             :arguments "{}"}}]}}]}
          result (#'openrouter/extract-delta chunk)]
      (is (= 1 (count (:tool_calls result))))
      (is (= "tc1" (:id (first (:tool_calls result))))))))

(deftest test-extract-delta-finish-reason
  (testing "Includes finish_reason when present"
    (let [chunk {:choices [{:delta {:content ""}
                            :finish_reason "stop"}]}
          result (#'openrouter/extract-delta chunk)]
      (is (= "stop" (:finish_reason result))))))

;; ---------------------------------------------------------------------------
;; stream-sse->channel integration test (with mock InputStream)
;; ---------------------------------------------------------------------------

(deftest test-stream-sse-to-channel
  (testing "SSE stream produces correct channel output"
    (let [sse-text (make-sse-stream [{:role "assistant" :content "Hello"}
                                     {:content " world"}
                                     {:content "!"}])
          input-stream (java.io.ByteArrayInputStream.
                        (.getBytes sse-text "UTF-8"))
          ch (async/chan 32)]
      (#'openrouter/stream-sse->channel input-stream ch)
      ;; Collect all deltas
      (let [deltas (loop [acc []]
                     (if-let [v (async/<!! ch)]
                       (recur (conj acc v))
                       acc))]
        (is (= 3 (count deltas)))
        (is (= "Hello" (:content (first deltas))))
        (is (= " world" (:content (second deltas))))
        (is (= "!" (:content (nth deltas 2))))))))

;; ---------------------------------------------------------------------------
;; API key resolution tests
;; ---------------------------------------------------------------------------

(deftest test-get-api-key-explicit
  (testing "Explicit :api-key takes precedence"
    ;; get-api-key now requires (params registry) — registry provides :api-key-env
    (is (= "my-key" (#'openrouter/get-api-key
                      {:api-key "my-key"}
                      {:api-key-env "OPENROUTER_API_KEY"})))))

(deftest test-a-provider-declared-only-in-host-config-resolves
  (testing "a config-only provider resolves by keyword and by prefix, with its env var derived"
    (with-redefs [collect/config-providers
                  (constantly {:axon {:api-url       "https://axon.bz/v1/chat/completions"
                                      :secret-key    :axon-api-key
                                      :default-model "deepseek-v4-flash-0731"}})]
      (let [{:keys [provider registry model]} (openrouter/resolve-provider {:provider :axon})]
        (is (= :axon provider))
        (is (= "https://axon.bz/v1/chat/completions" (:api-url registry)))
        (is (= "AXON_API_KEY" (:api-key-env registry)))
        (is (= "deepseek-v4-flash-0731" model)))
      (is (= {:provider :axon :model "glm-5.3-flash"}
             (select-keys (openrouter/resolve-provider {:model "axon:glm-5.3-flash"})
                          [:provider :model])))))
  (testing "a config value wins over the seed, field by field"
    (with-redefs [collect/config-providers
                  (constantly {:venice {:default-model "e2ee-deepseek-v4-flash"}})]
      (let [{:keys [registry model]} (openrouter/resolve-provider {:provider :venice})]
        (is (= "e2ee-deepseek-v4-flash" model))
        (is (= "VENICE_API_KEY" (:api-key-env registry)) "the seed's other fields survive"))))
  (testing "without a host config the seed alone answers, and nothing provider-specific was added to it"
    (with-redefs [collect/config-providers (constantly nil)]
      (is (= "deepseek/deepseek-chat" (:model (openrouter/resolve-provider {}))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown LLM provider"
                            (openrouter/resolve-provider {:provider :axon}))))))

(deftest test-a-seeded-provider-can-be-removed-from-host-config
  (testing "a config value of false takes a seeded provider out of circulation"
    (with-redefs [collect/config-providers (constantly {:venice false})]
      (is (not (contains? (openrouter/effective-registry) :venice)))
      (is (not (contains? (set (openrouter/available-providers)) :venice)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown LLM provider"
                            (openrouter/resolve-provider {:provider :venice})))))
  (testing "nil removes it too"
    (with-redefs [collect/config-providers (constantly {:groq nil})]
      (is (not (contains? (openrouter/effective-registry) :groq)))))
  (testing "a non-map, non-removal value leaves the seeded entry untouched"
    (with-redefs [collect/config-providers (constantly {:groq "nonsense"})]
      (is (= (get openrouter/provider-registry :groq)
             (get (openrouter/effective-registry) :groq)))))
  (testing "removing one provider does not disturb the others"
    (with-redefs [collect/config-providers (constantly {:venice false})]
      (is (= (disj (set (keys openrouter/provider-registry)) :venice)
             (set (keys (openrouter/effective-registry))))))))

(deftest a-kimi-429-that-exhausts-the-retries-keeps-its-retry-after
  ;; The openrouter/kimi/venice path shares the hole the FSM path had: a heap
  ;; of short Retry-After retries ends on the terminal throw, which used to
  ;; drop the header.
  (let [response {:status 429 :headers {"retry-after" "45"}
                  :body "{\"error\":{\"message\":\"rate limited\"}}"}
        request  @#'openrouter/do-request-with-retry
        error    (with-redefs [openrouter/timed-request (fn [_ _ _ _ _] [response 1 nil])
                               openrouter/sleep-ms (fn [_] nil)]
                   (try (request "http://x" :kimi {"Content-Type" "application/json"}
                                 {:model "kimi" :messages []} false {})
                        nil
                        (catch clojure.lang.ExceptionInfo e e)))]
    (is (= 429 (:status (ex-data error))))
    (is (= 45000 (:retry-after-ms (ex-data error))))
    (is (= :kimi (:provider (ex-data error))))
    (testing "a bare 429 carries no retry-after key"
      (let [bare  (assoc response :headers {})
            error (with-redefs [openrouter/timed-request (fn [_ _ _ _ _] [bare 1 nil])
                                openrouter/sleep-ms (fn [_] nil)]
                    (try (request "http://x" :kimi {} {} false {})
                         nil
                         (catch clojure.lang.ExceptionInfo e e)))]
        (is (not (contains? (ex-data error) :retry-after-ms)))))))

(deftest test-get-api-key-missing-throws
  (testing "Missing API key throws with clear message"
    ;; Previously wrapped in (when-not (System/getenv "OPENROUTER_API_KEY") ...),
    ;; so on any machine where that variable IS set the test ran zero
    ;; assertions and kaocha failed it. Point the registry at an env var that
    ;; cannot be set instead of depending on ambient environment.
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Missing API key"
                          (#'openrouter/get-api-key
                           {}
                           {:api-key-env "HIVE_AGENT_DEFINITELY_UNSET_API_KEY"})))))

;; ---------------------------------------------------------------------------
;; Backoff calculation tests
;; ---------------------------------------------------------------------------

(deftest test-backoff-exponential
  (testing "Backoff increases exponentially"
    (let [b0 (#'openrouter/backoff-ms 0)
          b1 (#'openrouter/backoff-ms 1)
          b2 (#'openrouter/backoff-ms 2)]
      ;; backoff-ms 0 should be ~1000 +/- jitter(250)
      (is (<= 1000 b0 1250))
      ;; backoff-ms 1 should be ~2000 +/- jitter(500)
      (is (<= 2000 b1 2500))
      ;; backoff-ms 2 should be ~4000 +/- jitter(1000)
      (is (<= 4000 b2 5000)))))

;; ---------------------------------------------------------------------------
;; Headers tests
;; ---------------------------------------------------------------------------

(deftest test-build-headers
  (testing "Headers include Authorization and Content-Type"
    ;; build-headers requires (api-key extra-headers) minimum arity
    (let [headers (#'openrouter/build-headers "test-key"
                    {"HTTP-Referer" "https://hive-agent" "X-Title" "hive-agent"})]
      (is (= "Bearer test-key" (get headers "Authorization")))
      (is (= "application/json" (get headers "Content-Type")))
      (is (some? (get headers "HTTP-Referer")))
      (is (some? (get headers "X-Title"))))))

(deftest request-headers-layer-request-headers-over-the-registry
  (let [registry {:extra-headers {"HTTP-Referer" "https://github.com/hive-mcp" "X-Title" "hive"}}]
    (testing "a request without :extra-headers sends exactly the registry's headers"
      (is (= (#'openrouter/build-headers "k" (:extra-headers registry) nil nil)
             (#'openrouter/request-headers "k" registry {:messages []}))))
    (testing "a request's :extra-headers are added over the registry's"
      (let [h (#'openrouter/request-headers "k" registry
                                            {:extra-headers {"X-Title" "over" "User-Agent" "ua"}})]
        (is (= "over" (get h "X-Title")))
        (is (= "ua" (get h "User-Agent")))
        (is (= "https://github.com/hive-mcp" (get h "HTTP-Referer")))
        (is (= "Bearer k" (get h "Authorization")))))))

;; ---------------------------------------------------------------------------
;; parse-tool-call edge cases
;; ---------------------------------------------------------------------------

(deftest test-parse-tool-call-arguments-as-map
  (testing "Arguments as map get serialized to JSON string"
    (let [tc {:id "tc1"
              :type "function"
              :function {:name "read_file"
                         :arguments {:path "/foo.clj"}}}
          result (#'openrouter/parse-tool-call tc)]
      (is (string? (get-in result [:function :arguments])))
      (is (= {:path "/foo.clj"}
             (json/read-str (get-in result [:function :arguments]) :key-fn keyword))))))

(deftest test-parse-tool-call-arguments-as-string
  (testing "Arguments as string pass through unchanged"
    (let [tc {:id "tc2"
              :function {:name "bash"
                         :arguments "{\"cmd\":\"ls\"}"}}
          result (#'openrouter/parse-tool-call tc)]
      (is (= "{\"cmd\":\"ls\"}" (get-in result [:function :arguments])))
      (is (= "function" (:type result)))))) ;; defaults to "function"
