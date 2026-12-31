;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.llm.gemini-test
  (:require [clojure.core.async :as async]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.gemini :as auth]
            [hive-agent.llm.codec.gemini :as codec]
            [hive-agent.llm.gemini :as gemini]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.request-fsm :as request-fsm]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.llm.resilience :as resilience]
            [hive-agent.llm.router :as router]
            [hive-agent.llm.schema :as schema]
            [hive-spi.schema.registry :as reg]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [malli.core :as m])
  (:import [java.io ByteArrayInputStream]))

(deftest helium-thinking-levels-test
  (doseq [[effort level] [[:low "LOW"] [:medium "MEDIUM"] [:high "HIGH"] [:xhigh "XHIGH"]]]
    (is (= {:thinkingLevel level} (codec/thinking-config "gemini-helium" effort)))))

(def ^:private StreamEvents
  [:vector [:map
            [:response {:optional true}
             [:map
              [:candidates {:optional true}
               [:vector [:map
                         [:content {:optional true}
                          [:map [:parts [:vector [:map
                                                  [:text {:optional true} [:enum "hi" " thought"]]
                                                  [:thought {:optional true} :boolean]]]]]]
                         [:finishReason {:optional true} [:enum "STOP" "MAX_TOKENS"]]]]]
              [:usageMetadata {:optional true}
               [:map [:promptTokenCount :int] [:candidatesTokenCount :int] [:totalTokenCount :int]]]]]]])

(defn fold-events
  "Pure helper: fold a sequence of parsed SSE events through codec/step + accumulate."
  [events]
  (let [[_ deltas] (reduce (fn [[st acc] ev]
                             (let [[st' ds] (codec/step st ev)]
                               [st' (into acc ds)]))
                           [codec/initial-state []]
                           events)]
    (codec/accumulate deltas "gemini-4-hydrogen")))

(deftrifecta-from-schema fold-events
  hive-agent.llm.gemini-test/fold-events
  {:in        [:cat StreamEvents]
   :out       [:map [:role [:= "assistant"]] [:content :string] [:model :string]]
   :rel       (fn [[events] out]
                (let [expected-text (apply str
                                           (for [ev events
                                                 p  (get-in ev [:response :candidates 0 :content :parts])
                                                 :when (and (:text p) (not (:thought p)))]
                                             (:text p)))]
                  (= expected-text (:content out))))
   :num-tests 150})

(deftest codec-builds-request-and-parses-tool-calls
  (let [params {:model "gemini-4-hydrogen"
                :messages [{:role "system" :content "Be terse"}
                           {:role "user" :content "Run ls"}
                           {:role "assistant"
                            :content nil
                            :tool_calls [{:id "call_1"
                                          :type "function"
                                          :function {:name "bash" :arguments "{\"cmd\":\"ls\"}"}}]}
                           {:role "tool" :tool_call_id "call_1" :content "a.txt"}]
                :tools [{:type "function"
                         :function {:name "bash"
                                    :description "Run shell"
                                    :parameters {:type "object" :properties {:cmd {:type "string"}}}}}]}
        body (codec/build-body params {:project-id "proj-1"})]
    (is (= "gemini-4-hydrogen" (:model body)))
    (is (= "proj-1" (:project body)))
    (is (= "Be terse" (get-in body [:request :systemInstruction :parts 0 :text])))
    (is (= 3 (count (get-in body [:request :contents]))))
    (is (= "bash" (get-in body [:request :contents 1 :parts 0 :functionCall :name])))
    (is (= "bash" (get-in body [:request :contents 2 :parts 0 :functionResponse :name])))
    (let [reply (codec/parse-response
                 (json/write-str
                  {:response {:candidates [{:content {:parts [{:thought true :text "plan"}
                                                              {:text "done"}
                                                              {:functionCall {:name "bash" :args {:cmd "pwd"}}}]}}]
                              :usageMetadata {:promptTokenCount 10 :candidatesTokenCount 5 :totalTokenCount 15}
                              :modelVersion "gemini-4-hydrogen"}}))]
      (is (= "done" (:content reply)))
      (is (= "plan" (:reasoning reply)))
      (is (= "bash" (get-in reply [:tool_calls 0 :function :name])))
      (is (= 15 (get-in reply [:usage :total_tokens]))))))

(deftest routes-explicit-gemini-and-google-models
  (is (= :gemini (router/resolve-provider-key {:model "gemini:gemini-4-hydrogen"})))
  (is (= :gemini (router/resolve-provider-key {:model "google/gemini-2.5-flash"})))
  (is (= :gemini (router/resolve-provider-key {:provider :gemini :model "gemini-4-hydrogen"})))
  (is (= :gemini (router/resolve-provider-key {:provider :google :model "gemini-4-hydrogen"})))
  (is (= :openai-compat (router/resolve-provider-key {:model "gemini-4-hydrogen"})))
  (is (= "gemini-4-hydrogen" (gemini/model-id "gemini:gemini-4-hydrogen")))
  (is (= "gemini-2.5-flash" (gemini/model-id "google/gemini-2.5-flash")))
  (is (contains? (router/known-provider-keys) :gemini))
  (is (instance? hive_agent.llm.gemini.GeminiProvider (:gemini (:providers (router/->llm-router)))))
  (is (= {:provider :gemini :model "gemini-4-hydrogen"}
         (resilience/sent-model "google/gemini-4-hydrogen" (router/known-provider-keys)))))

(deftest a-401-refreshes-credentials-and-retries-once
  (let [seen (atom [])
        refreshes (atom 0)
        provider (gemini/make-provider
                  {:access-fn (fn []
                                {:token (if (pos? @refreshes) "tok-2" "tok-1")
                                 :project-id "proj-1"
                                 :endpoint auth/default-endpoint})
                   :on-401    (fn [] (swap! refreshes inc))
                   :request   (fn [hdrs body stream? opts]
                                (swap! seen conj {:auth (get hdrs "Authorization")
                                                  :url  (:url opts)
                                                  :model (:model body)
                                                  :stream? stream?})
                                (if (= 1 (count @seen))
                                  (do ((:on-401 opts))
                                      (throw (ex-info "unauthorized" {:status 401})))
                                  {:status 200
                                   :body   (json/write-str
                                            {:response {:candidates [{:content {:parts [{:text "PONG"}]}}]}})}))})]
    (let [out (proto/chat-completion provider {:model "gemini:gemini-4-hydrogen" :messages [{:role "user" :content "ping"}]})]
      (is (= "PONG" (:content out))))
    (is (= ["Bearer tok-1" "Bearer tok-2"] (mapv :auth @seen)))
    (is (= (str auth/default-endpoint ":generateContent") (:url (first @seen))))
    (is (= 1 @refreshes))))

(deftest streaming-sse-folds-text-and-usage
  (let [sse (str "data: " (json/write-str {:response {:candidates [{:content {:parts [{:text "Hel"}]}}]}}) "\n\n"
                 "data: " (json/write-str {:response {:candidates [{:content {:parts [{:text "lo"}]}
                                                                    :finishReason "STOP"}]
                                                      :usageMetadata {:promptTokenCount 3 :candidatesTokenCount 2 :totalTokenCount 5}}}) "\n\n"
                 "data: [DONE]\n\n")
        seen (atom nil)
        provider (gemini/make-provider
                  {:access-fn (fn [] {:token "tok-s" :endpoint auth/default-endpoint})
                   :on-401    (fn [] nil)
                   :request   (fn [_ _ stream? opts]
                                (reset! seen {:stream? stream? :url (:url opts)})
                                {:status 200 :body (ByteArrayInputStream. (.getBytes sse "UTF-8"))})})
        ch     (proto/chat-completion-stream provider {:model "gemini:gemini-4-hydrogen" :messages [{:role "user" :content "hi"}]})
        deltas (loop [acc []] (if-let [d (async/<!! ch)] (recur (conj acc d)) acc))
        msg    (codec/accumulate deltas "gemini-4-hydrogen")]
    (is (true? (:stream? @seen)))
    (is (= (str auth/default-endpoint ":streamGenerateContent?alt=sse") (:url @seen)))
    (is (= "Hello" (:content msg)))
    (is (= "stop" (:finish_reason msg)))
    (is (= 5 (get-in msg [:usage :total_tokens])))))

;; =============================================================================
;; Credential selection: the login first, an API key only without one
;; =============================================================================

(defn- no-login
  "Run F with no Gemini login on disk and ENV as the only environment."
  [env f]
  (binding [gemini/*env* (fn [k] (get env k))
            gemini/*stored-secret* (constantly nil)
            auth/location (fn [] {:file (io/file "/nonexistent/oauth_creds.json")
                                  :endpoint auth/default-endpoint})]
    (f)))

(defn- api-key-provider
  "A provider with no :access-fn, so only the environment can credential it."
  []
  (gemini/make-provider))

(deftest an-env-api-key-serves-gemini-when-there-is-no-login
  (doseq [env [{"GEMINI_API_KEY" "k-1"} {"GOOGLE_API_KEY" "k-2"}
               {"GEMINI_API_KEY" "k-1" "GOOGLE_API_KEY" "k-2"}]]
    (no-login env
      (fn []
        (let [seen (atom nil)
              provider (gemini/make-provider
                        {:complete (fn [params] (reset! seen params) {:role "assistant" :content "PONG"})})
              out (proto/chat-completion provider
                                         {:model "gemini:gemini-4-hydrogen"
                                          :messages [{:role "user" :content "ping"}]})]
          (is (= "PONG" (:content out)))
          (is (= :gemini-openai-shim (:provider @seen)) "the shim serves it, never Code Assist")
          (is (= "gemini-4-hydrogen" (:model @seen)) "the routing prefix is gone")
          (is (= :api-key (:auth-mode @seen)))
          (is (nil? (:llm-cred @seen))))))))

(deftest a-stored-secret-serves-gemini-too
  (binding [gemini/*env* (constantly nil)
            gemini/*stored-secret* #(get {:gemini-api-key "secret-1"} %)
            auth/location (fn [] {:file (io/file "/nonexistent/oauth_creds.json")})]
    (let [seen (atom nil)
          provider (gemini/make-provider {:complete (fn [p] (reset! seen p) {})})]
      (proto/chat-completion provider {:model "gemini-4-hydrogen" :messages []})
      (is (= "secret-1" (:api-key @seen))))))

(deftest gemini-api-key-beats-google-api-key-and-a-blank-one-loses
  (no-login {"GEMINI_API_KEY" "  " "GOOGLE_API_KEY" "k-2"}
    (fn [] (is (= "k-2" (gemini/api-key {})))))
  (no-login {"GEMINI_API_KEY" "k-1" "GOOGLE_API_KEY" "k-2"}
    (fn [] (is (= "k-1" (gemini/api-key {})))))
  (no-login {}
    (fn []
      (is (nil? (gemini/api-key {})))
      (is (= "explicit" (gemini/api-key {:api-key "explicit"}))))))

(deftest a-present-login-wins-over-an-api-key
  (binding [gemini/*env* (fn [k] (get {"GEMINI_API_KEY" "k-1"} k))
            gemini/*stored-secret* (constantly nil)
            auth/location (fn [] {:file (io/file "/somewhere/oauth_creds.json")})
            auth/read-auth (fn [_] {:access_token "tok"})]
    (is (= :oauth (gemini/credential-mode (api-key-provider) {})))
    (is (= :oauth (gemini/credential-mode (api-key-provider) {:llm-cred {:token "t"}}))
        "an injected llm-cred token is OAuth")))

(deftest an-injected-access-fn-is-oauth-even-with-a-key-set
  (binding [gemini/*env* (fn [k] (get {"GEMINI_API_KEY" "k-1"} k))
            gemini/*stored-secret* (constantly nil)]
    (is (= :oauth (gemini/credential-mode
                   (gemini/make-provider {:access-fn (fn [] {})}) {})))))

(deftest no-login-and-no-key-refuses-naming-both-ways
  (no-login {}
    (fn []
      (let [err (try (proto/chat-completion (api-key-provider)
                                            {:model "gemini-4-hydrogen" :messages []})
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
        (is (some? err))
        (is (= :gemini/no-credential (:error (ex-data err))))
        (is (re-find #"oauth_creds\.json" (ex-message err)))
        (is (re-find #"GEMINI_API_KEY" (ex-message err)))
        (is (re-find #"GOOGLE_API_KEY" (ex-message err)))))))

(deftest a-401-still-refreshes-on-the-oauth-rail
  (let [calls (atom 0)
        p (gemini/make-provider
           {:access-fn (fn [] {:token "t" :endpoint auth/default-endpoint})
            :location  (fn [] {:file (io/file "/nowhere")})
            :on-401    (fn [] nil)
            :request   (fn [_ _ _ _]
                         (if (= 1 (swap! calls inc))
                           (throw (ex-info "unauthorized" {:status 401}))
                           {:status 200
                            :body   (json/write-str {:response {:candidates
                                                                [{:content {:parts [{:text "PONG"}]}}]}})}))})]
    (is (= "PONG" (:content (proto/chat-completion p {:model "gemini-4-hydrogen" :messages []}))))
    (is (= 2 @calls))))

;; =============================================================================
;; thoughtSignature preservation (Gemini 2.5 / 3)
;; =============================================================================

(def ^:private sig-part
  {:functionCall {:name "bash" :args {:cmd "ls"}} :thoughtSignature "SIG-1"})

(deftest a-response-tool-call-keeps-its-thought-signature
  (let [reply (codec/parse-response
               (json/write-str {:response {:candidates
                                           [{:content {:parts [sig-part]}}]}}))]
    (is (= "SIG-1" (get-in reply [:tool_calls 0 :extra_content :google :thought_signature])))
    (is (= "bash" (get-in reply [:tool_calls 0 :function :name])))))

(deftest an-unsigned-tool-call-carries-no-extra-content
  (let [reply (codec/parse-response
               (json/write-str {:response {:candidates
                                           [{:content {:parts [{:functionCall {:name "bash" :args {}}}]}}]}}))]
    (is (nil? (get-in reply [:tool_calls 0 :extra_content])))
    (is (= "bash" (get-in reply [:tool_calls 0 :function :name])))))

(deftest the-stream-keeps-the-signature
  (let [events [{:response {:candidates [{:content {:parts [sig-part]}}]}}
                {:response {:candidates [{:content {:parts [{:text "done"}]}
                                          :finishReason "STOP"}]}}]
        msg (fold-events events)
        calls (:tool_calls msg)
        signed (filter #(= "SIG-1" (get-in % [:extra_content :google :thought_signature])) calls)]
    (is (= "done" (:content msg)))
    (is (seq calls))
    (is (= 1 (count signed)) "the signature is kept on the call it belongs to")
    (is (= "bash" (get-in (first signed) [:function :name])))))

(deftest accumulate-merges-tool-call-deltas-by-id
  (let [a {:role "assistant" :tool_calls [{:id "c1" :function {:arguments "{\"cmd\":"}}]}
        b {:role "assistant" :tool_calls [{:id "c1"
                                           :function {:arguments "\"ls\"}"}
                                          :extra_content {:google {:thought_signature "SIG-9"}}}]}
        msg (codec/accumulate [a b] "gemini-4-hydrogen")]
    (is (= 1 (count (:tool_calls msg))))
    (is (= "{\"cmd\":\"ls\"}" (get-in msg [:tool_calls 0 :function :arguments])))
    (is (= "SIG-9" (get-in msg [:tool_calls 0 :extra_content :google :thought_signature])))))

(deftest an-assistant-turn-replays-its-signature-on-the-part
  (let [params {:model "gemini-4-hydrogen"
                :messages [{:role "user" :content "ls"}
                           {:role "assistant" :content nil
                            :tool_calls [{:id "c1" :type "function"
                                          :function {:name "bash" :arguments "{\"cmd\":\"ls\"}"}
                                          :extra_content {:google {:thought_signature "SIG-1"}}}]}
                           {:role "tool" :tool_call_id "c1" :content "a.txt"}]
                :tools [{:type "function" :function {:name "bash"}}]}
        body (codec/build-body params {})
        part (get-in body [:request :contents 1 :parts 0])]
    (is (= "SIG-1" (:thoughtSignature part)))
    (is (= "bash" (get-in part [:functionCall :name])))
    (is (= {:cmd "ls"} (get-in part [:functionCall :args])))))

(deftest an-unsigned-assistant-turn-emits-no-signature-key
  (let [body (codec/build-body {:model "gemini-4-hydrogen"
                                :messages [{:role "assistant"
                                            :tool_calls [{:id "c1"
                                                          :function {:name "bash" :arguments "{}"}}]}]}
                               {})]
    (is (not (contains? (get-in body [:request :contents 0 :parts 0]) :thoughtSignature)))))

(deftest a-signed-tool-call-survives-message-integrity-normalization
  (let [msgs [{:role "assistant" :content nil
               :tool_calls [{:id "c1" :type "function"
                             :function {:name "bash" :arguments "{}"}
                             :extra_content {:google {:thought_signature "SIG-1"}}}]}
              {:role "tool" :tool_call_id "c1" :content "a.txt"}]
        norm (mi/normalize msgs)]
    (is (= (vec msgs) norm))
    (is (= "SIG-1" (get-in norm [0 :tool_calls 0 :extra_content :google :thought_signature])))))

(deftest the-wire-bodies-validate
  (let [body (codec/build-body {:model "gemini-4-hydrogen"
                                :messages [{:role "assistant"
                                            :tool_calls [{:id "c1"
                                                          :function {:name "bash" :arguments "{}"}
                                                          :extra_content {:google {:thought_signature "SIG-1"}}}]}]}
                               {})]
    (is (m/validate schema/GeminiBody (:request body))
        (pr-str (m/explain schema/GeminiBody (:request body))))
    (is (some? (reg/schema :hive-agent.llm/gemini-part)))))

;; =============================================================================
;; Routing is still the pure router's, untouched by the credential question
;; =============================================================================

(deftest routing-keys-are-unchanged-by-a-key-in-the-environment
  (no-login {"GEMINI_API_KEY" "k" "GOOGLE_API_KEY" "k"}
    (fn []
      (is (= :openai-compat (router/resolve-provider-key {:model "gemini-4-hydrogen"})))
      (is (= :gemini (router/resolve-provider-key {:model "gemini:gemini-4-hydrogen"})))
      (is (= :gemini (router/resolve-provider-key {:provider :google :model "gemini-4-hydrogen"}))))))
