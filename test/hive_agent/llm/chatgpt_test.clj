(ns hive-agent.llm.chatgpt-test
  "ChatGPT-subscription provider over the Codex Responses backend: token
   handling, the request body, the stream fold, and routing."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.chatgpt :as auth]
            [hive-agent.llm.chatgpt :as chatgpt]
            [hive-agent.llm.codec.responses :as codec]
            [hive-agent.llm.router :as router]
            [hive-agent.llm.request-fsm :as request-fsm]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.concurrency-gate :as gate])
  (:import [java.util Base64]))

(defn- jwt [claims]
  (let [enc #(.encodeToString (.withoutPadding (Base64/getUrlEncoder))
                              (.getBytes ^String % "UTF-8"))]
    (str (enc "{\"alg\":\"none\"}") "." (enc (json/write-str claims)) ".sig")))

;;; ------------------------------------------------------------------ tokens

(deftest the-account-id-is-found-wherever-openai-puts-it
  (is (= "a1" (auth/account-id (jwt {:chatgpt_account_id "a1"}))))
  (is (= "a2" (auth/account-id (jwt {"https://api.openai.com/auth" {:chatgpt_account_id "a2"}}))))
  (is (= "a3" (auth/account-id (jwt {:organizations [{:id "a3"}]}))))
  (is (nil? (auth/account-id "not-a-jwt"))))

(deftest a-token-is-refreshed-inside-the-margin-or-when-unreadable
  (let [now 1000000]
    (is (not (auth/needs-refresh? (jwt {:exp (quot (+ now 600000) 1000)}) now)))
    (is (auth/needs-refresh? (jwt {:exp (quot (+ now 30000) 1000)}) now))
    (is (auth/needs-refresh? "opaque" now))))

(deftest a-refresh-keeps-what-the-response-omits-and-the-other-keys
  (let [auth {:auth_mode "chatgpt" :OPENAI_API_KEY nil
              :tokens {:id_token "old-id" :access_token "old" :refresh_token "r1" :account_id "acct"}
              :last_refresh "then"}
        out  (auth/merge-refreshed auth {:access_token (jwt {:chatgpt_account_id "acct2"})}
                                   (java.time.Instant/ofEpochSecond 0))]
    (is (= "r1" (get-in out [:tokens :refresh_token])) "refresh token survives an omission")
    (is (= "old-id" (get-in out [:tokens :id_token])))
    (is (= "acct2" (get-in out [:tokens :account_id])))
    (is (= "chatgpt" (:auth_mode out)))
    (is (= "1970-01-01T00:00:00Z" (:last_refresh out)))
    (is (= {:grant_type "refresh_token" :refresh_token "r1" :client_id auth/client-id}
           (auth/refresh-request "r1")))))

(deftest a-missing-login-says-how-to-log-in
  (let [f (io/file (System/getProperty "java.io.tmpdir") (str "no-auth-" (System/nanoTime) ".json"))]
    (is (nil? (auth/read-auth f)))
    (is (= :chatgpt/not-logged-in
           (:error (ex-data (is (thrown? Exception (auth/access! f false))))))))
  (testing "a fresh token is served without touching the network"
    (let [f (io/file (System/getProperty "java.io.tmpdir") (str "auth-" (System/nanoTime) ".json"))
          token (jwt {:exp (+ (quot (System/currentTimeMillis) 1000) 3600)
                      :chatgpt_account_id "acct"})]
      (try
        (spit f (json/write-str {:tokens {:access_token token :refresh_token "r"}}))
        (is (= {:token token :account-id "acct"} (auth/access! f false)))
        (finally (io/delete-file f true))))))

;;; ------------------------------------------------------------------ request

(def conversation
  [{:role "system" :content "Be terse."}
   {:role "user" :content "list files"}
   {:role "assistant" :content ""
    :tool_calls [{:id "c1" :type "function" :function {:name "ls" :arguments "{\"p\":\".\"}"}}]}
   {:role "tool" :tool_call_id "c1" :content "a.clj"}
   {:role "assistant" :content [{:type "text" :text "one file"}]}])

(def tools [{:type "function" :function {:name "ls" :description "list" :parameters {:type "object"}}}])

(deftest the-body-carries-the-conversation-as-responses-items
  (let [b (codec/build-body {:model "gpt-6-luna" :messages conversation :tools tools}
                            {:cache-key "agent-1"})]
    (is (= "Be terse." (:instructions b)))
    (is (= [{:type "message" :role "user" :content [{:type "input_text" :text "list files"}]}
            {:type "function_call" :call_id "c1" :name "ls" :arguments "{\"p\":\".\"}"}
            {:type "function_call_output" :call_id "c1" :output "a.clj"}
            {:type "message" :role "assistant" :content [{:type "output_text" :text "one file"}]}]
           (:input b)))
    (is (= [{:type "function" :name "ls" :description "list" :parameters {:type "object"}
             :strict false}]
           (:tools b)))
    (is (= {:store false :stream true :tool_choice "auto" :prompt_cache_key "agent-1"}
           (select-keys b [:store :stream :tool_choice :prompt_cache_key])))))

(deftest a-function-tool-is-sent-non-strict-unless-it-asks
  (testing "strict mode requires every property and admits no undeclared key,
            so a compact schema's extra_params could never carry a command's
            own params"
    (let [open {:type "function"
                :function {:name "code" :description "Code."
                           :parameters {:type "object" :additionalProperties true
                                        :properties {"command" {:type "string"}
                                                     :extra_params {:type "object"}}}}}]
      (is (false? (:strict (codec/tool->function open))))
      (is (= (get-in open [:function :parameters])
             (:parameters (codec/tool->function open)))
          "parameters travel unchanged")))
  (testing "a definition that declares strict keeps it"
    (is (true? (:strict (codec/tool->function
                         {:type "function"
                          :function {:name "s" :strict true
                                     :parameters {:type "object"}}}))))))

(defn- serialized-input-prefix
  "Serialized input items joined without the closing array delimiter, so a
   growing input can be checked for a byte-identical prefix."
  [body]
  (str "[" (str/join "," (map json/write-str (:input body)))))

(def ^:private original-build-body codec/build-body)

(defn- reversed-input [params options]
  (update (original-build-body params options) :input #(vec (reverse %))))

(defn- dropped-cache-key [params options]
  (dissoc (original-build-body params options) :prompt_cache_key))

(deftrifecta growing-chatgpt-request
  hive-agent.llm.codec.responses/build-body
  {:apply? true
   :golden-path "test/golden/llm/chatgpt-growing-request.edn"
   :cases {:first-turn [{:model "gpt-6-luna" :messages (take 2 conversation) :tools tools}
                        {:cache-key "agent-1"}]
           :next-turn [{:model "gpt-6-luna" :messages conversation :tools tools}
                       {:cache-key "agent-1"}]}
   :gen (gen/return [{:model "gpt-6-luna" :messages conversation :tools tools}
                     {:cache-key "agent-1"}])
   :pred #(and (= "agent-1" (:prompt_cache_key %))
               (= "Be terse." (:instructions %))
               (= "user" (get-in % [:input 0 :role])))
   :num-tests 20
   :mutations [["reorders the input prefix" reversed-input]
               ["drops the cache key" dropped-cache-key]]})

(deftest consecutive-turns-keep-a-serialized-cache-prefix
  (doseq [model ["gpt-6-luna" "gpt-5.6-luna"]]
    (let [first-body (codec/build-body {:model model :messages (take 2 conversation) :tools tools}
                                       {:cache-key "agent-1"})
          next-body (codec/build-body {:model model :messages conversation :tools tools}
                                      {:cache-key "agent-1"})]
      (is (= (:prompt_cache_key first-body) (:prompt_cache_key next-body)))
      (is (= (json/write-str (:instructions first-body))
             (json/write-str (:instructions next-body))))
      (is (= (json/write-str (:tools first-body))
             (json/write-str (:tools next-body))))
      (is (.startsWith ^String (serialized-input-prefix next-body)
                       ^String (serialized-input-prefix first-body))
          "serialized input items from turn N must precede the appended items"))))

(deftest a-user-image-travels-as-an-input-image-part
  (let [url  "data:image/png;base64,AAAA"
        item (first (codec/message->items
                     {:role "user" :content [{:type "text" :text "read this"}
                                             {:type "image_url" :image_url {:url url}}
                                             {:type "image_url" :image_url "https://x/p.png"}]}))]
    (is (= [{:type "input_text" :text "read this"}
            {:type "input_image" :image_url url}
            {:type "input_image" :image_url "https://x/p.png"}]
           (:content item))))
  (testing "text-only content still yields one input_text part"
    (is (= [{:type "input_text" :text "hi"}] (codec/user-content "hi")))
    (is (= [{:type "input_text" :text "hi"}] (codec/user-content [{:type "text" :text "hi"}])))))

(deftest lite-models-carry-instructions-and-tools-as-developer-input
  (let [b (codec/build-body {:model "gpt-5.6-terra" :messages conversation :tools tools} {})]
    (is (not (contains? b :instructions)))
    (is (not (contains? b :tools)))
    (is (= ["additional_tools" "message"] (mapv :type (take 2 (:input b)))))
    (is (= "developer" (:role (second (:input b)))))
    (is (false? (:parallel_tool_calls b)))
    (is (= "all_turns" (get-in b [:reasoning :context])))))

;;; ------------------------------------------------------------------- stream

(defn- fold [events]
  (reduce (fn [[s ds] e] (let [[s' d] (codec/step s e)] [s' (into ds d)]))
          [codec/initial-state []] events))

(deftest text-streams-and-completes-with-usage
  (let [[s ds] (fold [{:type "response.output_text.delta" :delta "PRO"}
                      {:type "response.output_text.delta" :delta "BE"}
                      {:type "response.completed"
                       :response {:output [] :usage {:input_tokens 10 :output_tokens 2}}}])
        result (codec/accumulate ds "m")]
    (is (:done? s))
    (is (= {:role "assistant" :content "PROBE" :model "m" :finish_reason "stop"
            :usage {:prompt_tokens 10 :completion_tokens 2 :total_tokens 12}}
           (select-keys result [:role :content :model :finish_reason :usage])))
    (when (contains? result :usage-raw)
      (is (= {:input_tokens 10 :output_tokens 2} (:usage-raw result))))))

(deftest terminal-response-shapes-preserve-cached-token-usage
  (let [usage {:input_tokens 100 :output_tokens 8 :total_tokens 108
               :input_tokens_details {:cached_tokens 64}}
        call {:type "function_call" :id "item-1" :call_id "call-1"
              :name "ls" :arguments "{}"}]
    (doseq [[label event] [[:text {:type "response.completed"
                                   :response {:output [] :usage usage}}]
                           [:tool {:type "response.completed"
                                   :response {:output [call] :usage usage}}]
                           [:incomplete {:type "response.incomplete"
                                         :response {:incomplete_details {:reason "max_output_tokens"}
                                                    :usage usage}}]
                           [:failed {:type "response.failed"
                                     :response {:error {:message "interrupted"} :usage usage}}]]]
      (let [[_ deltas] (codec/step codec/initial-state event)
            out (codec/accumulate deltas "gpt-6-luna")]
        (is (= 64 (get-in out [:usage :prompt_tokens_details :cached_tokens]))
            (str label " terminal event must retain cached tokens"))
        (is (= usage (:usage-raw out)) (str label " raw usage survives"))))))

(def ^:private original-step codec/step)

(defn- drops-terminal-usage [state event]
  (if (#{"response.failed" "response.incomplete"} (:type event))
    [(assoc state :done? true) [{:error (:type event)}]]
    (original-step state event)))

(defn- drops-completed-usage [state event]
  (if (= "response.completed" (:type event))
    [(assoc state :done? true) [{:role "assistant" :finish_reason "stop"}]]
    (original-step state event)))

(deftrifecta response-event-cache-usage
  hive-agent.llm.codec.responses/step
  {:apply? true
   :golden-path "test/golden/llm/chatgpt-response-cache-usage.edn"
   :cases {:completed [codec/initial-state
                       {:type "response.completed"
                        :response {:output [] :usage {:input_tokens 100 :output_tokens 8
                                                      :input_tokens_details {:cached_tokens 64}}}}]
           :failed [codec/initial-state
                    {:type "response.failed"
                     :response {:error {:message "interrupted"}
                                :usage {:input_tokens 100 :output_tokens 8
                                        :input_tokens_details {:cached_tokens 64}}}}]
           :incomplete [codec/initial-state
                        {:type "response.incomplete"
                         :response {:incomplete_details {:reason "max_output_tokens"}
                                    :usage {:input_tokens 100 :output_tokens 8
                                            :input_tokens_details {:cached_tokens 64}}}}]}
   :gen (gen/return [codec/initial-state
                     {:type "response.completed"
                      :response {:output [] :usage {:input_tokens 100 :output_tokens 8
                                                    :input_tokens_details {:cached_tokens 64}}}}])
   :pred #(= 64 (get-in % [1 0 :usage :prompt_tokens_details :cached_tokens]))
   :num-tests 20
   :mutations [["loses failed or incomplete usage" drops-terminal-usage]
               ["loses completed usage" drops-completed-usage]]})

(deftest a-tool-call-is-emitted-once-whole
  (let [[_ ds] (fold [{:type "response.output_item.added"
                       :item {:type "function_call" :id "i1" :call_id "c1" :name "ls" :arguments ""}}
                      {:type "response.function_call_arguments.delta" :item_id "i1" :delta "{\"p\""}
                      {:type "response.function_call_arguments.delta" :item_id "i1" :delta ":1}"}
                      {:type "response.output_item.done"
                       :item {:type "function_call" :id "i1" :call_id "c1" :name "ls"}}
                      {:type "response.completed"
                       :response {:output [{:type "function_call" :id "i1" :call_id "c1"
                                            :name "ls" :arguments "{\"p\":1}"}]}}])
        out (codec/accumulate ds "m")]
    (is (= [{:id "c1" :type "function" :function {:name "ls" :arguments "{\"p\":1}"}}]
           (:tool_calls out)) "the completed event does not emit it a second time")
    (is (= "tool_calls" (:finish_reason out)))))

(deftest a-call-only-in-the-completed-output-still-arrives
  (let [[_ ds] (fold [{:type "response.completed"
                       :response {:output [{:type "function_call" :id "i9" :call_id "c9"
                                            :name "rg" :arguments ""}]}}])]
    (is (= "{}" (get-in (codec/accumulate ds "m") [:tool_calls 0 :function :arguments])))))

(deftest a-failed-response-ends-the-stream-with-its-reason
  (let [[s ds] (fold [{:type "response.failed" :response {:error {:message "model_not_found"}}}])]
    (is (:done? s))
    (is (= "model_not_found" (:error (codec/accumulate ds "m"))))))

;;; ------------------------------------------------------------------ routing

(deftest chatgpt-is-a-router-provider
  (is (= :chatgpt (router/resolve-provider-key {:provider :chatgpt :model "gpt-6-sol"})))
  (is (= :chatgpt (router/resolve-provider-key {:model "chatgpt:gpt-6-sol"})))
  (is (= :openai-compat (router/resolve-provider-key {:model "gpt-6-sol"}))
      "a bare id keeps its metered route")
  (is (contains? (router/known-provider-keys) :chatgpt))
  (is (= "gpt-6-sol" (chatgpt/model-id "chatgpt:gpt-6-sol")))
  (let [h (chatgpt/headers {:token "t" :account-id "acct"} "turn" true)]
    (is (= "Bearer t" (h "Authorization")))
    (is (= "acct" (h "ChatGPT-Account-ID")))
    (is (= ["codex_cli_rs" (str "codex_cli_rs/" chatgpt/client-version)]
           [(h "Originator") (h "User-Agent")]))
    (is (= "true" (h "x-openai-internal-codex-responses-lite")))))

;;; ---------------------------------------------------------- 401 retry

(defn- scripted-post
  "A request-fsm/*http-post* answering the n-th call with the n-th STATUSES
   entry (the last repeats); each call's Authorization header lands in SEEN."
  [seen statuses]
  (fn [_url opts]
    (let [n (count (swap! seen conj (get-in opts [:headers "Authorization"])))]
      {:status  (nth statuses (dec n) (peek statuses))
       :headers {}
       :body    (java.io.ByteArrayInputStream. (byte-array 0))})))

(defn- rotating-access
  "An access-fn handing out tokens t1, t2, ... one per call."
  []
  (let [n (atom 0)]
    (fn [] {:token (str "t" (swap! n inc)) :account-id "a"})))

(defn- open [access-fn on-401]
  (#'chatgpt/open-stream {:model "gpt-6-sol" :messages [{:role "user" :content "q"}]}
                         access-fn on-401))

(deftest a-401-refreshes-and-is-retried-once-with-the-fresh-token
  (let [seen (atom []) refreshes (atom 0)]
    (binding [request-fsm/*http-post* (scripted-post seen [401 200])]
      (let [[ch _] (open (rotating-access) #(swap! refreshes inc))]
        (while (clojure.core.async/<!! ch))))
    (is (= ["Bearer t1" "Bearer t2"] @seen) "the retry carries the token read after the refresh")
    (is (= 1 @refreshes))))

(deftest a-second-401-fails-without-another-retry
  (let [seen (atom []) refreshes (atom 0)
        e    (binding [request-fsm/*http-post* (scripted-post seen [401 401])]
               (try (open (rotating-access) #(swap! refreshes inc)) nil
                    (catch clojure.lang.ExceptionInfo e e)))]
    (is (= 401 (:status (ex-data e))))
    (is (= 2 (count @seen)))
    (is (= 2 @refreshes))))

(deftest only-a-401-is-retried
  (let [seen (atom [])
        e    (binding [request-fsm/*http-post* (scripted-post seen [400])]
               (try (open (rotating-access) (fn [])) nil
                    (catch clojure.lang.ExceptionInfo e e)))]
    (is (= 400 (:status (ex-data e))))
    (is (= 1 (count @seen)))))

(deftest a-capped-call-holds-its-slot-until-the-stream-ends
  ;; an earlier bug report: an opt-in per-subscription cap. The
  ;; stream thread releases the slot before it closes the channel, so a
  ;; drained channel means the slot is back.
  (with-redefs [gate/resolve-chatgpt-cap (constantly 1)]
    (let [sem ^java.util.concurrent.Semaphore (gate/gate :hive-agent.llm.chatgpt/subscription 1)]
      (testing "a streamed call releases its slot when the stream ends"
        (binding [request-fsm/*http-post* (scripted-post (atom []) [200])]
          (let [[ch _] (open (rotating-access) (fn []))]
            (while (clojure.core.async/<!! ch))))
        (is (= 1 (.availablePermits sem))))
      (testing "a failed call releases its slot at once"
        (binding [request-fsm/*http-post* (scripted-post (atom []) [400])]
          (try (open (rotating-access) (fn [])) (catch clojure.lang.ExceptionInfo _expected nil)))
        (is (= 1 (.availablePermits sem)))))))

