;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.llm.provider-port-conformance-test
  "The `ILLMProvider` call contract, stated once and run against every provider
   that can be built over stub ports. The request-body half of the contract
   is `hive-agent.llm.provider-conformance-test`. A subject is a map:

     :id       keyword naming the provider and rail
     :build    (fn [backend] provider), BACKEND being a `backend` over a script
     :retries? true when the provider owns the 401 re-credential retry

   A script is a vector of steps, one per backend call: `{:reply reply}` or
   `{:fail status}`. A reply is `{:text string :tool {:name :args}}`."
  (:require [clojure.core.async :as async]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.gemini :as gemini-auth]
            [hive-agent.llm.codec.gemini :as gemini-codec]
            [hive-agent.llm.finish :as finish]
            [hive-agent.llm.gemini :as gemini]
            [hive-agent.llm.kimi :as kimi]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.schema :as schema]
            [malli.core :as m]
            [propolis.core.lifecycle :as lifecycle])
  (:import [java.io ByteArrayInputStream]))

;; =============================================================================
;; Scripted backend
;; =============================================================================

(defn- backend
  "A scripted backend: `:next!` pops the next step of SCRIPT (throwing an
   ex-info carrying `:status` for a `:fail` step) and `:calls` records what
   each call was given."
  [script]
  (let [steps (atom (vec script))
        calls (atom [])]
    {:calls calls
     :next! (fn [seen]
              (swap! calls conj seen)
              (let [[step] (first (swap-vals! steps #(vec (rest %))))]
                (when-let [status (:fail step)]
                  (throw (ex-info "backend refused" {:status status})))
                (:reply step)))}))

(defn- canonical-reply
  "REPLY in the canonical shape an OpenAI-compatible transport answers with."
  [{:keys [text tool]}]
  (cond-> {:role "assistant" :content text}
    tool (assoc :tool_calls [{:id "call_1" :type "function"
                              :function {:name (:name tool)
                                         :arguments (json/write-str (:args tool))}}])))

(defn- canonical-stream
  "REPLY as a closed channel of canonical deltas, the text split in two."
  [{:keys [text]}]
  (let [half (quot (count text) 2)]
    (async/to-chan! [{:role "assistant" :content (subs text 0 half)}
                     {:role "assistant" :content (subs text half)}
                     {:role "assistant" :finish_reason "stop"}])))

(defn- code-assist-json
  "REPLY as a Code Assist `generateContent` response body."
  [{:keys [text tool]}]
  (json/write-str
   {:response {:candidates [{:content {:parts (cond-> [{:text text}]
                                                tool (conj {:functionCall tool}))}}]
               :usageMetadata {:promptTokenCount 1 :candidatesTokenCount 1
                               :totalTokenCount 2}}}))

(defn- code-assist-sse
  "REPLY as a Code Assist SSE body, the text split across two events."
  [{:keys [text]}]
  (let [half  (quot (count text) 2)
        event (fn [part extra]
                (str "data: "
                     (json/write-str {:response {:candidates [(merge {:content {:parts [{:text part}]}}
                                                                     extra)]}})
                     "\n\n"))]
    (ByteArrayInputStream.
     (.getBytes (str (event (subs text 0 half) {})
                     (event (subs text half) {:finishReason "STOP"}))
                "UTF-8"))))

;; =============================================================================
;; Subjects
;; =============================================================================

(defn- gemini-oauth
  "Gemini on the Code Assist rail, its transport answered by BACKEND."
  [{:keys [next!]}]
  (gemini/make-provider
   {:access-fn (fn [] {:token "tok" :project-id "proj"
                       :endpoint gemini-auth/default-endpoint})
    :on-401    (fn [] nil)
    :request   (fn [headers body stream? opts]
                 (let [reply (next! {:model (:model body) :stream? stream?
                                     :url (:url opts) :headers headers})]
                   {:status 200
                    :body   (if stream? (code-assist-sse reply) (code-assist-json reply))}))}))

(defn- gemini-api-key
  "Gemini with no login and an explicit key, the shim answered by BACKEND."
  [{:keys [next!]}]
  (gemini/make-provider
   {:location  (fn [] {:file (io/file "/nonexistent/oauth_creds.json")})
    :read-auth (constantly nil)
    :complete  (fn [params] (canonical-reply (next! (select-keys params [:model :provider]))))
    :stream    (fn [params] (canonical-stream (next! (select-keys params [:model :provider]))))}))

(defn- kimi
  "Kimi over a stub credential store, its transport answered by BACKEND."
  [{:keys [next!]}]
  (kimi/make-provider
   {:host-facts (constantly {})
    :location   (constantly {})
    :access     (fn [_ _] {:token "tok" :base-url "http://kimi.invalid"})
    :complete   (fn [params] (canonical-reply (next! (select-keys params [:model :provider]))))
    :stream     (fn [params] (canonical-stream (next! (select-keys params [:model :provider]))))}))

(def subjects
  [{:id :gemini/oauth   :build gemini-oauth   :model "gemini:gemini-4-hydrogen"
    :bare-model "gemini-4-hydrogen" :retries? true}
   {:id :gemini/api-key :build gemini-api-key :model "google/gemini-2.5-flash"
    :bare-model "gemini-2.5-flash" :params {:api-key "k-1"}}
   {:id :kimi           :build kimi           :model "kimi:kimi-for-coding"
    :bare-model "kimi-for-coding" :retries? true}])

;; =============================================================================
;; The contract
;; =============================================================================

(def Reply
  "What `chat-completion` answers with: an assistant `CanonicalMessage`."
  [:and schema/CanonicalMessage [:map [:role [:= "assistant"]]]])

(def Delta
  "One chunk a `chat-completion-stream` channel yields."
  [:map {:closed false}
   [:role {:optional true} [:= "assistant"]]
   [:content {:optional true} [:maybe :string]]
   [:tool_calls {:optional true} [:vector :map]]
   [:finish_reason {:optional true} [:maybe :string]]])

(defn- request [{:keys [model params]}]
  (merge {:model model :messages [{:role "user" :content "ping"}]} params))

(defn- drain
  "Every value of CH until it closes, or `::timeout` after 5 s."
  [ch]
  (let [deadline (async/timeout 5000)]
    (loop [acc []]
      (let [[v port] (async/alts!! [ch deadline])]
        (cond
          (= port deadline) ::timeout
          (nil? v)          acc
          :else             (recur (conj acc v)))))))

(defn- with-subject
  "Run F on SUBJECT's provider and backend over SCRIPT, under a key-less
   environment so only the subject's own ports credential it."
  [subject script f]
  (binding [gemini/*env* (constantly nil)
            gemini/*stored-secret* (constantly nil)]
    (let [b (backend script)]
      (f ((:build subject) b) b))))

(deftest a-completion-is-an-assistant-canonical-message
  (doseq [subject subjects]
    (testing (:id subject)
      (with-subject subject [{:reply {:text "PONG"}}]
        (fn [provider _]
          (let [out (proto/chat-completion provider (request subject))]
            (is (m/validate Reply out) (pr-str (m/explain Reply out)))
            (is (= "PONG" (:content out)))))))))

(deftest a-tool-call-arrives-in-the-canonical-shape
  (doseq [subject subjects]
    (testing (:id subject)
      (with-subject subject [{:reply {:text "ok" :tool {:name "bash" :args {:cmd "ls"}}}}]
        (fn [provider _]
          (let [out  (proto/chat-completion provider (request subject))
                call (first (:tool_calls out))]
            (is (m/validate Reply out) (pr-str (m/explain Reply out)))
            (is (= 1 (count (:tool_calls out))))
            (is (= "bash" (get-in call [:function :name])))
            (is (= {"cmd" "ls"} (json/read-str (get-in call [:function :arguments]))))))))))

(deftest a-stream-is-a-channel-of-deltas-that-closes
  (doseq [subject subjects]
    (testing (:id subject)
      (with-subject subject [{:reply {:text "PONG"}}]
        (fn [provider _]
          (let [ch     (proto/chat-completion-stream provider (request subject))
                deltas (drain ch)]
            (is (satisfies? clojure.core.async.impl.protocols/ReadPort ch))
            (is (not= ::timeout deltas) "the channel closes")
            (when (vector? deltas)
              (is (seq deltas))
              (is (every? #(m/validate Delta %) deltas) (pr-str deltas))
              (is (= "PONG" (apply str (keep :content deltas)))
                  "the deltas concatenate to the completion's content")
              (is (nil? (async/poll! ch)) "nothing follows the close"))))))))

(deftest the-routing-prefix-never-reaches-the-backend
  (doseq [subject subjects]
    (testing (:id subject)
      (with-subject subject [{:reply {:text "PONG"}}]
        (fn [provider {:keys [calls]}]
          (proto/chat-completion provider (request subject))
          (is (= [(:bare-model subject)] (mapv :model @calls))))))))

(deftest a-401-is-retried-once-with-a-fresh-credential
  (doseq [subject (filter :retries? subjects)]
    (testing (:id subject)
      (with-subject subject [{:fail 401} {:reply {:text "PONG"}}]
        (fn [provider {:keys [calls]}]
          (is (= "PONG" (:content (proto/chat-completion provider (request subject)))))
          (is (= 2 (count @calls)))))
      (with-subject subject [{:fail 401} {:fail 401} {:reply {:text "never"}}]
        (fn [provider {:keys [calls]}]
          (is (= 401 (try (proto/chat-completion provider (request subject))
                          nil
                          (catch clojure.lang.ExceptionInfo e (:status (ex-data e))))))
          (is (= 2 (count @calls)) "a second 401 is the caller's"))))))

(deftest a-backend-failure-reaches-the-caller
  (doseq [subject subjects]
    (testing (:id subject)
      (with-subject subject [{:fail 500}]
        (fn [provider {:keys [calls]}]
          (is (= 500 (try (proto/chat-completion provider (request subject))
                          nil
                          (catch clojure.lang.ExceptionInfo e (:status (ex-data e))))))
          (is (= 1 (count @calls)) "a non-401 failure is not retried here"))))))

(deftest a-finish-reason-is-canonical-and-projects-onto-a-propolis-stop-reason
  (doseq [subject subjects]
    (testing (:id subject)
      (with-subject subject [{:reply {:text "PONG"}} {:reply {:text "PONG"}}]
        (fn [provider _]
          (let [out     (proto/chat-completion provider (request subject))
                deltas  (drain (proto/chat-completion-stream provider (request subject)))
                reasons (keep :finish_reason (cons out (when (vector? deltas) deltas)))]
            (doseq [r reasons]
              (is (m/validate finish/FinishReason r) (pr-str r))
              (is (contains? (set lifecycle/acp-stop-reasons) (finish/stop-reason r))
                  "a plain reply ends the turn with an ACP StopReason"))))))))

(deftest the-finish-vocabulary-is-read-through-the-propolis-table
  (is (every? (set lifecycle/acp-stop-reasons) (vals finish/stop-reasons)))
  (is (every? #(m/validate lifecycle/StopReason %) (vals finish/stop-reasons)))
  (is (nil? (finish/stop-reason "tool_calls")) "a tool hand-off ends no turn")
  (is (nil? (finish/stop-reason nil)))
  (is (every? #(m/validate finish/FinishReason %) (vals gemini-codec/finish-reasons))
      "every Gemini finishReason lands inside the canonical vocabulary")
  (doseq [[wire canonical] gemini-codec/finish-reasons]
    (is (= canonical (gemini-codec/finish-reason-of {:finishReason wire} false)) wire)
    (is (some? (lifecycle/stop-reason->work-state (finish/stop-reason canonical))) wire)))

(deftest a-gemini-safety-stop-is-a-refusal-not-a-clean-stop
  (doseq [wire ["SAFETY" "RECITATION" "PROHIBITED_CONTENT" "BLOCKLIST" "SPII"]]
    (let [reply (gemini-codec/parse-response
                 (json/write-str {:response {:candidates [{:content {:parts []}
                                                           :finishReason wire}]}}))
          [_ deltas] (gemini-codec/step gemini-codec/initial-state
                                        {:response {:candidates [{:finishReason wire}]}})]
      (is (= "content_filter" (:finish_reason reply)) wire)
      (is (= "refusal" (finish/stop-reason (:finish_reason reply))) wire)
      (is (= ["content_filter"] (keep :finish_reason deltas)) wire)))
  (is (= "stop" (gemini-codec/finish-reason-of {:finishReason "STOP"} false)))
  (is (= "stop" (gemini-codec/finish-reason-of {:finishReason "SOMETHING_NEW"} false)))
  (is (= "length" (gemini-codec/finish-reason-of {:finishReason "MAX_TOKENS"} false)))
  (is (= "tool_calls" (gemini-codec/finish-reason-of {:finishReason "STOP"} true)))
  (is (nil? (gemini-codec/finish-reason-of {} false))))

(deftest every-subject-satisfies-the-protocol
  (doseq [subject subjects]
    (testing (:id subject)
      (with-subject subject []
        (fn [provider _]
          (is (satisfies? proto/ILLMProvider provider)))))))
