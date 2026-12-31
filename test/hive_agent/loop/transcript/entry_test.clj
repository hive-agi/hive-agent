(ns hive-agent.loop.transcript.entry-test
  "A ling's thoughts and behaviour survive into the transcript: reasoning from
   every wire, tool calls with redacted arguments, and tool-result rows that
   name their call, tool, outcome and duration. The fold is pure; the store
   leg uses a reify'd ITranscriptStore stub and a real Datalevin dir."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.codec.responses :as rcodec]
            [hive-agent.llm.format :as fmt]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.loop.transcript.datalevin-store :as dl]
            [hive-agent.loop.transcript.entry :as entry]
            [hive-agent.loop.transcript.store :as store]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Provider normalisers → thinking
;; =============================================================================

(deftest anthropic-thinking-reaches-the-entry
  (let [msg (fmt/anthropic->openrouter-response
             {:content [{:type "thinking" :thinking "first I list files" :signature "s"}
                        {:type "redacted_thinking" :data "opaque-bytes"}
                        {:type "tool_use" :id "toolu_1" :name "ls" :input {:path "."}}]
              :stop_reason "tool_use"})
        e   (entry/message-entry msg {})]
    (is (= "first I list files" (:thinking e)))
    (is (not (str/includes? (:thinking e) "opaque-bytes"))
        "encrypted reasoning is never stored")
    (is (= "" (:content e)) "a tool-only turn still has no text")
    (is (= [{:id "toolu_1" :name "ls" :arguments "{\"path\":\".\"}"}]
           (entry/tool-call-summaries msg)))))

(deftest responses-reasoning-summary-reaches-the-entry
  (let [msg (rcodec/accumulate
             [{:role "assistant"
               :reasoning_details [{:type "reasoning.encrypted" :format "openai-responses-v1"
                                    :id "rs_1" :data "enc" :summary "Plan: read then edit."}]}
              {:role "assistant" :content "Done."}]
             "gpt-5")]
    (is (= "Plan: read then edit." (entry/thinking-of msg)))))

(deftest openai-compat-reasoning-content-reaches-the-entry
  (let [msg (openrouter/parse-response
             "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\",\"reasoning_content\":\"kimi thought\"}}]}")]
    (is (= "kimi thought" (entry/thinking-of msg)))))

(deftest thinking-is-bounded
  (let [t (entry/thinking-of {:reasoning (apply str (repeat 20000 "x"))})]
    (is (< (count t) (+ entry/max-thinking-chars 20)))
    (is (str/ends-with? t "[truncated]"))))

(deftest no-reasoning-no-thinking-key
  (is (nil? (entry/thinking-of {:role "assistant" :content "hi"})))
  (is (not (contains? (entry/message-entry {:role "assistant" :content "hi"} {}) :thinking))))

;; =============================================================================
;; Redaction
;; =============================================================================

(deftest secret-keys-are-masked
  (let [out (entry/redact-arguments
             "{\"cmd\":\"ls\",\"api_key\":\"abc123\",\"Authorization\":\"Bearer zzz\",\"password\":\"p\\\"w\"}")]
    (is (str/includes? out "\"cmd\":\"ls\""))
    (is (not (str/includes? out "abc123")))
    (is (not (str/includes? out "zzz")))
    (is (not (str/includes? out "p\\\"w")))
    (is (= 3 (count (re-seq #"<redacted>" out))))))

(deftest secret-shapes-are-masked-anywhere
  (let [out (entry/redact-arguments
             "{\"command\":\"curl -H 'x: sk-abcdefghijklmnop1234' https://x\"}")]
    (is (not (str/includes? out "sk-abcdefghijklmnop1234")))
    (is (str/includes? out "curl"))))

(deftest arguments-are-bounded
  (is (< (count (entry/redact-arguments (str "{\"a\":\"" (apply str (repeat 9000 "y")) "\"}")))
         (+ entry/max-argument-chars 20)))
  (is (nil? (entry/redact-arguments nil))))

;; =============================================================================
;; Tool results
;; =============================================================================

(def asst
  {:role "assistant" :content ""
   :tool_calls [{:id "c1" :type "function" :function {:name "read_file" :arguments "{\"path\":\"a\"}"}}
                {:id "c2" :type "function" :function {:name "bash" :arguments "{\"command\":\"false\"}"}}]})

(deftest tool-result-names-its-call
  (let [calls (entry/calls-by-id [asst])
        ok    (with-meta {:role "tool" :tool_call_id "c1" :content "file body"}
                {entry/duration-meta-key 42})
        bad   {:role "tool" :tool_call_id "c2" :content "Error: exit 1"}]
    (is (= {:tool-call-id "c1" :tool-name "read_file" :ok? true :duration-ms 42}
           (entry/tool-result-facts ok calls)))
    (is (= {:tool-call-id "c2" :tool-name "bash" :ok? false}
           (entry/tool-result-facts bad calls)))
    (is (nil? (entry/tool-result-facts asst calls)))))

;; =============================================================================
;; The fold
;; =============================================================================

(deftest exchange-entries-fold
  (let [msgs     [{:role "user" :content "task"}
                  (assoc asst :reasoning "I should read a")
                  {:role "tool" :tool_call_id "c1" :content "body"}
                  {:role "tool" :tool_call_id "c2" :content "Error: nope"}]
        response {:role "assistant" :content "done" :reasoning "all read"}
        es       (entry/exchange-entries msgs 1 response)]
    (testing "only messages past the high-water mark, then the response"
      (is (= [:assistant :tool :tool :assistant] (mapv :role es))))
    (testing "assistant rows carry reasoning and tool calls"
      (is (= "I should read a" (:thinking (first es))))
      (is (= 2 (count (:tool-calls (first es)))))
      (is (= "all read" (:thinking (last es)))))
    (testing "tool rows name call, tool and outcome"
      (is (= ["c1" "read_file" true] ((juxt :tool-call-id :tool-name :ok?) (nth es 1))))
      (is (= ["c2" "bash" false] ((juxt :tool-call-id :tool-name :ok?) (nth es 2)))))
    (testing "an error response records a :system row"
      (is (= :system (:role (last (entry/exchange-entries msgs 4 {:error {:reason :x}}))))))))

;; =============================================================================
;; normalize-entry → store (DIP: a reify'd port captures what is appended)
;; =============================================================================

(defn- capturing-store [sink]
  (reify store/ITranscriptStore
    (append-entry! [_ e] (swap! sink conj e) (r/ok e))
    (transcript-since [_ _] (r/ok @sink))
    (query-by-agent [_ _] (r/ok @sink))
    (query-by-time-range [_ _ _] (r/ok @sink))
    (fork-from-cursor [_ _] (r/err :transcript-store/unsupported {}))
    (close! [_] (r/ok {:closed? true}))))

(deftest normalize-entry-is-additive
  (let [sink (atom [])
        st   (capturing-store sink)
        asst (store/normalize-entry
              {:role "assistant" :content ""
               :thinking "why"
               :tool_calls [{:id "c9" :function {:name "bash" :arguments "{\"token\":\"t0p\"}"}}]}
              {:agent-id "a" :turn 3})
        tool (store/normalize-entry
              {:role "tool" :content "Error: x" :tool-call-id "c9" :tool-name "bash"
               :ok? false :duration-ms 17}
              {:agent-id "a" :turn 3})
        old  (store/normalize-entry {:role "user" :content "hi"} {:agent-id "a"})]
    (store/append-entry! st asst)
    (is (= "why" (:transcript/thinking (first @sink))))
    (is (= "c9" (get-in asst [:transcript/tool-calls 0 :tool-call/id])))
    (is (= "{\"token\":\"<redacted>\"}" (get-in asst [:transcript/tool-calls 0 :tool-call/arguments])))
    (is (= {:transcript/tool-call-id "c9" :transcript/tool-name "bash"
            :transcript/tool-ok? false :transcript/tool-duration-ms 17}
           (select-keys tool [:transcript/tool-call-id :transcript/tool-name
                              :transcript/tool-ok? :transcript/tool-duration-ms])))
    (testing "an entry without the new facts gains no new keys"
      (is (= #{:transcript/agent-id :transcript/turn :transcript/role :transcript/content
               :transcript/cost-usd :transcript/timestamp}
             (set (keys old)))))))

(deftest datalevin-persists-the-new-fields
  (let [dir (str (System/getProperty "java.io.tmpdir") "/tt-thoughts-" (System/nanoTime))
        res (dl/make-store {:agent-id "thinker" :dir dir})]
    (if-not (r/ok? res)
      (is true "datalevin unavailable; skipped")
      (let [st (:ok res)]
        (try
          (store/append-entry! st (store/normalize-entry
                                   {:role "assistant" :content "" :thinking "plan"
                                    :tool_calls [{:id "c1" :function {:name "ls" :arguments "{}"}}]}
                                   {:agent-id "thinker" :turn 1}))
          (store/append-entry! st (store/normalize-entry
                                   {:role "tool" :content "x" :tool-call-id "c1" :tool-name "ls"
                                    :ok? true :duration-ms 5}
                                   {:agent-id "thinker" :turn 2}))
          (store/append-entry! st (store/normalize-entry {:role "user" :content "legacy"}
                                                         {:agent-id "thinker" :turn 0}))
          (let [es (:ok (store/query-by-agent st "thinker"))
                by (into {} (map (juxt :transcript/turn identity)) es)]
            (is (= 3 (count es)))
            (is (= "legacy" (:transcript/content (get by 0))) "an old-shape entry still reads")
            (is (= "plan" (:transcript/thinking (get by 1))))
            (is (= "c1" (get-in by [1 :transcript/tool-calls 0 :tool-call/id])))
            (is (= ["c1" "ls" true 5]
                   ((juxt :transcript/tool-call-id :transcript/tool-name
                          :transcript/tool-ok? :transcript/tool-duration-ms)
                    (get by 2)))))
          (finally (store/close! st)))))))
