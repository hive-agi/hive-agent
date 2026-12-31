(ns hive-agent.llm.format-test
  "Tests for OpenRouter ↔ Anthropic format conversion.

   Covers:
   - Message conversion (system extraction, tool_call→tool_use, tool results)
   - Response conversion (content blocks, usage mapping)
   - Tool definition conversion
   - SSE event→delta conversion
   - Round-trip fidelity"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-agent.llm.format :as fmt]))

;; =============================================================================
;; openrouter->anthropic-messages
;; =============================================================================

(deftest test-system-message-extraction
  (testing "System messages extracted to top-level"
    (let [messages [{:role "system" :content "You are helpful."}
                    {:role "user" :content "Hello"}]
          result (fmt/openrouter->anthropic-messages messages)]
      (is (= "You are helpful." (:system result)))
      (is (= 1 (count (:messages result))))
      (is (= "user" (-> result :messages first :role)))))

  (testing "Multiple system messages joined"
    (let [messages [{:role "system" :content "Part 1."}
                    {:role "system" :content "Part 2."}
                    {:role "user" :content "Go"}]
          result (fmt/openrouter->anthropic-messages messages)]
      (is (= "Part 1.\n\nPart 2." (:system result)))
      (is (= 1 (count (:messages result))))))

  (testing "No system messages"
    (let [messages [{:role "user" :content "Hello"}]
          result (fmt/openrouter->anthropic-messages messages)]
      (is (nil? (:system result)))
      (is (= 1 (count (:messages result)))))))

(deftest test-user-message-conversion
  (testing "String content → content blocks"
    (let [messages [{:role "user" :content "Hello world"}]
          result (fmt/openrouter->anthropic-messages messages)
          msg (first (:messages result))]
      (is (= "user" (:role msg)))
      (is (= [{:type "text" :text "Hello world"}] (:content msg))))))

(deftest test-assistant-message-conversion
  (testing "Text-only assistant"
    (let [messages [{:role "assistant" :content "Sure!"}]
          result (fmt/openrouter->anthropic-messages messages)
          msg (first (:messages result))]
      (is (= "assistant" (:role msg)))
      (is (= [{:type "text" :text "Sure!"}] (:content msg)))))

  (testing "Assistant with tool_calls"
    (let [messages [{:role "assistant"
                     :content "Let me check."
                     :tool_calls [{:id "call_1"
                                   :type "function"
                                   :function {:name "read_file"
                                              :arguments "{\"path\":\"/tmp/x\"}"}}]}]
          result (fmt/openrouter->anthropic-messages messages)
          msg (first (:messages result))
          blocks (:content msg)]
      (is (= 2 (count blocks)))
      (is (= "text" (-> blocks first :type)))
      (is (= "tool_use" (-> blocks second :type)))
      (is (= "read_file" (-> blocks second :name)))
      (is (= {:path "/tmp/x"} (-> blocks second :input)))))

  (testing "Assistant with empty content + tool_calls"
    (let [messages [{:role "assistant"
                     :content ""
                     :tool_calls [{:id "call_1"
                                   :function {:name "bash"
                                              :arguments "{\"cmd\":\"ls\"}"}}]}]
          result (fmt/openrouter->anthropic-messages messages)
          msg (first (:messages result))
          blocks (:content msg)]
      (is (= 1 (count blocks)))
      (is (= "tool_use" (-> blocks first :type))))))

(deftest test-tool-result-conversion
  (testing "Single tool result → user message with tool_result block"
    (let [messages [{:role "tool"
                     :tool_call_id "call_1"
                     :content "file contents here"}]
          result (fmt/openrouter->anthropic-messages messages)
          msg (first (:messages result))]
      (is (= "user" (:role msg)))
      (is (= 1 (count (:content msg))))
      (is (= "tool_result" (-> msg :content first :type)))
      (is (= "call_1" (-> msg :content first :tool_use_id)))))

  (testing "Consecutive tool results grouped into single user message"
    (let [messages [{:role "tool" :tool_call_id "call_1" :content "result 1"}
                    {:role "tool" :tool_call_id "call_2" :content "result 2"}]
          result (fmt/openrouter->anthropic-messages messages)
          msgs (:messages result)]
      (is (= 1 (count msgs)))
      (is (= 2 (count (-> msgs first :content))))
      (is (every? #(= "tool_result" (:type %)) (-> msgs first :content))))))

(deftest test-full-conversation-conversion
  (testing "System + user + assistant + tool results + user"
    (let [messages [{:role "system" :content "Be helpful."}
                    {:role "user" :content "Read /tmp/x"}
                    {:role "assistant"
                     :content ""
                     :tool_calls [{:id "call_1"
                                   :function {:name "read_file"
                                              :arguments "{\"path\":\"/tmp/x\"}"}}]}
                    {:role "tool" :tool_call_id "call_1" :content "hello"}
                    {:role "user" :content "Thanks!"}]
          result (fmt/openrouter->anthropic-messages messages)]
      (is (= "Be helpful." (:system result)))
      (is (= 4 (count (:messages result))))
      (is (= ["user" "assistant" "user" "user"]
             (mapv :role (:messages result)))))))

;; =============================================================================
;; anthropic->openrouter-response
;; =============================================================================

(deftest test-text-response-conversion
  (testing "Simple text response"
    (let [anthropic {:content [{:type "text" :text "Hello!"}]
                     :usage {:input_tokens 10 :output_tokens 5}
                     :model "claude-sonnet-4-20250514"
                     :stop_reason "end_turn"}
          result (fmt/anthropic->openrouter-response anthropic)]
      (is (= "assistant" (:role result)))
      (is (= "Hello!" (:content result)))
      (is (nil? (:tool_calls result)))
      (is (= 10 (-> result :usage :prompt_tokens)))
      (is (= 5 (-> result :usage :completion_tokens)))
      (is (= 15 (-> result :usage :total_tokens)))
      (is (= "stop" (:finish_reason result))))))

(deftest test-tool-use-response-conversion
  (testing "Response with tool_use blocks"
    (let [anthropic {:content [{:type "text" :text "Let me read that."}
                               {:type "tool_use"
                                :id "toolu_01"
                                :name "read_file"
                                :input {:path "/tmp/x"}}]
                     :model "claude-sonnet-4-20250514"
                     :stop_reason "tool_use"}
          result (fmt/anthropic->openrouter-response anthropic)]
      (is (= "Let me read that." (:content result)))
      (is (= 1 (count (:tool_calls result))))
      (let [tc (first (:tool_calls result))]
        (is (= "toolu_01" (:id tc)))
        (is (= "function" (:type tc)))
        (is (= "read_file" (-> tc :function :name)))
        ;; clojure.data.json escapes forward slashes
        (is (= {:path "/tmp/x"} (json/read-str (-> tc :function :arguments) :key-fn keyword))))
      (is (= "tool_calls" (:finish_reason result))))))

(deftest test-stop-reason-mapping
  (testing "end_turn → stop"
    (is (= "stop" (:finish_reason (fmt/anthropic->openrouter-response
                                   {:content [] :stop_reason "end_turn"})))))
  (testing "tool_use → tool_calls"
    (is (= "tool_calls" (:finish_reason (fmt/anthropic->openrouter-response
                                         {:content [] :stop_reason "tool_use"})))))
  (testing "max_tokens → length"
    (is (= "length" (:finish_reason (fmt/anthropic->openrouter-response
                                     {:content [] :stop_reason "max_tokens"}))))))

;; =============================================================================
;; openrouter->anthropic-tools
;; =============================================================================

(deftest test-tool-definition-conversion
  (testing "Single tool conversion"
    (let [or-tool {:type "function"
                   :function {:name "read_file"
                              :description "Read a file"
                              :parameters {:type "object"
                                           :properties {:path {:type "string"}}
                                           :required ["path"]}}}
          result (fmt/openrouter->anthropic-tool or-tool)]
      (is (= "read_file" (:name result)))
      (is (= "Read a file" (:description result)))
      (is (= {:type "object"
              :properties {:path {:type "string"}}
              :required ["path"]}
             (:input_schema result)))))

  (testing "Batch conversion"
    (let [tools [{:type "function" :function {:name "a" :description "A" :parameters {}}}
                 {:type "function" :function {:name "b" :description "B" :parameters {}}}]
          result (fmt/openrouter->anthropic-tools tools)]
      (is (= 2 (count result)))
      (is (= ["a" "b"] (mapv :name result))))))

;; =============================================================================
;; SSE Event → Delta
;; =============================================================================

(deftest test-text-delta-event
  (testing "content_block_delta with text"
    (let [delta (fmt/anthropic-sse-event->delta
                 "content_block_delta"
                 {:type "content_block_delta"
                  :index 0
                  :delta {:type "text_delta" :text "Hello"}})]
      (is (= {:role "assistant" :content "Hello"} delta)))))

(deftest test-tool-use-start-event
  (testing "content_block_start with tool_use"
    (let [delta (fmt/anthropic-sse-event->delta
                 "content_block_start"
                 {:type "content_block_start"
                  :index 1
                  :content_block {:type "tool_use"
                                  :id "toolu_01"
                                  :name "read_file"}})]
      (is (= "toolu_01" (-> delta :_tool_use_start :id)))
      (is (= "read_file" (-> delta :_tool_use_start :name)))
      (is (= 1 (:_block_index delta))))))

(deftest test-input-json-delta-event
  (testing "content_block_delta with input_json_delta"
    (let [delta (fmt/anthropic-sse-event->delta
                 "content_block_delta"
                 {:type "content_block_delta"
                  :index 1
                  :delta {:type "input_json_delta"
                          :partial_json "{\"pa"}})]
      (is (= "{\"pa" (:_input_json_delta delta)))
      (is (= 1 (:_block_index delta))))))

(deftest test-message-delta-event
  (testing "message_delta with stop_reason"
    (let [delta (fmt/anthropic-sse-event->delta
                 "message_delta"
                 {:type "message_delta"
                  :delta {:stop_reason "end_turn"}
                  :usage {:output_tokens 42}})]
      (is (= "stop" (:finish_reason delta))))))

(deftest test-irrelevant-events
  (testing "message_start returns nil"
    (is (nil? (fmt/anthropic-sse-event->delta "message_start" {}))))
  (testing "message_stop returns nil"
    (is (nil? (fmt/anthropic-sse-event->delta "message_stop" {}))))
  (testing "ping returns nil"
    (is (nil? (fmt/anthropic-sse-event->delta "ping" {})))))

;; =============================================================================
;; BB-LING-400 regressions — the wire never carries a role Anthropic rejects
;; =============================================================================

(deftest string-keyed-messages-convert-identically
  (testing "a producer emitting string keys converts like one emitting keywords"
    (let [kw  [{:role "system" :content "sys"}
               {:role "user" :content "hi"}
               {:role "assistant" :content "calling"
                :tool_calls [{:id "t1" :type "function"
                              :function {:name "f" :arguments "{}"}}]}
               {:role "tool" :tool_call_id "t1" :content "res"}]
          str [{"role" "system" "content" "sys"}
               {"role" "user" "content" "hi"}
               {"role" "assistant" "content" "calling"
                "tool_calls" [{"id" "t1" "type" "function"
                               "function" {"name" "f" "arguments" "{}"}}]}
               {"role" "tool" "tool_call_id" "t1" "content" "res"}]]
      (is (= (fmt/openrouter->anthropic-messages kw)
             (fmt/openrouter->anthropic-messages str)))))

  (testing "string-keyed system text still lands top-level, not in :messages"
    (let [result (fmt/openrouter->anthropic-messages
                  [{"role" "system" "content" "sys"} {"role" "user" "content" "hi"}])]
      (is (= "sys" (:system result)))
      (is (= 1 (count (:messages result))))))

  (testing "a keyword role spelling is accepted"
    (let [result (fmt/openrouter->anthropic-messages [{:role :user :content "kw"}])]
      (is (= "user" (-> result :messages first :role))))))

(deftest no-message-ever-carries-an-invalid-role
  (testing "an unknown role fails locally instead of reaching the wire"
    (let [e (is (thrown? clojure.lang.ExceptionInfo
                         (fmt/openrouter->anthropic-messages
                          [{:role "user" :content "hi"}
                           {:role "developer" :content "x"}])))]
      (is (= :messages/unroutable-role (:reason (ex-data e))))
      (is (= 1 (:index (ex-data e))))
      (is (= "developer" (:role (ex-data e))))))

  (testing "a message with no role at all is equally rejected"
    (is (= :messages/unroutable-role
           (:reason (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                          (fmt/openrouter->anthropic-messages
                                           [{:content "roleless"}]))))))))

  (testing "the whole array being empty of content is rejected, not sent"
    (is (= :messages/empty-after-conversion
           (:reason (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                          (fmt/openrouter->anthropic-messages
                                           [{:role "user" :content ""}])))))))))

(deftest empty-content-messages-are-dropped
  (testing "an assistant turn with neither content nor tool_calls is dropped"
    (let [result (fmt/openrouter->anthropic-messages
                  [{:role "user" :content "hi"} {:role "assistant"}])]
      (is (= 1 (count (:messages result))))
      (is (= "user" (-> result :messages first :role)))))

  (testing "every surviving message carries at least one content block"
    (let [result (fmt/openrouter->anthropic-messages
                  [{:role "user" :content "hi"}
                   {:role "assistant" :content ""}
                   {:role "user" :content "again"}])]
      (is (every? #(seq (:content %)) (:messages result))))))
