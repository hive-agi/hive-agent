(ns hive-agent.llm.reasoning-test
  "Model reasoning survives the loop on every wire: it is read off each
   response shape, kept on the assistant message, and replayed to the wire that
   produced it, in the order the model produced it, and never sent to a wire
   that cannot read it."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.codec.anthropic-body :as acodec]
            [hive-agent.llm.codec.responses :as rcodec]
            [hive-agent.llm.format :as fmt]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.loop.io :as io]))

;;; --------------------------------------------------------------- Anthropic

(def anthropic-response
  {:content [{:type "thinking" :thinking "plan" :signature "sig-1"}
             {:type "text" :text "Looking."}
             {:type "tool_use" :id "t1" :name "ls" :input {}}
             {:type "redacted_thinking" :data "opaque"}
             {:type "thinking" :thinking "" :signature "sig-2"}
             {:type "tool_use" :id "t2" :name "rg" :input {:q "x"}}]
   :stop_reason "tool_use"})

(deftest anthropic-thinking-is-read-with-its-position
  (let [out (fmt/anthropic->openrouter-response anthropic-response)]
    (is (= [{:type "reasoning.text" :format "anthropic-claude-v1" :text "plan" :signature "sig-1" :position 0}
            {:type "reasoning.encrypted" :format "anthropic-claude-v1" :data "opaque" :position 1}
            {:type "reasoning.text" :format "anthropic-claude-v1" :text "" :signature "sig-2" :position 1}]
           (:reasoning_details out)))
    (is (= "plan" (:reasoning out)) "an omitted (empty) block adds no display text")))

(deftest the-loop-keeps-reasoning-on-the-assistant-message
  (let [resp (fmt/anthropic->openrouter-response anthropic-response)
        m    (io/assistant-message resp)]
    (is (= (:reasoning_details resp) (:reasoning_details m)))
    (is (= 2 (count (:tool_calls m))))
    (is (not (contains? (io/assistant-message {:content "hi" :reasoning ""}) :reasoning))
        "blank reasoning is not carried")))

(deftest anthropic-thinking-replays-where-the-model-produced-it
  (let [m    (io/assistant-message (fmt/anthropic->openrouter-response anthropic-response))
        wire (-> (fmt/openrouter->anthropic-messages
                   [{:role "user" :content "go"} m
                    {:role "tool" :tool_call_id "t1" :content "a"}
                    {:role "tool" :tool_call_id "t2" :content "b"}])
                 :messages second :content)]
    (is (= ["thinking" "text" "tool_use" "redacted_thinking" "thinking" "tool_use"]
           (mapv :type wire)))
    (is (= ["sig-1" "sig-2"] (keep :signature wire)))
    (is (= "opaque" (:data (nth wire 3))))))

(deftest a-message-without-thinking-converts-as-before
  (is (= [{:type "text" :text "hi"}]
         (-> (fmt/openrouter->anthropic-messages [{:role "user" :content "q"}
                                                  {:role "assistant" :content "hi"}])
             :messages second :content))))

(deftest adaptive-thinking-is-configured-only-on-request
  (is (nil? (reasoning/anthropic-request-config nil)))
  (let [cfg (reasoning/anthropic-request-config {:effort :high :display :summarized
                                                 :on-prefix-mismatch :drop})]
    (is (= {:thinking {:type "adaptive" :display "summarized"
                       :block_binding {:prefix_mismatch_behavior "drop_block"}}
            :output_config {:effort "high"}}
           cfg))
    (is (= [reasoning/block-binding-beta] (reasoning/anthropic-betas cfg))))
  (let [body (acodec/build-request-body {:model "claude-opus-5-5" :messages [{:role "user" :content "q"}]
                                         :reasoning {:effort :low}})]
    (is (= {:type "adaptive"} (:thinking body)))
    (is (= {:effort "low"} (:output_config body)))
    (is (empty? (reasoning/anthropic-betas body)))))

(deftest streamed-thinking-assembles-into-one-detail
  (let [ch   (async/chan 64)
        bufs (volatile! {})
        sse  ["event: content_block_start"
              "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"thinking\",\"thinking\":\"\",\"signature\":\"\"}}"
              "event: content_block_delta"
              "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"GCD \"}}"
              "event: content_block_delta"
              "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"is 21\"}}"
              "event: content_block_delta"
              "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"signature_delta\",\"signature\":\"EqQ\"}}"
              "event: content_block_stop"
              "data: {\"type\":\"content_block_stop\",\"index\":0}"
              "event: content_block_start"
              "data: {\"type\":\"content_block_start\",\"index\":1,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}"
              "event: content_block_delta"
              "data: {\"type\":\"content_block_delta\",\"index\":1,\"delta\":{\"type\":\"text_delta\",\"text\":\"21\"}}"]]
    (reduce (fn [ev line] (acodec/process-sse-line line ev bufs ch)) nil sse)
    (async/close! ch)
    (let [ds (async/<!! (async/into [] ch))]
      (is (= ["GCD " "is 21"] (keep :reasoning ds)))
      (is (= [{:type "reasoning.text" :format "anthropic-claude-v1" :text "GCD is 21"
               :signature "EqQ" :position 0}]
             (mapcat :reasoning_details ds)))
      (is (= ["21"] (keep :content ds))))))

;;; ----------------------------------------------------- OpenAI Responses

(def reasoning-item
  {:type "reasoning" :id "rs_1" :encrypted_content "enc"
   :summary [{:type "summary_text" :text "Check the file first."}]})

(deftest responses-reasoning-streams-and-is-kept-once
  (let [events [{:type "response.reasoning_summary_text.delta" :delta "Check the "}
                {:type "response.reasoning_summary_text.delta" :delta "file first."}
                {:type "response.output_item.done" :item reasoning-item}
                {:type "response.completed" :response {:output [reasoning-item]}}]
        [_ ds] (reduce (fn [[s ds] e] (let [[s' d] (rcodec/step s e)] [s' (into ds d)]))
                       [rcodec/initial-state []] events)
        out    (rcodec/accumulate ds "gpt-6-sol")]
    (is (= "Check the file first." (:reasoning out)))
    (is (= [{:type "reasoning.encrypted" :format "openai-responses-v1" :id "rs_1"
             :data "enc" :summary "Check the file first."}]
           (:reasoning_details out)) "the completed event does not duplicate it")))

(deftest responses-reasoning-replays-before-the-assistant-output
  (let [m (io/assistant-message
            {:content "" :reasoning_details [(reasoning/responses-item->detail reasoning-item)]
             :tool_calls [{:id "c1" :type "function" :function {:name "ls" :arguments "{}"}}]})
        items (rcodec/message->items m)]
    (is (= ["reasoning" "function_call"] (mapv :type items)))
    (is (= {:type "reasoning" :id "rs_1" :encrypted_content "enc"
            :summary [{:type "summary_text" :text "Check the file first."}]}
           (first items)))))

(deftest responses-always-asks-for-encrypted-reasoning
  (let [b (rcodec/build-body {:model "gpt-6-luna" :messages [{:role "user" :content "q"}]
                              :reasoning {:effort :high}} {})
        l (rcodec/build-body {:model "gpt-5.6-terra" :messages [{:role "user" :content "q"}]} {})]
    (is (= ["reasoning.encrypted_content"] (:include b)))
    (is (= {:summary "auto" :effort "high"} (:reasoning b)))
    (is (= {:summary "auto" :context "all_turns"} (:reasoning l))
        "the Lite projection merges into the reasoning config, it does not replace it")))

(deftest a-wire-never-replays-another-wires-reasoning
  (let [anthropic-detail {:type "reasoning.text" :format "anthropic-claude-v1"
                          :text "x" :signature "s" :position 0}
        m {:role "assistant" :content "ok" :reasoning_details [anthropic-detail]}]
    (is (= ["message"] (mapv :type (rcodec/message->items m))))
    (is (= [{:type "text" :text "ok"}]
           (-> (fmt/openrouter->anthropic-messages
                 [{:role "user" :content "q"}
                  {:role "assistant" :content "ok"
                   :reasoning_details [(reasoning/responses-item->detail reasoning-item)]}])
               :messages second :content)))))

;;; ------------------------------------------------- OpenAI-compatible

(deftest openai-compat-reasoning-goes-back-only-where-accepted
  (let [m {:role "assistant" :content "a" :reasoning "r" :reasoning_details [{:type "reasoning.text"}]}]
    (is (= m (reasoning/outbound-message :openrouter m)))
    (is (= {:role "assistant" :content "a" :reasoning_content "r"}
           (reasoning/outbound-message :moonshot m))
        "kimi wants its reasoning back as reasoning_content")
    (is (= {:role "assistant" :content "a"} (reasoning/outbound-message :groq m)))
    (is (= {:role "user" :content "q" :reasoning "x"}
           (reasoning/outbound-message :groq {:role "user" :content "q" :reasoning "x"}))
        "only assistant messages are touched"))
  (is (= {:reasoning_content "think" :reasoning "think"}
         (reasoning/from-openai-compat {:content "a" :reasoning_content "think"}))))

;;; ----------------------------------------------------------- configuration

(deftest a-request-wins-over-the-operator-config
  (let [config {:anthropic {:effort :high} :responses {:effort "medium" :summary "auto"}}]
    (is (= {:effort :high} (reasoning/for-wire :anthropic {} config)))
    (is (= {:effort :low} (reasoning/for-wire :anthropic {:reasoning {:effort :low}} config)))
    (is (nil? (reasoning/for-wire :anthropic {:reasoning nil} config))
        "an explicit nil on the request turns configured reasoning off")
    (is (= {:effort :medium :summary :auto} (reasoning/for-wire :responses {} config))
        "EDN strings are read as the wire's keywords")
    (is (nil? (reasoning/for-wire :openai-compat {} config)) "nothing configured, nothing sent")))

(deftest a-value-a-wire-does-not-accept-is-refused
  (doseq [[wire opts] [[:anthropic {:effort :ultra}]
                       [:responses {:effort :minimal}]
                       [:openai-compat {:effort :ultra}]
                       [:anthropic {:budget 1000}]
                       [:anthropic "high"]
                       [:bedrock {:effort :high}]]]
    (is (= :reasoning/invalid
           (:error (ex-data (is (thrown? Exception (reasoning/validated wire opts))))))
        (str wire " " opts))))

(deftest display-updates-asks-for-its-beta
  (let [body (acodec/build-request-body {:model "claude-sonnet-5" :messages [{:role "user" :content "q"}]
                                         :reasoning {:display :updates}})]
    (is (= "updates" (get-in body [:thinking :display])))
    (is (= [reasoning/display-updates-beta] (reasoning/anthropic-betas body)))))
