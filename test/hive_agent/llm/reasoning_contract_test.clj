(ns hive-agent.llm.reasoning-contract-test
  "Trifectas (property + golden + mutation) synthesised from the registered
   contracts of hive-agent.llm.reasoning, and its coverage gate."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.llm.reasoning :as r]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [malli.core :as m]))

(deftrifecta-from-schema anthropic-block->detail
  hive-agent.llm.reasoning/anthropic-block->detail
  {:in          [:cat r/AnthropicBlock [:int {:min 0 :max 6}]]
   :out         [:maybe r/Detail]
   :rel         (fn [[block pos] d]
                  (case (:type block)
                    "thinking"          (and (= "reasoning.text" (:type d)) (= pos (:position d))
                                             (= (or (:thinking block) "") (:text d)))
                    "redacted_thinking" (and (= "reasoning.encrypted" (:type d)) (= pos (:position d))
                                             (= (:data block) (:data d)))
                    (nil? d)))
   :golden-path "test/golden/llm/reasoning-anthropic-block-detail.edn"
   :num-tests   100})

(deftrifecta-from-schema detail->anthropic-block
  hive-agent.llm.reasoning/detail->anthropic-block
  {:in          r/Detail
   :out         r/ReplayBlock
   :rel         (fn [d b]
                  (if (= "reasoning.encrypted" (:type d))
                    (= {:type "redacted_thinking" :data (:data d)} b)
                    (= (or (:text d) "") (:thinking b))))
   :golden-path "test/golden/llm/reasoning-detail-anthropic-block.edn"
   :num-tests   100})

(deftrifecta-from-schema anthropic-request-config
  hive-agent.llm.reasoning/anthropic-request-config
  {:in          [:map [:effort {:optional true} [:enum :low :medium :high :xhigh :max]]
                 [:display {:optional true} [:enum :omitted :summarized :updates]]
                 [:on-prefix-mismatch {:optional true} [:enum :error :drop]]]
   :out         r/AnthropicConfig
   :rel         (fn [opts out]
                  (and (= (empty? opts) (nil? out))
                       (= (some-> (:effort opts) name) (get-in out [:output_config :effort]))
                       (= (some-> (:display opts) name) (get-in out [:thinking :display]))
                       (= (case (:on-prefix-mismatch opts) :error "error" :drop "drop_block" nil)
                          (get-in out [:thinking :block_binding :prefix_mismatch_behavior]))))
   :golden-path "test/golden/llm/reasoning-anthropic-request-config.edn"
   :num-tests   100})

(deftrifecta-from-schema responses-request-config
  hive-agent.llm.reasoning/responses-request-config
  {:in          [:map [:effort {:optional true} [:enum :low :medium :high :xhigh :max :ultra]]
                 [:summary {:optional true} [:enum :auto :concise :detailed]]]
   :out         [:map [:include [:= ["reasoning.encrypted_content"]]]
                 [:reasoning [:map [:summary :string] [:effort {:optional true} :string]]]]
   :rel         (fn [{:keys [effort summary]} out]
                  (and (= (name (or summary :auto)) (get-in out [:reasoning :summary]))
                       (= (some-> effort name) (get-in out [:reasoning :effort]))))
   :golden-path "test/golden/llm/reasoning-responses-request-config.edn"
   :num-tests   100})

(deftrifecta-from-schema anthropic-content->details
  hive-agent.llm.reasoning/anthropic-content->details
  {:in          [:vector {:max 8} r/AnthropicBlock]
   :out         [:vector r/Detail]
   :rel         (fn [blocks ds]
                  (and (= (count ds) (count (filter #(#{"thinking" "redacted_thinking"} (:type %)) blocks)))
                       (apply <= 0 (map :position ds))))
   :golden-path "test/golden/llm/reasoning-anthropic-content-details.edn"
   :num-tests   100})

(deftest a-wire-only-replays-its-own-format
  (let [a  {:type "reasoning.text" :format r/anthropic-format :text "t" :signature "s" :position 0}
        o  {:type "reasoning.encrypted" :format r/responses-format :id "rs_1" :data "x"}
        mm {:role "assistant" :content "" :reasoning_details [a o]}]
    (is (m/validate r/Message mm))
    (is (= [o] (r/of-format r/responses-format (r/details mm))))
    (is (= 1 (count (r/responses-input-items mm))))
    (is (= [{:type "thinking" :thinking "t" :signature "s"}]
           (r/anthropic-assistant-content mm [] [])))))

(deftest-contract-coverage reasoning-contract-coverage
  {:paths  ["src/hive_agent/llm/reasoning.clj"]
   :exempt {}})
