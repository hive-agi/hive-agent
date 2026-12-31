(ns hive-agent.loop.window-pressure-test
  "Window pressure: how full the usable window is, from the provider's own count
   when it gave one."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.openrouter :as openrouter]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.context-strategy :as cs]))

(defn- text [n] (apply str (repeat n \x)))

;; ---------------------------------------------------------------------------
;; usable window = window - max output - reserve
;; ---------------------------------------------------------------------------

(deftest the-usable-window-leaves-room-for-the-reply-and-a-reserve
  (testing "both given: plain subtraction"
    (is (= 150000 (cs/usable-window {:model-window 200000 :max-output 40000 :reserve 10000}))))
  (testing "defaults: the 32000 a call asks for, and a twentieth"
    (is (= 158000 (cs/usable-window {:model-window 200000})))
    (is (= 918000 (cs/usable-window {:model-window 1000000}))))
  (testing "a small window is not eaten by the default output"
    (is (= 24000 (cs/usable-window {:context-window 32000 :model-window 128000}))))
  (testing "headroom never takes more than half"
    (is (= 8000 (cs/usable-window {:context-window 16000 :max-output 64000}))))
  (testing "no window, no answer"
    (is (nil? (cs/usable-window {})))
    (is (nil? (cs/usable-window {:max-output 1000})))))

(deftest pressure-is-a-readable-value
  (let [opts {:model-window 200000 :max-output 40000 :reserve 10000}]
    (is (= {:used 75000 :window 200000 :usable 150000
            :fraction 0.375 :fill 0.5 :pressed? false}
           (cs/window-pressure opts 75000)))
    (testing "the bound itself is pressed, one token under it is not"
      (is (false? (:pressed? (cs/window-pressure opts 149999))))
      (is (true? (:pressed? (cs/window-pressure opts 150000)))))
    (testing "an unknown window gives no state, never a guess"
      (is (nil? (cs/window-pressure {} 1000000))))))

(defspec pressure-is-monotone-and-consistent 200
  (prop/for-all [w (gen/choose 1 2000000)
                 a (gen/choose 0 3000000)
                 b (gen/choose 0 3000000)]
    (let [lo (cs/window-pressure {:model-window w} (min a b))
          hi (cs/window-pressure {:model-window w} (max a b))]
      (and (<= 1 (:usable lo) (:window lo))
           (<= (:fill lo) (:fill hi))
           (or (not (:pressed? lo)) (:pressed? hi))
           (= (:pressed? hi) (>= (:used hi) (:usable hi)))))))

;; ---------------------------------------------------------------------------
;; how much is used
;; ---------------------------------------------------------------------------

(deftest used-tokens-prefers-the-larger-of-the-count-and-the-estimate
  (let [result {:role "tool" :tool_call_id "c1" :content (text 4000)}
        history [{:role "user" :content (text 400)} {:role "assistant" :content ""} result]]
    (testing "no usage: the estimate of the whole history"
      (is (= 1100 (cs/used-tokens history {} [result])))
      (is (= 1100 (cs/used-tokens history {:usage {}} [result]))))
    (testing "usage: what the provider counted, plus the results it has not seen"
      (is (= 51200 (cs/used-tokens history {:usage {:prompt_tokens 50000 :completion_tokens 200}}
                                   [result]))))
    (testing "a usage smaller than the estimate does not hide the history"
      (is (= 1100 (cs/used-tokens history {:usage {:prompt_tokens 1}} []))))))

(defn- counted
  "`used-tokens` of a one-message history after RESPONSE, reply tokens included."
  [response]
  (cs/used-tokens [{:role "user" :content "hi"}] response []))

(deftest cached-prompt-tokens-are-counted-once-for-every-provider
  (testing "Anthropic: input_tokens leaves the cache out, the adapter adds it back"
    (is (= 61500 (counted (codec/parse-response
                           (json/write-str
                            {:model "claude-opus-4-7" :stop_reason "end_turn"
                             :content [{:type "text" :text "ok"}]
                             :usage {:input_tokens 1000 :cache_creation_input_tokens 10000
                                     :cache_read_input_tokens 50000 :output_tokens 500}}))))))
  (testing "OpenAI-compatible (Venice, OpenRouter): cached_tokens is a part of prompt_tokens"
    (is (= 61500 (counted (openrouter/parse-response
                           (json/write-str
                            {:model "deepseek-v4-1-flash"
                             :choices [{:message {:role "assistant" :content "ok"}}]
                             :usage {:prompt_tokens 61000 :completion_tokens 500 :total_tokens 61500
                                     :prompt_tokens_details {:cached_tokens 50000}}}))))))
  (testing "DeepSeek's own fields: hit + miss is the prompt, with or without a total"
    (let [split {:prompt_cache_hit_tokens 50000 :prompt_cache_miss_tokens 11000 :completion_tokens 500}]
      (is (= 61500 (counted {:usage split})))
      (is (= 61500 (counted {:usage (assoc split :prompt_tokens 61000)})))))
  (testing "OpenAI Responses, as the codec projects it"
    (is (= 61500 (counted {:usage {:prompt_tokens 61000 :completion_tokens 500 :total_tokens 61500
                                   :prompt_tokens_details {:cached_tokens 50000}}})))))

(deftest a-large-tool-call-counts
  (testing "a file_write carries its weight in the arguments, not in the content"
    (is (= 1000 (cs/used-tokens [{:role "assistant" :content ""
                                  :tool_calls [{:id "c" :function {:name "file_write"
                                                                   :arguments (text 4000)}}]}]
                                nil [])))))
