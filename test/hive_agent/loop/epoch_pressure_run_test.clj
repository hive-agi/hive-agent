(ns hive-agent.loop.epoch-pressure-run-test
  "The epoch triggers through `run-agent` itself, with a scripted model: what the
   model is really sent, turn by turn."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.compress.mask :as mask]
            [hive-agent.compression.fsm :as fsm]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.openrouter :as llm]
            [hive-agent.loop.core :as loop-core]
            [hive-agent.tools.bridge :as bridge]))

(def ^:private turns 40)

(defn- prompts
  "Every prompt a run of TURNS reads, 1000 tokens each, sends to the model."
  [opts]
  (let [sent (atom [])]
    (with-redefs [llm/chat-completion
                  (fn [{:keys [messages]}]
                    (let [n (count (swap! sent conj messages))]
                      (if (<= n turns)
                        {:role "assistant" :content (str "Reading " n)
                         :tool_calls [{:id (str "c" n) :type "function"
                                       :function {:name "read_file"
                                                  :arguments (json/write-str {:path (str "/w/" n ".go")})}}]
                         :usage {:prompt_tokens (mask/messages-tokens messages) :completion_tokens 20}}
                        {:role "assistant" :content "Done." :usage {}})))
                  bridge/execute-tool-calls
                  (fn [_ calls]
                    (mapv (fn [c] {:role "tool" :tool_call_id (:id c) :content (apply str (repeat 4000 \x))})
                          calls))]
      (let [result (loop-core/run-agent (merge {:task "Read every file" :max-turns 60
                                                :context-strategy :epoch}
                                               opts))]
        (is (= "Done." (:result result)))
        @sent))))

(defn- compactions
  "How often a prompt is shorter than the one before it."
  [sent]
  (count (filter (fn [[a b]] (< (count b) (count a))) (partition 2 1 sent))))

(deftest a-capped-run-stays-inside-its-usable-window
  (let [sent (prompts {:context-window 16000})
        size (map mask/messages-tokens sent)]
    (is (= (inc turns) (count sent)))
    (is (every? #(< % 12000) size) (str "largest prompt " (apply max size)))
    (is (<= 2 (compactions sent) 12) (str (compactions sent)))
    (is (every? mi/valid? sent))
    (testing "between compactions a prompt only grows, so its prefix is cacheable"
      (is (every? (fn [[a b]] (or (< (count b) (count a)) (= a (subvec b 0 (count a)))))
                  (partition 2 1 (map vec sent)))))
    (testing "the notes are there at the end"
      (is (some fsm/compaction-note? (last sent))))))

(deftest a-wide-run-is-never-compacted
  (is (zero? (compactions (prompts {:context-window 200000})))))

(defn- boundaries
  "The turns that closed an epoch: the next prompt does not start with theirs."
  [sent]
  (keep-indexed (fn [i [a b]] (when (not= a (take (count a) b)) (inc i))) (partition 2 1 sent)))

(deftest a-run-that-names-no-window-is-unchanged
  (let [unnamed (prompts {})]
    (is (= [8 16 24 32 40] (boundaries unnamed)) "every eighth turn, as before")
    (is (= unnamed (prompts {:epoch {:trigger :turns-or-tokens}})) "the same messages")
    (is (not-any? fsm/compaction-note? (mapcat identity unnamed)))
    (testing "naming a window changes the run"
      (is (not= (boundaries unnamed) (boundaries (prompts {:model-window 16000})))))))

(deftest the-old-trigger-still-counts-turns
  (is (<= 4 (compactions (prompts {:context-window 200000 :epoch {:trigger :turns-or-tokens}})))))
