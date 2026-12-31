(ns hive-agent.llm.cache-breakpoints-test
  "BB-LING-400 regression: Anthropic allows at most 4 cache_control blocks
   per request. Budget: 1 system + 1 tools + 2 message breakpoints."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.format :as fmt]))

(defn- turn-history
  "OpenRouter-format history with n assistant tool-call turns."
  [n]
  (into [{:role "system" :content "sys"}
         {:role "user" :content "task"}]
        (mapcat (fn [i]
                  [{:role "assistant" :content ""
                    :tool_calls [{:id (str "t" i)
                                  :function {:name "bash" :arguments "{}"}}]}
                   {:role "tool" :tool_call_id (str "t" i) :content (str "r" i)}])
                (range n))))

(deftest system-cache-marks-last-block-only
  (let [blocks [{:type "text" :text "a"} {:type "text" :text "b"}]
        marked (fmt/apply-system-cache blocks)]
    (is (nil? (:cache_control (first marked))))
    (is (some? (:cache_control (last marked))))))

(deftest message-breakpoints-capped-at-two
  (let [msgs (:messages (fmt/openrouter->anthropic-messages (turn-history 6)))
        marked (fmt/apply-message-cache-breakpoints msgs)
        marker-count (count (filter (fn [m]
                                      (and (sequential? (:content m))
                                           (some :cache_control (:content m))))
                                    marked))]
    (is (= 2 marker-count))))

(deftest turn-4-death-shape-yields-four-blocks
  (testing "the exact request shape that killed gav2-x-wiring runs 1+2"
    (let [body (codec/build-request-body
                {:messages (turn-history 3)
                 :model "claude-opus-4-7"
                 :tools [{:type "function"
                          :function {:name "bash" :parameters {}}}]})]
      (is (= 4 (codec/cache-block-count body))))))

(defspec cache-blocks-never-exceed-four 50
  (prop/for-all [n (gen/choose 0 25)
                 with-tools? gen/boolean]
    (let [body (codec/build-request-body
                (cond-> {:messages (turn-history n)
                         :model "claude-opus-4-7"}
                  with-tools?
                  (assoc :tools [{:type "function"
                                  :function {:name "bash" :parameters {}}}])))]
      (<= (codec/cache-block-count body) 4))))
