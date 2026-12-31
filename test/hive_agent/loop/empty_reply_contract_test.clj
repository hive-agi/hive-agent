(ns hive-agent.loop.empty-reply-contract-test
  "Trifectas from the registered contracts of hive-agent.loop.empty-reply,
   and its coverage gate."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.empty-reply :as er]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [malli.core :as m]))

(def ^:private GenResponse
  "Responses that hit every branch of the fold: empty, blank, cut, text,
   tool calls and errors."
  [:map
   [:content {:optional true} [:maybe [:enum "" "  " "done" "working on it"]]]
   [:tool_calls {:optional true} [:maybe [:vector {:max 2} [:map [:id [:string {:min 1 :max 4}]]]]]]
   [:error {:optional true} [:maybe [:enum "boom"]]]
   [:finish_reason {:optional true} [:maybe [:enum "stop" "length" "max_tokens" "max_output_tokens"
                                             "content_filter" "tool_calls"]]]
   [:reasoning {:optional true} [:maybe [:enum "" "hmm" "let me think"]]]
   [:usage {:optional true} [:map [:completion_tokens [:int {:min 0 :max 9000}]]]]])

(def ^:private GenTally
  [:map
   [:count [:int {:min 0 :max 5}]]
   [:truncated {:optional true} [:int {:min 0 :max 8}]]
   [:last-tool-result {:optional true} [:maybe [:string {:max 20}]]]
   [:last-empty {:optional true} [:maybe er/Shape]]])

(deftrifecta-from-schema step
  hive-agent.loop.empty-reply/step
  {:in          [:cat GenTally GenResponse]
   :out         er/Tally
   :rel         (fn [[tally resp] out]
                  (cond
                    (er/truncated? resp)
                    (and (zero? (:count out))
                         (= (inc (or (:truncated tally) 0)) (:truncated out))
                         (= (er/reply-shape resp) (:last-empty out)))

                    (er/empty-reply? resp)
                    (and (= (inc (:count tally)) (:count out))
                         (zero? (:truncated out))
                         (= (er/reply-shape resp) (:last-empty out)))

                    :else
                    (and (zero? (:count out)) (zero? (:truncated out)) (nil? (:last-empty out))
                         (= (:last-tool-result tally) (:last-tool-result out)))))
   :golden-path "test/golden/loop/empty-reply-step.edn"
   :num-tests   300})

(deftrifecta-from-schema reply-shape
  hive-agent.loop.empty-reply/reply-shape
  {:in          GenResponse
   :out         er/Shape
   :rel         (fn [resp shape]
                  (and (= (some-> (:finish_reason resp) str) (:finish-reason shape))
                       (= (get-in resp [:usage :completion_tokens]) (:output-tokens shape))
                       (= (let [n (count (str/trim (str (:reasoning resp))))] (when (pos? n) n))
                          (:reasoning-chars shape))))
   :golden-path "test/golden/loop/empty-reply-reply-shape.edn"
   :num-tests   200})

(deftrifecta-from-schema result-text
  hive-agent.loop.empty-reply/result-text
  {:in          GenTally
   :out         :string
   :rel         (fn [{:keys [count truncated last-tool-result]} s]
                  (let [n (if (pos? (or truncated 0)) truncated count)]
                    (and (str/starts-with? s (str "[EMPTY_REPLY] the model sent " n " "))
                         (if last-tool-result
                           (str/includes? s (str "; last tool result: " last-tool-result))
                           (str/includes? s "; no tool result yet")))))
   :golden-path "test/golden/loop/empty-reply-result-text.edn"
   :num-tests   200})

(deftrifecta-from-schema retries
  hive-agent.loop.empty-reply/retries
  {:in          [:or [:int {:min -3 :max 9}] [:enum nil "2" 1.5 :x]]
   :out         [:int {:min 0}]
   :rel         (fn [n out] (if (and (integer? n) (not (neg? n))) (= n out) (= er/default-retries out)))
   :golden-path "test/golden/loop/empty-reply-retries.edn"
   :num-tests   100})

(deftrifecta-from-schema truncation-exhausted
  hive-agent.loop.empty-reply/truncation-exhausted?
  {:in          GenTally
   :out         :boolean
   :rel         (fn [t out] (= out (> (or (:truncated t) 0) er/truncation-retries)))
   :golden-path "test/golden/loop/empty-reply-truncation-exhausted.edn"
   :num-tests   100})

(deftest the-messages-and-readings-satisfy-their-contracts
  (testing "nudge and continuation are user messages the contract accepts"
    (is (m/validate er/Message (er/nudge)))
    (is (m/validate er/Message (er/continuation))))
  (testing "every reading the vocabulary names is reachable"
    (is (= #{"output-limit stop" "refusal" "thinking only"
             "provider sent no stop reason" "turn ended with nothing"}
           (set (map er/stop-reading [{:finish-reason "length"} {:finish-reason "refusal"}
                                      {:finish-reason "stop" :reasoning-chars 4} {}
                                      {:finish-reason "stop"}]))))))

(deftest-contract-coverage empty-reply-contract-coverage
  {:paths  ["src/hive_agent/loop/empty_reply.cljc"]
   :exempt {}})
