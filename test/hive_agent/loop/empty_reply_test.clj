(ns hive-agent.loop.empty-reply-test
  "An empty assistant reply (no text, no tool calls; whitespace or reasoning
   alone) did no work. The bb-ling kernel nudges and retries it a bounded
   number of times; still empty, the run ends as :outcome/empty-reply, never
   as a completion. A text-only final reply is still a normal completion."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.empty-reply :as er]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.repeat-break :as rb]))

(def ^:private tool-call
  (rb/with-tool-results
   {:tool_calls [{:id "c1" :function {:name "bash" :arguments "{\"command\":\"ls\"}"}}]}
   [{:role "tool" :tool_call_id "c1" :content "file-a\nfile-b"}]))

(defn- scripted
  "An llm-fn answering with `responses` in order (the last repeats), which
   records every state it was called with into `calls`."
  [calls responses]
  (let [left (atom responses)]
    (fn [_ctx state]
      (swap! calls conj state)
      (let [[r & more] @left]
        (when more (reset! left more))
        r))))

;; =============================================================================
;; The pure guard
;; =============================================================================

(deftest what-counts-as-empty
  (is (er/empty-reply? {}))
  (is (er/empty-reply? {:content nil}))
  (is (er/empty-reply? {:content "   \n\t"}))
  (is (er/empty-reply? {:content "" :reasoning "thinking about it"}))
  (is (er/empty-reply? {:content "" :tool_calls []}))
  (is (not (er/empty-reply? {:content "done"})) "text is a reply")
  (is (not (er/empty-reply? tool-call)) "a tool call is a reply")
  (is (not (er/empty-reply? {:error {:message "boom"}})) "an error has its own rail"))

(deftest the-tally-counts-a-run-of-empties-and-keeps-the-last-tool-result
  (let [t (reduce er/step er/empty-tally [tool-call {} {}])]
    (is (= 2 (:count t)))
    (is (= "file-a\nfile-b" (:last-tool-result t)))
    (is (re-find #"last tool result: file-a" (er/result-text t))))
  (testing "a real reply resets the count"
    (is (zero? (:count (reduce er/step er/empty-tally [{} {} {:content "ok"}]))))))

(deftest the-result-names-what-the-empty-reply-carried
  (testing "an output-limit stop"
    (let [t (reduce er/step er/empty-tally
                    [tool-call {:content "" :finish_reason "length"
                                :reasoning "planning the file" :usage {:completion_tokens 8192}}])]
      (is (re-find #"finish_reason=length \(output-limit stop\)" (er/result-text t)))
      (is (re-find #"reasoning 17 chars, 8192 output tokens" (er/result-text t)))))
  (testing "a refusal"
    (is (re-find #"\(refusal\)"
                 (er/result-text (er/step er/empty-tally {:content "" :finish_reason "refusal"})))))
  (testing "thinking only"
    (is (re-find #"finish_reason=stop \(thinking only\)"
                 (er/result-text (er/step er/empty-tally {:content "" :finish_reason "stop"
                                                          :reasoning "hmm"})))))
  (testing "no stop reason at all"
    (is (re-find #"finish_reason=none \(provider sent no stop reason\)"
                 (er/result-text (er/step er/empty-tally {})))))
  (testing "a real reply clears the shape"
    (is (nil? (:last-empty (reduce er/step er/empty-tally [{:finish_reason "length"} {:content "ok"}]))))))

(deftest the-kernel-exit-carries-the-stop-reason
  (let [out (bb-ling/run-bb-ling {:task "t" :max-turns 50
                                  :llm-fn (scripted (atom []) [tool-call {:content "" :finish_reason "length"}])})]
    (is (= :outcome/truncated (:adt/variant out))
        "endless output-limit cuts end truncated, not empty-reply")
    (is (re-find #"finish_reason=length \(output-limit stop\)" (:result out)))))

(deftest retries-default-and-bounds
  (is (= er/default-retries (er/retries nil)))
  (is (= 0 (er/retries 0)))
  (is (= er/default-retries (er/retries -1)))
  (is (not (er/exhausted? 2 {:count 2})))
  (is (er/exhausted? 2 {:count 3}))
  (is (er/exhausted? 0 {:count 1})))

;; =============================================================================
;; The kernel
;; =============================================================================

(deftest empty-then-recovers-completes
  (let [calls (atom [])
        out   (bb-ling/run-bb-ling {:task   "t" :max-turns 10
                                    :llm-fn (scripted calls [tool-call {:content ""} {:content "all done"}])})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= "all done" (:result out)))
    (is (= 3 (:turns out)))
    (is (= 1 (:tool-calls-made out)))
    (testing "the call after the empty reply carries the nudge, and only that call"
      (is (= [(er/nudge)] (:budget/notices (nth @calls 2))))
      (is (nil? (:budget/notices (nth @calls 1)))))))

(deftest always-empty-ends-as-empty-reply
  (let [calls (atom [])
        out   (bb-ling/run-bb-ling {:task "t" :max-turns 50
                                    :llm-fn (scripted calls [tool-call {:content "  "}])})]
    (is (= :outcome/empty-reply (:adt/variant out)))
    (is (= (+ 1 1 er/default-retries) (count @calls))
        "one tool turn, then the empty reply and its default retries")
    (is (= (count @calls) (:turns out)))
    (is (re-find #"\[EMPTY_REPLY\]" (:result out)))
    (is (re-find #"last tool result: file-a" (:result out))
        "the result names the last tool result the model was answering")
    (testing "the result map is never a clean completion"
      (is (true? (:empty-reply? (outcomes/outcome->result-map out)))))))

(deftest the-retry-count-is-configurable
  (testing "0 ends the run on the first empty reply"
    (let [calls (atom [])
          out   (bb-ling/run-bb-ling {:task "t" :max-turns 50 :empty-reply-retries 0
                                      :llm-fn (scripted calls [{}])})]
      (is (= :outcome/empty-reply (:adt/variant out)))
      (is (= 1 (count @calls)))
      (is (re-find #"no tool result yet" (:result out)))))
  (testing "a larger count retries longer"
    (let [calls (atom [])
          out   (bb-ling/run-bb-ling {:task "t" :max-turns 50 :empty-reply-retries 4
                                      :llm-fn (scripted calls [{}])})]
      (is (= :outcome/empty-reply (:adt/variant out)))
      (is (= 5 (count @calls))))))

(deftest a-text-only-final-turn-still-completes
  (let [out (bb-ling/run-bb-ling {:task "t" :max-turns 10
                                  :llm-fn (scripted (atom []) [tool-call {:content "report"}])})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= "report" (:result out)))))

(deftest empties-spend-turns-so-the-budget-still-binds
  (let [out (bb-ling/run-bb-ling {:task "t" :max-turns 2 :empty-reply-retries 10
                                  :llm-fn (scripted (atom []) [{}])})]
    (is (= :outcome/max-turns (:adt/variant out)))))

(deftest the-provider-adapter-delivers-the-nudge-to-the-model
  (let [seen     (atom [])
        script   (atom [{:content ""} {:content "recovered"}])
        provider (reify proto/ILLMProvider
                   (chat-completion [_ params]
                     (swap! seen conj (:messages params))
                     (let [[h & t] @script] (reset! script (vec t)) h))
                   (chat-completion-stream [_ _] (throw (ex-info "no" {}))))
        llm-fn   (bb-provider/provider->llm-fn provider {:model "m"})
        out      (bb-ling/run-bb-ling {:task "t" :llm-fn llm-fn :max-turns 10})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= "recovered" (:result out)))
    (is (some #(= er/nudge-text (:content %)) (last @seen))
        "the second request carries the nudge")))
