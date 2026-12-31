(ns hive-agent.loop.repeat-break-test
  "The repeat-break streak is a fold over the turn history: identical failing
   tool calls (same tool, arguments and error) lengthen it, anything else
   ends it, and a threshold of 0 never trips. The bb-ling kernel carries the
   same fold incrementally and ends the run as :outcome/repeat-break; the
   provider adapter hands it the tool results it needs to tell a failure."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.repeat-break :as rb]))

(defn- call
  "A response making one call to `name` with `args`, whose result is `result`."
  [name args result]
  (rb/with-tool-results
   {:content "" :tool_calls [{:id "c1" :function {:name name :arguments args}}]}
   [{:role "tool" :tool_call_id "c1" :content result}]))

(def ^:private ls-args "{\"command\":\"ls\"}")
(def ^:private fail (call "bash" ls-args "Error: Timed out"))
(def ^:private ok (call "bash" ls-args "a\nb"))

(deftest identical-failures-lengthen-the-streak
  (is (= {:signature [["bash" ls-args "Error: Timed out"]] :count 3}
         (rb/streak [fail fail fail]))))

(deftest anything-else-ends-or-restarts-it
  (testing "a call that works ends the streak"
    (is (= 1 (:count (rb/streak [fail fail ok fail])))))
  (testing "different arguments restart it"
    (is (= 1 (:count (rb/streak [fail fail (call "bash" "{\"command\":\"pwd\"}" "Error: Timed out")])))))
  (testing "a different error restarts it"
    (is (= 1 (:count (rb/streak [fail fail (call "bash" ls-args "Error: exit 2")])))))
  (testing "a text-only turn leaves no streak"
    (is (= rb/empty-streak (rb/streak [fail {:content "done"}]))))
  (testing "a call whose result is unknown is not a failure"
    (is (= rb/empty-streak
           (rb/streak [{:tool_calls [{:id "c1" :function {:name "bash" :arguments ls-args}}]}])))))

(deftest text-alongside-the-call-does-not-hide-the-repeat
  (is (= 2 (:count (rb/streak [fail (assoc fail :content "retrying")])))))

(deftest every-call-of-a-turn-must-fail
  (let [two (fn [second-result]
              (rb/with-tool-results
               {:tool_calls [{:id "a" :function {:name "bash" :arguments ls-args}}
                             {:id "b" :function {:name "read_file" :arguments "{}"}}]}
               [{:role "tool" :tool_call_id "a" :content "Error: boom"}
                {:role "tool" :tool_call_id "b" :content second-result}]))]
    (is (= 2 (:count (rb/streak [(two "Error: nope") (two "Error: nope")]))))
    (is (= rb/empty-streak (rb/streak [(two "contents") (two "contents")])))))

(deftest step-is-the-fold-step
  (let [history [fail fail ok fail fail]]
    (is (= (rb/streak history)
           (reduce rb/step rb/empty-streak history)))))

(deftest the-threshold-trips-and-zero-disables
  (let [s (rb/streak [fail fail fail])]
    (is (rb/tripped? 3 s))
    (is (not (rb/tripped? 4 s)))
    (is (not (rb/tripped? 0 s)) "0 disables the guard")
    (is (not (rb/tripped? nil s)))))

(deftest the-blocked-data-names-the-tool-and-count
  (is (= {:reason :repeat-break :tool "bash" :count 3}
         (rb/blocked-data (rb/streak [fail fail fail])))))

(deftest the-jvm-guard-signature-is-unchanged
  (testing "call-signature (the tool step's guard) reads a text-less single call"
    (is (= ["bash" ls-args] (rb/call-signature ok)))
    (is (nil? (rb/call-signature (assoc ok :content "hi"))))))

(deftest the-kernel-ends-a-repeating-failure-as-repeat-break
  (let [out (bb-ling/run-bb-ling {:task "t" :llm-fn (fn [_ _] fail) :max-turns 20})]
    (is (= :outcome/repeat-break (:adt/variant out)))
    (is (= 3 (:turns out)))
    (is (= 3 (:tool-calls-made out)))
    (is (re-find #"bash failed 3 times" (:result out)))))

(deftest the-kernel-honours-its-threshold
  (testing "a higher threshold runs longer"
    (let [out (bb-ling/run-bb-ling {:task "t" :llm-fn (fn [_ _] fail) :max-turns 20
                                    :repeat-break 5})]
      (is (= :outcome/repeat-break (:adt/variant out)))
      (is (= 5 (:turns out)))))
  (testing "0 disables the guard, so the run ends by its turn limit"
    (let [out (bb-ling/run-bb-ling {:task "t" :llm-fn (fn [_ _] fail) :max-turns 6
                                    :repeat-break 0})]
      (is (= :outcome/max-turns (:adt/variant out)))))
  (testing "a repeated call that works is progress"
    (let [out (bb-ling/run-bb-ling {:task "t" :llm-fn (fn [_ _] ok) :max-turns 6})]
      (is (= :outcome/max-turns (:adt/variant out))))))

(deftest the-provider-adapter-hands-the-kernel-its-tool-results
  (let [provider (bb-provider/->echo (repeat 10 {:tool_calls [{:id "c1" :type "function"
                                                              :function {:name "bash" :arguments ls-args}}]}))
        executor (fn [calls] (mapv (fn [c] {:role "tool" :tool_call_id (:id c) :content "Error: Timed out"})
                                   calls))
        llm-fn   (bb-provider/provider->llm-fn provider {:model "m"} executor)
        out      (bb-ling/run-bb-ling {:task "t" :llm-fn llm-fn :max-turns 20})]
    (is (= :outcome/repeat-break (:adt/variant out)))
    (is (= 3 (:turns out)))))
