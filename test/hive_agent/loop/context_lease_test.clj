;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.context-lease-test
  "The context window as a lease: a run at 70% is told once, at 85% it gets
   ONE tool-less wrap-up turn and ends with its own termination name and a
   sense to its parent, and a single huge tool result cannot push the next
   request past the window without a stop.

   These tests compile against the code before the change: every name they
   call exists there, so a red run on the old source fails on assertions."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-contracts.agent.ports :as agentic]))

(def ^:private opus {:model "claude-opus-5-6" :provider :anthropic})

(defn- answer [n] (cp/with-prompt-tokens {:role "assistant" :content "a"} n))

(defn- context-notices [messages]
  (filter #(str/starts-with? (str (:content %)) "[CONTEXT]") messages))

(defn- unknown-window-notices [messages]
  (filter #(str/starts-with? (str (:content %)) "[CONTEXT_WINDOW]") messages))

(def ^:private tool-call
  {:id "t1" :type "function" :function {:name "work" :arguments "{}"}})

;; =============================================================================
;; The wrap-up turn
;; =============================================================================

(def ^:private handover-params
  "Provider params the handover tests send with a normal call: a tool set, a
   forced tool choice, an explicit thinking budget and a large output budget,
   so a handover request can be checked to drop the choice and thinking and
   bound the output."
  {:max_tokens 32000
   :tools [{:type "function"
            :function {:name "work" :description "do the work"
                       :parameters {:type "object" :properties {}}}}]
   :tool_choice {:type "function" :function {:name "work"}}
   :thinking {:type "enabled" :budget_tokens 8000}})

(defn- handover-ling
  "A loop over PROVIDER with a tool executor answering :result-size chars.
   Answers [ling tools shouts] where TOOLS counts the tool runs and SHOUTS
   every loop shout. :seed-history continues a conversation for an explicit
   llm-fn (which the loop's :resume cannot seed). :target is the
   {:model :provider} the run is on (opus by default)."
  [provider {:keys [store result-size resume seed-history max-turns target]
             :or {target opus}}]
  (let [tools  (atom 0)
        shouts (atom [])
        exec   (fn [calls]
                 (swap! tools inc)
                 [{:role "tool" :tool_call_id (:id (first calls))
                   :content (apply str (repeat (or result-size 1) "x"))}])
        f      (bb-provider/provider->llm-fn provider (merge target handover-params) exec
                                            (cond-> {} seed-history (assoc :seed-history seed-history)))
        config (merge target {:task "t" :llm-fn f :max-turns (or max-turns 3) :parent-id "parent"
                              :chat-point-store store
                              :shout-fn (fn [& args] (swap! shouts conj args))}
                      (when resume {:resume resume}))
        ling   ((bba/make-bb-loop-factory {}) (str "rc-" (random-uuid)) config)]
    [ling tools shouts]))

(defn- recording-provider
  "A provider that records the messages of every call into SEEN and the whole
   params of every call into PARAMS-SEEN when given, and answers the NEXT of
   ANSWERS (each a fn of the call number and the messages)."
  ([seen answers] (recording-provider seen answers nil))
  ([seen answers params-seen]
   (let [n (atom 0)]
     (reify proto/ILLMProvider
       (chat-completion [_ params]
         (swap! seen conj (vec (:messages params)))
         (when params-seen (swap! params-seen conj params))
         (let [i (swap! n inc)]
           ((nth answers (dec (min i (count answers)))) i (:messages params))))
       (chat-completion-stream [_ _] nil)))))

(deftest a-full-running-ling-hands-over-in-one-tool-less-call
  (doseq [[label prompt-count result-size] [["at 85%" 850000 1]
                                           ["one tool result jumps past the window" 690000 900000]]]
    (testing label
      (let [seen (atom [])
            params-seen (atom [])
            store (cp/memory-store)
            provider (recording-provider
                      seen
                      [(fn [_ _] {:role "assistant" :content "working"
                                  :tool_calls [tool-call]
                                  :usage {:prompt_tokens prompt-count :completion_tokens 1}})
                       (fn [_ _] {:role "assistant" :content "handover report"
                                  :tool_calls [(assoc tool-call :id "t2")]
                                  :usage {:prompt_tokens 1000 :completion_tokens 1}})]
                      params-seen)
            [ling tools shouts] (handover-ling provider {:store store :result-size result-size})]
        (agentic/start! ling {})
        (let [result (agentic/collect-response! ling {:timeout-ms 60000})
              wrap-up-params (second @params-seen)]
          (testing "it ends by its context lease, with its own termination name"
            (is (true? (:context-budget? result))))
          (testing "the handover names a fresh ling, never a resume of this context"
            (is (true? (get-in result [:handover :fresh-ling?])))
            (is (nil? (get-in result [:handover :resume]))))
          (testing "the report is the result, marked"
            (is (str/includes? (str (:result result)) "handover report"))
            (is (str/includes? (str (:result result)) "[CONTEXT_BUDGET]")))
          (testing "one wrap-up call after one tool turn, never a second"
            (is (= 2 (count @seen)))
            (is (= 1 @tools)))
          (testing "the wrap-up carries the notice and no tool result runs for it"
            (is (some #(str/includes? (str (:content %)) "[CONTEXT_BUDGET]")
                      (second @seen)))
            (is (= 2 (:turns result)))
            (is (false? (get-in result [:chat-point :resumable?]))))
          (testing "the wrap-up request drops forced tool choice and thinking and bounds the output"
            (is (nil? (:tool_choice wrap-up-params)))
            (is (nil? (:thinking wrap-up-params)))
            (is (<= (:max_tokens wrap-up-params) 2048))
            (is (some? (:tool_choice (first @params-seen)))
                "the normal call keeps its own tool choice"))
          (testing "the recorded tool result is the whole one, whatever the wire held"
            (is (some #(= result-size (count (str (get-in % [:message :content]))))
                      (filter #(= "tool" (get-in % [:message :role]))
                              (cp/run-messages store (get-in result [:chat-point :run-id]))))))
          (testing "the wire of a shortened request omits the added content"
            (when (> result-size 1)
              (is (not-any? #(= result-size (count (str (:content %)))) (second @seen)))))
          (testing "the parent hears a truncation named :context-budget"
            (is (= [[:truncated "parent"]]
                   (for [[_ event {:keys [termination parent-id]}] @shouts
                         :when (= :context-budget termination)]
                     [event parent-id])))))))))

;; =============================================================================
;; The states, through the loop
;; =============================================================================

(deftest a-run-below-the-warn-bound-is-unchanged
  (let [seen (atom [])
        store (cp/memory-store)
        provider (recording-provider
                  seen
                  [(fn [_ _] {:role "assistant" :content "working"
                              :tool_calls [tool-call]
                              :usage {:prompt_tokens 500000 :completion_tokens 1}})
                   (fn [_ _] {:role "assistant" :content "done"
                              :usage {:prompt_tokens 510000 :completion_tokens 1}})])
        [ling tools shouts] (handover-ling provider {:store store})]
    (agentic/start! ling {})
    (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
      (is (= 2 (count @seen)))
      (is (= 1 @tools))
      (is (nil? (:context-budget? result)))
      (is (nil? (:handover result)))
      (is (= "done" (:result result)))
      (is (empty? (context-notices (second @seen))))
      (is (empty? (unknown-window-notices (second @seen)))))))

(deftest the-warning-is-said-once-and-carries-the-numbers
  (let [seen (atom [])
        store (cp/memory-store)
        provider (recording-provider
                  seen
                  [(fn [_ _] {:role "assistant" :content "working"
                              :tool_calls [tool-call]
                              :usage {:prompt_tokens 710000 :completion_tokens 1}})
                   (fn [_ _] {:role "assistant" :content "working"
                              :tool_calls [tool-call]
                              :usage {:prompt_tokens 730000 :completion_tokens 1}})
                   (fn [_ _] {:role "assistant" :content "done"
                              :usage {:prompt_tokens 740000 :completion_tokens 1}})])
        [ling tools shouts] (handover-ling provider {:store store})]
    (agentic/start! ling {})
    (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
      (is (= 3 (count @seen)) "the run goes on: a warning is not a handover")
      (is (= "done" (:result result)))
      (is (= [0 1 1] (mapv (comp count context-notices) @seen))
          "the call after the answer that crossed 70% brings the notice; never again")
      (is (nil? (:context-budget? result)))
      (let [text (:content (first (context-notices (second @seen))))]
        (doseq [part ["710," "1,000,000" "%" "Commit" "small" "card" "report" "hand"]]
          (is (str/includes? text part) part))))))

(deftest a-resumed-run-above-the-warn-bound-is-told-at-once
  (let [seen (atom [])
        store (cp/memory-store)
        _ (do (cp/put-run! store {:run/id "parent-run" :run/task "t" :run/meta opus})
              (cp/append-messages! store "parent-run"
                                   (cp/stamp 0 1 [{:role "user" :content "t"} (answer 780000)])))
        provider (recording-provider
                  seen
                  [(fn [_ _] {:role "assistant" :content "done"
                              :usage {:prompt_tokens 790000 :completion_tokens 1}})])
        [ling tools shouts] (handover-ling provider {:store store :resume {:run-id "parent-run"}
                                                     :seed-history (cp/history store "parent-run")})]
    (agentic/start! ling {})
    (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
      (is (= 1 (count @seen)))
      (is (= 1 (count (context-notices (first @seen))))
          "the resumed run starts already above the bound and is told on its first call")
      (is (nil? (:context-budget? result)) "warn is not hand-over"))))

(deftest the-unknown-window-notice-is-given-once-over-both-runs
  (testing "a fresh run with an unknown window: the first call holds exactly the task message"
    (let [seen (atom [])
          store (cp/memory-store)
          provider (recording-provider
                    seen
                    [(fn [_ _] {:role "assistant" :content "done"
                                :usage {:prompt_tokens 1000 :completion_tokens 1}})])
          [ling _ _] (handover-ling provider {:store store :max-turns 80
                                              :target {:model "no-such-model" :provider :anthropic}})]
      (agentic/start! ling {})
      (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
        (is (= 1 (count @seen)))
        (is (= [{:role "user" :content "t"}] (first @seen))
            "the first call has no notice added to the task")
        (is (= "done" (:result result))))))
  (testing "an unknown window is said once, on the call after a tool result, never again"
    (let [seen (atom [])
          store (cp/memory-store)
          provider (recording-provider
                    seen
                    [(fn [_ _] {:role "assistant" :content "working"
                                :tool_calls [tool-call]
                                :usage {:prompt_tokens 990000 :completion_tokens 1}})
                     (fn [_ _] {:role "assistant" :content "working"
                                :tool_calls [tool-call]
                                :usage {:prompt_tokens 990000 :completion_tokens 1}})
                     (fn [_ _] {:role "assistant" :content "done"
                                :usage {:prompt_tokens 990000 :completion_tokens 1}})])
          [ling _ shouts] (handover-ling provider {:store store :max-turns 80
                                                   :target {:model "no-such-model" :provider :anthropic}})]
      (agentic/start! ling {})
      (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
        (is (= 3 (count @seen)))
        (is (= "done" (:result result)))
        (is (nil? (:context-budget? result)) "an unknown window is not a limit")
        (is (empty? (context-notices (second @seen))))
        (is (= [0 1 1] (mapv (comp count unknown-window-notices) @seen))
            "not on the first call, on the call after a tool result, and then never again"))))
  (testing "a resumed run with an unknown window is told once over both runs"
    (let [seen (atom [])
          store (cp/memory-store)
          _ (do (cp/put-run! store {:run/id "unknown-parent" :run/task "t"
                                    :run/meta {:model "no-such-model" :provider :anthropic}})
                (cp/append-messages! store "unknown-parent"
                                     (cp/stamp 0 1 [{:role "user" :content "t"}
                                                    {:role "assistant" :content "a"
                                                     :tool_calls [tool-call]}
                                                    {:role "tool" :tool_call_id "t1" :content "x"}
                                                    {:role "user" :content "[CONTEXT_WINDOW] told in the parent run"}
                                                    {:role "assistant" :content "a"
                                                     :tool_calls [tool-call]}
                                                    {:role "tool" :tool_call_id "t1" :content "x"}])))
          provider (recording-provider
                    seen
                    [(fn [_ _] {:role "assistant" :content "working"
                                :tool_calls [tool-call]
                                :usage {:prompt_tokens 990000 :completion_tokens 1}})
                     (fn [_ _] {:role "assistant" :content "done"
                                :usage {:prompt_tokens 990000 :completion_tokens 1}})])
          seed (cp/history store "unknown-parent")
          [ling _ shouts] (handover-ling provider {:store store :resume {:run-id "unknown-parent"}
                                                   :seed-history seed :max-turns 80
                                                   :target {:model "no-such-model" :provider :anthropic}})]
      (is (= 1 (count (unknown-window-notices seed)))
          "the parent's history already holds it")
      (agentic/start! ling {})
      (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
        (is (= "done" (:result result)))
        (is (every? #(= 1 (count (unknown-window-notices %))) @seen)
            "the resumed run does not add a second one")))))

(deftest a-run-resumed-already-at-the-handover-bound-reports-at-once
  (let [seen (atom [])
        store (cp/memory-store)
        _ (do (cp/put-run! store {:run/id "full-parent" :run/task "t" :run/meta opus})
              (cp/append-messages! store "full-parent"
                                   (cp/stamp 0 1 [{:role "user" :content "t"}
                                                  (answer 860000)])))
        provider (recording-provider
                  seen
                  [(fn [_ _] {:role "assistant" :content "handover report"
                              :usage {:prompt_tokens 870000 :completion_tokens 1}})])
        [ling tools shouts] (handover-ling provider
                                           {:store store :resume {:run-id "full-parent"}
                                            :seed-history (cp/history store "full-parent")})]
    (agentic/start! ling {})
    (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
      (testing "the first call is the report"
        (is (= 1 (count @seen)))
        (is (some #(str/includes? (str (:content %)) "[CONTEXT_BUDGET]") (first @seen)))
        (is (= 0 @tools) "no tool runs for it"))
      (testing "the run ends as context-budget"
        (is (true? (:context-budget? result)))
        (is (str/includes? (str (:result result)) "handover report"))
        (is (str/includes? (str (:result result)) "[CONTEXT_BUDGET]"))
        (is (= [[:truncated "parent"]]
               (for [[_ event {:keys [termination parent-id]}] @shouts
                     :when (= :context-budget termination)]
                 [event parent-id])))))))

(deftest a-provider-that-answers-no-usage-is-left-alone
  (let [seen (atom [])
        store (cp/memory-store)
        provider (recording-provider
                  seen
                  [(fn [_ _] {:role "assistant" :content "working"
                              :tool_calls [tool-call]})
                   (fn [_ _] {:role "assistant" :content "done"})])
        [ling tools shouts] (handover-ling provider {:store store})]
    (agentic/start! ling {})
    (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
      (is (= 2 (count @seen)))
      (is (= "done" (:result result)))
      (is (nil? (:context-budget? result)))
      (is (every? #(and (empty? (context-notices %)) (empty? (unknown-window-notices %)))
                  @seen)
          "no usage, no size, no notice"))))

(deftest a-request-too-large-even-for-the-bounded-report-is-not-sent
  (let [seen (atom [])
        store (cp/memory-store)
        provider (recording-provider
                  seen
                  [(fn [_ _] {:role "assistant" :content "working"
                              :tool_calls [tool-call]
                              :usage {:prompt_tokens 999999 :completion_tokens 1}})
                   (fn [_ _] {:role "assistant" :content "should not be asked"
                              :usage {:prompt_tokens 1000 :completion_tokens 1}})])
        [ling tools shouts] (handover-ling provider {:store store})]
    (agentic/start! ling {})
    (let [result (agentic/collect-response! ling {:timeout-ms 60000})]
      (testing "no model call is made when no room for a report is left"
        (is (= 1 (count @seen)))
        (is (not (str/includes? (str (:result result)) "should not be asked"))))
      (testing "the run still ends by its context lease, saying why"
        (is (true? (:context-budget? result)))
        (is (str/includes? (str (:result result)) "[CONTEXT_BUDGET]"))
        (is (= 1 (:turns result)) "the skipped report spends no turn")))))

;; =============================================================================
;; The proof beyond the unit tests
;; =============================================================================

(deftest proof-a-climbing-context-runs-ok-warns-once-and-hands-over
  ;; A stub provider whose reported usage climbs turn to turn (100k, 350k,
  ;; 650k, 720k, 870k), driven through the REAL loop: the kernel, the provider
  ;; adapter, the chat-point store and the exit shout. The whole path shows:
  ;; ok below 70%, the warning exactly once after crossing it, ONE tool-less
  ;; wrap-up turn at 85%, the run's own termination name, and the sense to
  ;; the parent. It answers a report when the wrap-up notice is in the prompt.
  (let [counts   [100000 350000 650000 720000 870000]
        n        (atom 0)
        seen     (atom [])
        store    (cp/memory-store)
        wrap-up? (fn [messages] (some #(str/includes? (str (:content %)) "[CONTEXT_BUDGET]") messages))
        provider (reify proto/ILLMProvider
                   (chat-completion [_ params]
                     (let [messages (vec (:messages params))
                           used     (nth counts (min @n (dec (count counts))))]
                       (swap! n inc)
                       (swap! seen conj messages)
                       (if (wrap-up? messages)
                         {:role "assistant" :content "REPORT: worktree clean, commits pushed"
                          :usage {:prompt_tokens used :completion_tokens 1}}
                         {:role "assistant" :content "working"
                          :tool_calls [(assoc tool-call :id (str "t" @n))]
                          :usage {:prompt_tokens used :completion_tokens 1}})))
                   (chat-completion-stream [_ _] nil))
        [ling tools shouts] (handover-ling provider {:store store :max-turns 20})]
    (agentic/start! ling {})
    (let [result  (agentic/collect-response! ling {:timeout-ms 60000})
          notices (mapv #(count (context-notices %)) @seen)
          terms   (filterv (fn [[_ _ {:keys [termination]}]] (= :context-budget termination)) @shouts)]
      (testing "ok below the warn bound, then the warning ONCE, never every turn"
        (is (= [0 0 0 0 1 1] notices) "100k, 350k, 650k: silent; 720k: told; the notice stays in history"))
      (testing "the hand-over is ONE tool-less wrap-up call at 85% and the last call"
        (is (= 6 (count @seen)))
        (is (= 5 @tools) "five tool turns ran; the wrap-up ran none")
        (is (some #(str/includes? (str (:content %)) "[CONTEXT_BUDGET]") (last @seen))))
      (testing "the run ends by its context lease: its own termination name, the report as result"
        (is (true? (:context-budget? result)))
        (is (str/includes? (:result result) "REPORT: worktree clean"))
        (is (str/includes? (:result result) "[CONTEXT_BUDGET]")))
      (testing "the hand-over names a fresh ling, never a resume of this context"
        (is (true? (get-in result [:handover :fresh-ling?])))
        (is (nil? (get-in result [:handover :resume]))))
      (testing "the parent hears one truncation named :context-budget"
        (is (= 1 (count terms)))
        (is (= [[:truncated :context-budget "parent"]]
               (for [[_ event {:keys [termination parent-id]}] terms]
                 [event termination parent-id])))))))
