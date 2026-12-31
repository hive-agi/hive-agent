(ns hive-agent.loop.headless-adapter-timeout-test
  "A timed-out spawn collect leaves no live loop behind and reports the
   counts the loop actually reached."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.events.bridge :as bridge]
            [hive-contracts.agent.session-state :as ss]
            [hive-spi.addon.headless :as headless]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.loop.result-snapshot :as snapshot]))

(defn- stub-loop
  "IAgenticLoop that has run TURNS turns and TOOL-CALLS tool calls, and
   records every abort! into LOG."
  [log turns tool-calls]
  (reify agentic/IAgenticLoop
    (abort! [_] (swap! log conj :abort!) {:aborted? true})
    (cost [_] {:total-cost-usd 0.0 :turns turns :tool-calls tool-calls})))

(def ^:private settle-timeout! #'adapter/settle-timeout!)

(deftest timeout-aborts-the-loop-and-carries-live-counts
  (let [log (atom [])
        result (settle-timeout! (stub-loop log 27 40) {:timeout true})
        {:keys [event-type payload]} (spawn/spawn-event-payload "w" result)]
    (is (= [:abort!] @log))
    (is (= :spawn/failed event-type))
    (is (= 27 (:turns payload)))
    (is (= 40 (:tool-calls payload)))))

(deftest a-finished-result-is-left-alone
  (testing "no abort, no count rewrite"
    (let [log (atom [])
          r {:turns 3 :tool-calls-made 2 :result "ok"}]
      (is (= r (settle-timeout! (stub-loop log 99 99) r)))
      (is (= [] @log)))))

(defn- racing-loop
  "A loop whose run DELIVERED ended with RESULT the instant the collect timed
   out: its abort-with! is a no-op that answers the real result."
  [log delivered]
  (reify
    agentic/IAgenticLoop
    (abort! [_] (swap! log conj :abort!) {:aborted? true :result delivered})
    (cost [_] {:total-cost-usd 0.0 :turns 1 :tool-calls 0})
    xs/ICausedAbort
    (abort-with! [_ cause] (swap! log conj cause) {:aborted? true :result delivered})))

(deftest a-run-that-finished-as-the-collect-timed-out-is-announced-as-it-ended
  (testing "the loop's own completion is announced, not a synthetic timeout"
    (let [log       (atom [])
          delivered {:outcome-variant :outcome/completed :turns 4 :tool-calls-made 2
                     :result "done" :ling-run-id "run-7"}
          result    (settle-timeout! (racing-loop log delivered) {:timeout true})]
      (is (= :timeout (:termination (first @log))) "the loop was still ended as timed out")
      (is (= delivered result))
      (is (= :spawn/completed (:event-type (spawn/spawn-event-payload "w" result))))))

  (testing "a real error ending is announced with its own words"
    (let [delivered {:outcome-variant :outcome/error :error true :turns 2
                     :tool-calls-made 0 :error-message "provider 500" :ling-run-id "run-8"}
          result    (settle-timeout! (racing-loop (atom []) delivered) {:timeout true})]
      (is (= delivered result)))))

(deftest a-timeout-the-loop-took-stands-and-names-the-run
  (let [delivered (bba/abort-result {:termination :timeout :error "Loop timed out after 1 turns"}
                                    {:turns 1 :tool-calls 0})
        result    (settle-timeout! (racing-loop (atom []) (assoc delivered :ling-run-id "run-9"))
                                   {:timeout true})]
    (is (:timeout result) "the adapter's timeout result is the one announced")
    (is (= "run-9" (:ling-run-id result)))
    (is (= 1 (:turns result)))
    (is (= :spawn/failed (:event-type (spawn/spawn-event-payload "w" result))))))

(deftest an-abort-that-delivered-nothing-keeps-the-timeout
  (let [result (settle-timeout! (racing-loop (atom []) {:aborted? true :timeout? true})
                                {:timeout true})]
    (is (:timeout result))
    (is (nil? (:ling-run-id result)))))

(deftest dispatch-collect-timeout-is-nonterminal-and-completes-once
  (let [gate (promise)
        calls (atom 0)
        observed (atom [])
        state (atom (ss/agent-session-state :session/idle))
        fake (reify agentic/IAgenticLoop
               (session-state [_] @state)
               (start! [_ _] (reset! state (ss/agent-session-state :session/running)) {})
               (send-message! [_ _] nil)
               (collect-response! [_ _]
                 (if (= 1 (swap! calls inc))
                   {:timeout true}
                   (deref gate 5000 {:timeout true})))
               (abort! [_] {:aborted? true})
               (cost [_] {:turns 1 :tool-calls 0})
               (transcript [_] []))
        backend (adapter/make-agentic-loop-backend (fn [_ _] fake) :test #{})
        ctx {:id "dispatch-timeout" :cwd "/tmp"}]
    (with-redefs [bridge/dispatch-timed-out! #(swap! observed conj [:timeout %])
                  bridge/dispatch-completed! #(swap! observed conj [:completed %])
                  bridge/dispatch-failed! #(swap! observed conj [:failed %])]
      (headless/headless-spawn! backend ctx {})
      (headless/headless-dispatch! backend ctx {:task "work" :task-id "task-1" :timeout-ms 20})
      (is (true? (deref (future (loop [n 0]
                                  (if (or (some #(= :timeout (first %)) @observed) (> n 100))
                                    (some #(= :timeout (first %)) @observed)
                                    (do (Thread/sleep 10) (recur (inc n))))))
                        2000 false)))
      (is (= [:timeout] (mapv first @observed)))
      (deliver gate {:result "done" :outcome-variant :outcome/completed})
      (is (true? (deref (future (loop [n 0]
                                  (if (or (some #(= :completed (first %)) @observed) (> n 100))
                                    (some #(= :completed (first %)) @observed)
                                    (do (Thread/sleep 10) (recur (inc n))))))
                        2000 false)))
      (is (= [:timeout :completed] (mapv first @observed)))
      (is (= "task-1" (:task-id (second (second @observed))))))))

(deftest backend-status-reports-session-cost-and-error-snapshot
  (let [state (atom (ss/agent-session-state :session/errored))
        loop (reify
               agentic/IAgenticLoop
               (session-state [_] @state)
               (abort! [_] {:aborted? true})
               (cost [_] {:total-cost-usd 1.25 :turns 3 :tool-calls 2
                          :last-progress-at 1234})
               snapshot/IResultSnapshot
               (last-result [_] {:error true :error-message "provider refused"
                                 :error-cause {:status 401 :message "provider refused"}}))
        backend (adapter/make-agentic-loop-backend (fn [_ _] loop) :test #{})
        ctx {:id "backend-status" :cwd "/tmp"}]
    (is (= :test (headless/headless-id backend)))
    (is (= #{:cap/test}
           (headless/declared-capabilities
            (adapter/make-agentic-loop-backend (fn [_ _] loop) :test #{:cap/test}))))
    (is (nil? (headless/headless-status backend ctx nil)))
    (headless/headless-spawn! backend ctx {})
    (let [status (headless/headless-status backend ctx nil)]
      (is (= :error (:slave/status status)))
      (is (= 1.25 (:cost-usd status)))
      (is (= 3 (:turns status)))
      (is (= 401 (:status-code status)))
      (is (= "provider refused" (:message status)))
      (is (not (contains? status :status))))))

(deftest backend-kill-and-interrupt-preserve-their-answer-shapes
  (let [state (atom (ss/agent-session-state :session/idle))
        aborts (atom [])
        loop (reify agentic/IAgenticLoop
               (session-state [_] @state)
               (abort! [_]
                 (swap! aborts conj :abort!)
                 (reset! state (ss/agent-session-state :session/aborted))
                 {:aborted? true})
               (cost [_] {:turns 0}))
        backend (adapter/make-agentic-loop-backend (fn [_ _] loop) :test #{})
        ctx {:id "backend-kill" :cwd "/tmp"}]
    (is (= {:killed? false :id "backend-kill" :reason :not-found}
           (headless/headless-kill! backend ctx)))
    (is (= {:success? false :ling-id "backend-kill" :reason :not-found}
           (headless/headless-interrupt! backend ctx)))
    (headless/headless-spawn! backend ctx {})
    (is (= {:killed? true :id "backend-kill"} (headless/headless-kill! backend ctx)))
    (is (= {:success? false :ling-id "backend-kill" :reason :not-found}
           (headless/headless-interrupt! backend ctx)))
    (headless/headless-spawn! backend ctx {})
    ;; an earlier bug report: interrupt ended the run while the
    ;; tool said it interrupted the current query; the answer now says so
    (let [answer (headless/headless-interrupt! backend ctx)]
      (is (= {:success? true :ling-id "backend-kill" :ends-run? true}
             (select-keys answer [:success? :ling-id :ends-run?])))
      (is (re-find #"ends the run" (:message answer)))
      (is (re-find #"resume" (:message answer)) "names how to continue"))
    (is (= 2 (count @aborts)))))

(deftest late-dispatch-results-are-routed-to-their-existing-announcers
  (testing "late refusal remains a failed dispatch"
    (let [observed (atom [])]
      (with-redefs [bridge/dispatch-failed! #(swap! observed conj %)]
        (#'adapter/refused-late! "late-refused"
                                 {:run-id "run-ended" :termination :completed
                                  :result "done"}
                                 {:task-id "task-late"} "/tmp")
        (is (= 1 (count @observed)))
        (is (= :ling/run-finished (:error/type (first @observed)))))))
  (testing "late finalization remains retryable"
    (let [observed (atom [])]
      (with-redefs [bridge/dispatch-failed! #(swap! observed conj %)]
        (#'adapter/finalizing-late! "late-finalizing" {:run "run-pending" :wait-ms 0}
                                    {:task-id "task-pending"} "/tmp")
        (is (= 1 (count @observed)))
        (is (get-in (first @observed) [:result :retryable?]))
        (is (= :ling/run-finalizing (:error/type (first @observed))))))))

(deftest retryable-abort-is-retried-even-without-a-run-token
  (let [attempts (atom [])
        run-turn! @#'adapter/run-turn!
        step (fn [_backend _loop _task-opts _turn retry? token]
               (swap! attempts conj {:retry? retry? :token token})
               (if retry?
                 {:ok {:result "retried"}}
                 {:ok {:aborted? true :tool-calls-made 0}}))
        result (with-redefs-fn {#'adapter/turn-step step}
                 #(run-turn! {} nil {} {:ling-id "legacy-loop" :seen-token nil}))]
    (is (= [{:retry? false :token nil}
            {:retry? true :token nil}]
           @attempts)
        "a legacy or adopted loop has no token, but its safe abort is still retried")
    (is (= "retried" (get-in result [:ok :result])))))

(deftest dispatch-timeout-handler-does-not-release-a-slot-or-record-a-result
  (let [effects (#'handlers/handle-headless-dispatch-timed-out
                 {} [:headless/dispatch-timed-out
                     {:agent-id "ling" :task-id "task" :run-id "run"
                      :turns 3 :tool-calls 2}])]
    (is (= :progress (get-in effects [:hivemind/shout :event-type])))
    (is (= #{:hivemind/shout} (set (keys effects))))))

(deftest the-bb-loop-counts-tool-calls-per-turn
  (let [responses (atom [{:tool_calls [{:function {:name "a"}} {:function {:name "b"}}]}
                         {:tool_calls [{:function {:name "c"}}]}
                         {:content "done"}])
        llm-fn  (fn [_ctx _state] (let [r (first @responses)] (swap! responses rest) r))
        state*  (atom {:turns 0 :transcript []})
        wrapped (#'hive-agent.loop.bb-agentic/wrap-llm-fn llm-fn state* (atom false)
                                                          "ling-count" "count calls" {})]
    (dotimes [t 3] (wrapped {} {:turn t}))
    (is (= 3 (:turns @state*)))
    (is (= 3 (:tool-calls @state*)))))
