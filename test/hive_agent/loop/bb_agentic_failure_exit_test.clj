(ns hive-agent.loop.bb-agentic-failure-exit-test
  "A ling whose LLM call fails on a terminal recovery rail ends at once with
   one :error shout naming the cause (error, message, rail, provider, model),
   and a run whose final reply is blank is an :error (:empty-final-reply),
   never :completed. Collaborators are injected through ports: a stub
   ILLMProvider behind bb-provider/provider->llm-fn, and the loop's :shout-fn."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.sixth-sense.core :as sense]))

;; =============================================================================
;; Stubs
;; =============================================================================

(defn- failing-provider
  "An ILLMProvider stub whose every call throws `message` (no status, no
   body: the resilience railway classifies it :unknown, a transient rail
   with a small budget). Counts calls in `calls`."
  [calls message]
  (reify proto/ILLMProvider
    (chat-completion [_ _params]
      (swap! calls inc)
      (throw (ex-info message {})))
    (chat-completion-stream [_ _params]
      (throw (ex-info "no streaming" {})))))

(defn- shout-port [shouts]
  (fn [agent-id event data] (swap! shouts conj [agent-id event data]) nil))

(defn- terminal-shouts [shouts]
  (filterv (comp xs/terminal-events second) @shouts))

(defn- start-loop! [shouts llm-fn cfg]
  (doto (bba/make-bb-agentic-loop
         (merge {:agent-id     "ling-p"
                 :project-id   "proj"
                 :parent-id    "coord-1"
                 :task         "do the thing"
                 :llm-fn       llm-fn
                 :shout-fn     (shout-port shouts)
                 :chat-points? false
                 :stall-ms     0}
                cfg))
    (agentic/start! {})))

;; =============================================================================
;; 1. A :permanent rail ends the ling at once, naming the cause
;; =============================================================================

(deftest an-evidence-free-call-failure-is-retried-a-little-then-ends-with-its-cause
  (let [shouts (atom [])
        calls  (atom 0)
        llm-fn (bb-provider/provider->llm-fn
                (failing-provider calls "handler error")
                {:model "claude-opus-5-5" :provider :anthropic}
                nil
                {:agent-id "ling-p" :max-retries 0 :sleep-fn (fn [_] nil)})
        loop   (start-loop! shouts llm-fn {:max-turns 50})
        result (agentic/collect-response! loop {:timeout-ms 5000})
        [[_ ev data] :as ts] (terminal-shouts shouts)]
    (testing "the :unknown rail asks again twice, then the run ends as an error"
      (is (not (:timeout result)))
      (is (= 3 @calls) "one call + the :unknown rail's two retries, not :max-retries")
      (is (= :outcome/error (:outcome-variant result)))
      (is (= :session/errored (:adt/variant (agentic/session-state loop)))))
    (testing "exactly one terminal shout: :error"
      (is (= 1 (count ts)) (pr-str ts))
      (is (= :error ev))
      (is (not-any? #(= :completed (second %)) @shouts)))
    (testing "the shout carries the cause"
      (is (= :unknown (:recovery/rail data)))
      (is (= :anthropic (:provider data)))
      (is (= "claude-opus-5-5" (:model data)))
      (is (= :llm/call-failed (get-in data [:cause :error])) (pr-str data))
      (is (re-find #"handler error" (get-in data [:cause :message])))
      (is (re-find #"handler error" (:error data)))
      (is (re-find #"handler error" (:message data)) "the exit line names the cause")
      (is (= "coord-1" (:parent-id data))))
    (testing "the adapter's completion event agrees: a failure"
      (is (= :spawn/failed (:event-type (spawn/spawn-event-payload "ling-p" result)))))))

(defn- flaky-provider
  "An ILLMProvider stub whose first call fails with the live incident's shape
   (hive.events.fsm's \"handler error\" wrapper, no status, no body) and
   whose later calls answer \"done\". Counts calls in `calls`."
  [calls]
  (reify proto/ILLMProvider
    (chat-completion [_ _params]
      (when (= 1 (swap! calls inc))
        (throw (ex-info "handler error"
                        {:current-state-id :hive.events.fsm/start :data {}
                         :error (ex-info "handler error" {})})))
      {:role "assistant" :content "done" :finish_reason "stop"})
    (chat-completion-stream [_ _params]
      (throw (ex-info "no streaming" {})))))

(deftest the-live-incident-fails-once-then-the-run-completes
  (let [shouts (atom [])
        calls  (atom 0)
        sleeps (atom [])
        llm-fn (bb-provider/provider->llm-fn
                (flaky-provider calls)
                {:model "claude-opus-5-5" :provider :anthropic}
                nil
                {:agent-id "ling-p" :sleep-fn #(swap! sleeps conj %)})
        loop   (start-loop! shouts llm-fn {:max-turns 5})
        result (agentic/collect-response! loop {:timeout-ms 5000})]
    (is (not (:timeout result)))
    (is (= 2 @calls) "the :unknown failure was asked again once")
    (is (= 1 (count @sleeps)) "one backoff before the retry")
    (is (pos? (first @sleeps)))
    (is (= :outcome/completed (:outcome-variant result)) (pr-str result))
    (is (not-any? #(= :error (second %)) @shouts))))

(deftest a-terminal-rail-ends-the-run-before-the-kernel-asks-again
  (testing "the loop is finished from inside the failing turn, so no stall can follow"
    (let [shouts (atom [])
          calls  (atom 0)
          llm-fn (fn [_ _]
                   (swap! calls inc)
                   {:error {:error :llm/call-failed :message "handler error"
                            :recovery/rail :permanent :model "m-1"}})
          loop   (start-loop! shouts llm-fn {:max-turns 50})
          result (agentic/collect-response! loop {:timeout-ms 5000})]
      (is (= 1 @calls))
      (is (= :outcome/error (:outcome-variant result)))
      (is (= 1 (count (terminal-shouts shouts))))
      (is (= "m-1" (:model (nth (first (terminal-shouts shouts)) 2)))))))

(deftest a-classified-loop-error-reaches-the-sense-detail-through-the-shout
  (let [shouts (atom [])
        llm-fn (fn [_ _]
                 {:error {:error :llm/call-failed :error/type :connection
                          :message "connection reset" :recovery/rail :permanent}})
        loop   (start-loop! shouts llm-fn {:max-turns 5})
        result (agentic/collect-response! loop {:timeout-ms 5000})
        [[agent-id event data] :as terminal] (terminal-shouts shouts)
        shout  (json/read-str (json/write-str {:agent-id agent-id :event-type event
                                               :message (:message data) :data data})
                              :key-fn keyword)
        heard  (sense/perceive shout sense/open-receptor)]
    (is (= :outcome/error (:outcome-variant result)))
    (is (= 1 (count terminal)))
    (is (= :connection (:error/type result)))
    (is (= :error event))
    (is (= :connection (:error/type data)))
    (is (= "connection" (get-in shout [:data :error-type])))
    (is (= :sense/error (:sense/class heard)))
    (is (= :connection (get-in heard [:sense/detail :error/type])))
    (is (= "connection" (get-in (sense/sense->wire heard) ["detail" "error-type"])))))

(deftest a-transient-rail-is-not-terminal
  (is (false? (bba/terminal-call-failure? {:error {:recovery/rail :rate-limited}})))
  (is (false? (bba/terminal-call-failure? {:content "ok"})))
  (is (true? (bba/terminal-call-failure? {:error {:recovery/rail :permanent}}))))

;; =============================================================================
;; 2. A blank final reply is not a completion
;; =============================================================================

(defn- completed-result [text]
  (let [o (outcomes/loop-outcome :outcome/completed
                                 {:result text :turns 19 :tool-calls-made 0 :kg-path ""})]
    (bba/enrich-result o (outcomes/outcome->result-map o))))

(deftest a-blank-final-reply-is-an-error-not-completed
  (doseq [text ["" "   " "\n\t " nil]]
    (let [res                       (bba/reject-empty-final-reply (completed-result text))
          {:keys [event-type data]} (xs/exit-signal (bba/run-exit res {:run-id "r-1"}))]
      (testing (pr-str text)
        (is (= :outcome/error (:outcome-variant res)))
        (is (= :error event-type))
        (is (= :empty-final-reply (:termination data)))
        (is (= :empty-final-reply (:error/type data)))
        (is (= :empty-final-reply (:error-type data)))
        (is (re-find #"EMPTY_FINAL_REPLY" (:error data)))
        (is (= :session/errored (bba/outcome->session-kw (:outcome-variant res))))
        (is (= :spawn/failed (:event-type (spawn/spawn-event-payload "l" res))))))))

(deftest a-final-reply-with-text-still-completes
  (let [res (bba/reject-empty-final-reply (completed-result "done"))]
    (is (= :outcome/completed (:outcome-variant res)))
    (is (= :completed (:event-type (xs/exit-signal (bba/run-exit res {})))))))

(deftest only-completions-are-reclassified
  (let [o   (outcomes/loop-outcome :outcome/max-turns
                                   {:result "" :turns 3 :tool-calls-made 0 :kg-path ""})
        res (bba/enrich-result o (outcomes/outcome->result-map o))]
    (is (= res (bba/reject-empty-final-reply res)))))

(deftest cause-data-projects-a-failure-cause
  (is (= {} (xs/cause-data nil)))
  (is (= {:recovery/rail :permanent :model "m"
          :cause {:error :llm/call-failed :recovery/rail :permanent :model "m"}}
         (xs/cause-data {:error :llm/call-failed :recovery/rail :permanent :model "m"
                         :body "ignored"}))))
