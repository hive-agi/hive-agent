(ns hive-agent.loop.agentic-property-test
  "Property-based tests for TransparentAgenticLoop.

   Tests protocol satisfaction, lifecycle state transitions,
   and cost reporting invariants. Uses mock LLM to avoid real API calls."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.properties :refer [defprop-total]]
            [hive-contracts.agent.ports :as proto]
            [hive-contracts.agent.session-state :as ss]
            [hive-agent.loop.agentic :as agentic]
            [hive-agent.llm.openrouter :as llm]
            [hive-agent.tools.bridge :as bridge]))

;; =============================================================================
;; Property: TransparentAgenticLoop satisfies ISidechainTranscript
;; =============================================================================

(defspec transparent-loop-satisfies-sidechain-transcript 10
  (prop/for-all [_ (gen/return nil)]
    (let [loop (agentic/make-transparent-loop {:task "sidechain-test"})]
      (satisfies? proto/ISidechainTranscript loop))))

;; =============================================================================
;; Property: after start!, session-state is :session/running
;; =============================================================================

(defspec after-start-session-state-running 5
  (prop/for-all [_ (gen/return nil)]
    ;; Mock LLM sleeps to keep loop alive while we check state
    (with-redefs [llm/chat-completion
                  (fn [_] (Thread/sleep 2000)
                    {:role "assistant" :content "slow" :usage {}})
                  bridge/execute-tool-calls (fn [_ _] [])]
      (let [loop (agentic/make-transparent-loop {:task "state-test" :max-turns 1})]
        (try
          (proto/start! loop {})
          ;; Immediately after start!, should be :session/running
          (= (ss/agent-session-state :session/running) (proto/session-state loop))
          (finally
            (proto/abort! loop)))))))

;; =============================================================================
;; Property: after abort!, session-state is :session/aborted
;; =============================================================================

(defspec after-abort-session-state-aborted 5
  (prop/for-all [_ (gen/return nil)]
    (with-redefs [llm/chat-completion
                  (fn [_] (Thread/sleep 5000)
                    {:role "assistant" :content "slow" :usage {}})
                  bridge/execute-tool-calls (fn [_ _] [])]
      (let [loop (agentic/make-transparent-loop {:task "abort-test" :max-turns 10})]
        (try
          (proto/start! loop {})
          (Thread/sleep 100) ;; let future launch
          (proto/abort! loop)
          (= (ss/agent-session-state :session/aborted) (proto/session-state loop))
          (finally
            (proto/abort! loop)))))))

;; =============================================================================
;; Property: cost always returns map with :total-cost-usd and :turns
;; =============================================================================

(defprop-total cost-returns-required-keys
  (fn [_]
    (let [loop (agentic/make-transparent-loop {:task "cost-test"})]
      (proto/cost loop)))
  (gen/return :any)
  {:num-tests 10
   :pred (fn [m] (and (contains? m :total-cost-usd)
                      (contains? m :turns)))})
