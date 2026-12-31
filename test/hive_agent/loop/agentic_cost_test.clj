(ns hive-agent.loop.agentic-cost-test
  "TransparentAgenticLoop `cost` reports :tool-calls and :turns, counted
   tool_calls of every LLM response. The LLM is a reified ILLMProvider
   injected through :llm-router; no var is redefined.

   Both tests block on a background loop, so both need a wait ceiling. A fixed
   ceiling failed here: the FIRST loop in a JVM pays the one-per-JVM namespace
   load, agent registry auto-register and logging init, ~16 s measured at load
   ~35 on 22 cores — more than a 15 s base on its own, before the loop's first
   turn and with nothing in the load average to show for it.

   So the ceiling stretches by whichever is worse, this host's load or the
   slowest run actually observed (:once `warm!` measures the cold one), and
   the loop is warmed once so no test measures cold start as if it were work."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-contracts.agent.ports :as proto]
            [hive-agent.llm.protocol :as llm-proto]
            [hive-agent.loop.agentic :as agentic]
            [hive-agent.test-support.wait :as wait]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:const base-ceiling-ms
  "Base ceiling. Not a speed assertion — see the ns docstring."
  15000)

(defonce ^:private slowest-ms
  ;; Slowest loop run seen in this JVM, cold one included. defonce: a reload
  ;; must not throw away a measurement the warm-up already paid for.
  (atom nil))

(defn- tool-call
  [id]
  {:id       id
   :type     "function"
   :function {:name      "stub_absent_tool"
              :arguments (str "{\"n\":\"" id "\"}")}})

(defn- scripted-router
  "An ILLMProvider answering each chat-completion with the next of RESPONSES,
   then with a plain final text once they run out."
  [responses]
  (let [remaining (atom (vec responses))]
    (reify llm-proto/ILLMProvider
      (chat-completion [_ _params]
        (let [[resp] (swap-vals! remaining #(vec (rest %)))]
          (or (first resp)
              {:role "assistant" :content "done" :usage {}})))
      (chat-completion-stream [_ _params]
        (throw (ex-info "streaming is not scripted" {}))))))

(defn- ceiling-ms
  "The wait ceiling for this host right now."
  []
  (let [os (java.lang.management.ManagementFactory/getOperatingSystemMXBean)]
    (wait/ceiling-ms base-ceiling-ms @slowest-ms
                     (.getSystemLoadAverage os) (.getAvailableProcessors os))))

(defn- note-elapsed!
  [started-ms]
  (let [elapsed (- (System/currentTimeMillis) started-ms)]
    (swap! slowest-ms (fn [seen] (max (or seen 0) elapsed)))
    elapsed))

(defn- run-scripted!
  "Run a whole scripted loop to completion and return [result elapsed-ms].
   The result is the raw collect map: {:timeout true} means it did not finish.
   It waits up to the hard cap, not the current ceiling: before anything is
   measured the ceiling is only the base, and a cold start cut off there would
   be recorded as the base instead of what it really cost."
  [responses]
  (let [cap        (wait/hard-cap-ms base-ceiling-ms)
        started    (System/currentTimeMillis)
        agent-loop (agentic/make-transparent-loop
                    {:task "warm the loop" :max-turns 6
                     :kg-compress? false :llm-router (scripted-router responses)})]
    (proto/start! agent-loop {})
    (let [result (proto/collect-response! agent-loop {:timeout-ms cap})]
      ;; the run is done when its future lands, so measure after that
      (some-> (:run-future agent-loop) deref (deref cap nil))
      [result (note-elapsed! started)])))

(defn- warm!
  "Pay the cold start before any test measures it, and record what it cost —
   the cold run is the baseline the ceiling is then derived from."
  [run-tests]
  (let [[result elapsed] (run-scripted! [])]
    (when (:timeout result)
      (println (format "warm-up loop did not finish in %d ms; ceiling follows the baseline"
                       (ceiling-ms))))
    (println (format "loop warm (cold-start included): %d ms; baseline recorded, ceilings now %d ms"
                     elapsed (ceiling-ms)))
    (run-tests)))

(use-fixtures :once warm!)

(deftest warm-fixture-recorded-a-baseline
  (testing "the :once fixture ran the loop and recorded what it cost"
    ;; Without this, a fixture that silently did nothing would leave every
    ;; other test passing for the wrong reason: on the base ceiling alone.
    (is (some? @slowest-ms) "a run was measured")
    (is (pos? @slowest-ms) "the measurement is a real elapsed time")
    (is (>= (ceiling-ms) base-ceiling-ms)
        "the ceiling never drops below the base, whatever was measured")))

(defn- join!
  [agent-loop]
  (some-> (:run-future agent-loop) deref (deref (ceiling-ms) ::timeout)))

(deftest cost-counts-requested-tool-calls
  (testing "cost :tool-calls sums the tool_calls of every LLM response"
    (let [router (scripted-router
                  [{:role "assistant" :content ""
                    :tool_calls [(tool-call "c1") (tool-call "c2")]
                    :usage {:prompt_tokens 10 :completion_tokens 5}}
                   {:role "assistant" :content ""
                    :tool_calls [(tool-call "c3")]
                    :usage {:prompt_tokens 10 :completion_tokens 5}}
                   {:role "assistant" :content "finished" :usage {}}])
          agent-loop (agentic/make-transparent-loop
                      {:task "count tool calls" :max-turns 6
                       :kg-compress? false :llm-router router})]
      (is (= 0 (:tool-calls (proto/cost agent-loop)))
          "an unstarted loop reports zero, not nil")
      (proto/start! agent-loop {})
      (let [result (proto/collect-response! agent-loop {:timeout-ms (ceiling-ms)})]
        (is (not (:timeout result)))
        (is (not= ::timeout (join! agent-loop)))
        (is (= 3 (:tool-calls (proto/cost agent-loop))))))))

(defn- gated-router
  "Like scripted-router, but the call after RESPONSES delivers REACHED and
   then blocks until GATE is delivered, holding the loop mid-run."
  [responses reached gate]
  (let [inner (scripted-router responses)
        calls (atom 0)]
    (reify llm-proto/ILLMProvider
      (chat-completion [_ params]
        (when (> (swap! calls inc) (count responses))
          (deliver reached true)
          (deref gate 60000 nil))
        (llm-proto/chat-completion inner params))
      (chat-completion-stream [_ _params]
        (throw (ex-info "streaming is not scripted" {}))))))

(deftest cost-counts-turns-while-running
  (testing "cost :turns counts finished turns before run-agent returns"
    (let [reached (promise)
          gate    (promise)
          router  (gated-router
                  [{:role "assistant" :content ""
                    :tool_calls [(tool-call "c1")]
                    :usage {:prompt_tokens 10 :completion_tokens 5}}
                   {:role "assistant" :content ""
                    :tool_calls [(tool-call "c2")]
                    :usage {:prompt_tokens 10 :completion_tokens 5}}]
                  reached gate)
          agent-loop (agentic/make-transparent-loop
                      {:task "count turns" :max-turns 6
                       :kg-compress? false :llm-router router})]
      (is (= 0 (:turns (proto/cost agent-loop))))
      (proto/start! agent-loop {})
      (try
        (is (true? (deref reached 60000 false))
            "the loop reaches its third LLM call")
        (is (:timeout (proto/collect-response! agent-loop {:timeout-ms 200}))
            "the gate holds the loop, so the collect times out")
        (is (= {:turns 2 :tool-calls 2}
               (select-keys (proto/cost agent-loop) [:turns :tool-calls]))
            "the two turns already taken are visible mid-run")
        (finally (deliver gate true)))
      (is (not= ::timeout (join! agent-loop)))
      (is (= 3 (:turns (proto/cost agent-loop)))
          "the released final turn is counted once, not twice"))))
