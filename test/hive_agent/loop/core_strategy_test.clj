(ns hive-agent.loop.core-strategy-test
  "Smoke test for the T4 strategy seam wired into `run-agent`.

   Verifies:
     1. `run-agent` under `:strategy :default` still reaches `:outcome/completed`
        across a tool-call → text-response turn sequence (≥ 2 turns).
     2. A custom strategy installed via `defmethod response->event` on a
        test-local keyword is actually dispatched by the core loop — we count
        invocations in an atom and assert it is non-zero.

   The custom-strategy case uses the same fixture pattern as
   `hive-agent.loop.strategy-test`: register in :each setup, scrub in teardown
   via `remove-method`."
  (:require [clojure.test           :refer [deftest testing is use-fixtures]]
            [clojure.data.json      :as json]
            [hive-agent.loop.core   :as core]
            [hive-agent.loop.strategy :as strategy]
            [hive-agent.state       :as s]
            [hive-agent.llm.router  :as llm]
            [hive-agent.tools.bridge :as bridge]))

;; =============================================================================
;; Fixture — scrub test-scoped strategy defmethods between runs
;; =============================================================================

(def ^:private test-keys (atom #{}))

(defn- clear-test-methods! []
  (doseq [k @test-keys]
    (remove-method strategy/response->event k)
    (remove-method strategy/next-turn-event k))
  (reset! test-keys #{}))

(use-fixtures :each
  (fn [f]
    (try (f) (finally (clear-test-methods!)))))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- canned-responses
  "Return a fn suitable for `with-redefs`-ing `llm/chat-completion`.
   Pops responses from an atom; after exhaustion returns a text response."
  [responses]
  (let [remaining (atom (vec responses))]
    (fn [_params]
      (let [resp (first @remaining)]
        (swap! remaining #(vec (rest %)))
        (or resp {:role "assistant" :content "done" :usage {}})))))

(def ^:private tool-call-then-text
  "Canned LLM response sequence: turn 1 tool-call, turn 2 plain text."
  [{:role       "assistant"
    :content    ""
    :tool_calls [{:id       "call_1"
                  :type     "function"
                  :function {:name      "read_file"
                             :arguments (json/write-str {:path "/tmp/x"})}}]
    :usage      {}}
   {:role    "assistant"
    :content "Task complete."
    :usage   {}}])

(defn- stub-tool-bridge [_ctx tool-calls]
  (mapv (fn [tc]
          {:role         "tool"
           :tool_call_id (:id tc)
           :content      "stub"})
        tool-calls))

;; =============================================================================
;; Default-strategy smoke: tool-call then text → :outcome/completed, turns ≥ 2
;; =============================================================================

(deftest default-strategy-preserves-tool-then-text-flow
  (testing "Under :strategy :default the core loop still completes cleanly"
    (with-redefs [llm/chat-completion       (canned-responses tool-call-then-text)
                  bridge/execute-tool-calls stub-tool-bridge]
      (let [result (core/run-agent {:task      "noop"
                                    :max-turns 5
                                    :strategy  :default
                                    :tools     []})]
        (is (= "Task complete." (:result result))
            "final assistant text propagates unchanged")
        (is (= 2 (:turns result))
            "two turns: one tool call + one text response")
        (is (= 1 (:tool-calls-made result))
            "tool call was executed exactly once")
        (is (not (:error result))
            "no :error flag on successful completion")))))

;; =============================================================================
;; Custom strategy is actually dispatched by the core loop
;; =============================================================================

(deftest custom-strategy-is-invoked-by-run-agent
  (testing "run-agent routes response→event through strategy multimethod"
    (let [calls    (atom 0)
          strat-kw ::smoke]
      (swap! test-keys conj strat-kw)
      ;; Register a test-local strategy that just counts invocations and
      ;; delegates to the :default mapping so the loop terminates normally.
      (defmethod strategy/response->event strat-kw
        [state response]
        (swap! calls inc)
        ;; Re-use :default's dispatch logic for the happy path.
        (cond
          (:error response)
          (s/event :event/fatal {:err (if (map? (:error response))
                                        (:error response)
                                        {:message (str (:error response))})})
          (seq (:tool_calls response))
          (s/event :event/tool-response {:tool-calls (vec (:tool_calls response))})
          :else
          (s/event :event/text-response)))
      (with-redefs [llm/chat-completion       (canned-responses tool-call-then-text)
                    bridge/execute-tool-calls stub-tool-bridge]
        (let [result (core/run-agent {:task      "noop"
                                      :max-turns 5
                                      :strategy  strat-kw
                                      :tools     []})]
          (is (pos? @calls)
              "custom strategy's response->event was invoked by run-agent")
          (is (= 2 (:turns result))
              "loop still advances turn on :event/tool-response")
          (is (= "Task complete." (:result result))
              "loop still terminates on :event/text-response"))))))
