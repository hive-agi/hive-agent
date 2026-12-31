(ns hive-agent.loop.headless-e2e-test
  "E2E integration test: headless ling → Anthropic OAuth → tool use → collect.

   This test exercises the full path through the agentic loop using
   the Anthropic provider (Claude via OAuth). It verifies:
   1. TransparentAgenticLoop starts and runs with Claude model
   2. Claude makes tool calls (via bridge)
   3. Tool results flow back through the loop
   4. collect-response! returns a complete result
   5. Cost tracking captures Anthropic usage data

   Gated by HIVE_E2E_ANTHROPIC=true environment variable.
   Requires valid OAuth credentials in ~/.claude/.credentials.json.

   To run: HIVE_E2E_ANTHROPIC=true clj -X:test :kaocha.filter/focus-meta :e2e"
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-contracts.agent.ports :as proto]
            [hive-contracts.agent.session-state :as ss]
            [hive-agent.loop.agentic :as agentic]
            [hive-agent.llm.router :as router]
            [hive-agent.tools.bridge :as bridge]))

;; =============================================================================
;; Gate: skip unless HIVE_E2E_ANTHROPIC=true
;; =============================================================================

(def ^:private e2e-enabled?
  (= "true" (System/getenv "HIVE_E2E_ANTHROPIC")))

(defmacro when-e2e
  "Run `body` only when HIVE_E2E_ANTHROPIC=true.

   When the gate is closed the body is replaced by an explicit skip assertion
   rather than nothing at all. A deftest that runs zero assertions is a kaocha
   FAILURE, so the silent form made these two tests permanently red under
   `bin/run-tests` — which strips credentials by design — and a suite that can
   never go green is a suite people stop reading."
  [& body]
  `(if e2e-enabled?
     (do ~@body)
     (is true "skipped: set HIVE_E2E_ANTHROPIC=true with OAuth credentials to run")))

;; =============================================================================
;; Mock tool bridge — minimal tools for Claude to call
;; =============================================================================

(def ^:private e2e-tool-schemas
  [{:type "function"
    :function {:name "echo"
               :description "Echo back the input string. Use this to verify tool calling works."
               :parameters {:type "object"
                            :properties {:message {:type "string"
                                                   :description "Message to echo"}}
                            :required ["message"]}}}])

(defn- mock-execute-tool-calls
  "Execute tool calls against mock tools. Only supports 'echo'."
  [_ctx tool-calls]
  (mapv (fn [tc]
          (let [args (try
                       (clojure.data.json/read-str
                        (-> tc :function :arguments)
                        :key-fn keyword)
                       (catch Exception _ {}))]
            {:role "tool"
             :tool_call_id (:id tc)
             :content (str "ECHO: " (:message args "no message"))}))
        tool-calls))

;; =============================================================================
;; E2E Test: Full round-trip
;; =============================================================================

(deftest ^:e2e test-anthropic-oauth-tool-use-round-trip
  (when-e2e
    (testing "Headless ling → Anthropic OAuth → tool use → collect"
      ;; Ensure providers are initialized
      (router/init-providers!)

      (with-redefs [bridge/execute-tool-calls mock-execute-tool-calls]
        (let [loop (agentic/make-transparent-loop
                    {:task  "Call the echo tool with the message 'hello from hive'. Then report the result."
                     :model "claude-sonnet-4-20250514"
                     :tools e2e-tool-schemas
                     :max-turns 5
                     :kg-compress? false})]
          (try
            ;; Start the loop
            (let [start-result (proto/start! loop {})]
              (is (some? (:session-id start-result)))

              ;; Verify running state
              (Thread/sleep 200)
              (is (= (ss/agent-session-state :session/running)
                     (proto/session-state loop)))

              ;; Collect with generous timeout (API calls take time)
              (let [result (proto/collect-response! loop {:timeout-ms 60000})]
                (is (not (:timeout result)) "Should not timeout")
                (is (not (:error result)) "Should not error")
                (is (some? (:result result)) "Should have a result string")
                (is (pos? (:turns result)) "Should have completed at least 1 turn")
                (is (pos? (:tool-calls-made result)) "Should have made tool calls")

                ;; Verify the echo tool was actually called
                (is (re-find #"(?i)hello from hive" (str (:result result)))
                    "Result should mention the echoed message")

                ;; Cost tracking
                (let [{:keys [total-cost-usd turns]} (proto/cost loop)]
                  (is (and (number? total-cost-usd) (not (neg? total-cost-usd)))
                      "Cost is tracked as a non-negative number; OAuth billing reports 0.0")
                  (is (pos? turns) "Should report turns"))

                ;; Transcript should have entries
                (is (seq (proto/transcript loop)) "Transcript should not be empty")

                ;; Final state should be done
                (is (= (ss/agent-session-state :session/done)
                       (proto/session-state loop)))))
            (finally
              (proto/abort! loop))))))))

;; =============================================================================
;; E2E Test: Streaming variant
;; =============================================================================

(deftest ^:e2e test-anthropic-streaming-round-trip
  (when-e2e
    (testing "Streaming chat-completion via Anthropic"
      (router/init-providers!)
      (let [ch (router/chat-completion-stream
                {:model    "claude-sonnet-4-20250514"
                 :messages [{:role "user" :content "Say exactly: STREAM_OK"}]})
            deltas (atom [])
            timeout (+ (System/currentTimeMillis) 30000)]
        ;; Drain the channel
        (loop []
          (when (< (System/currentTimeMillis) timeout)
            (when-let [delta (clojure.core.async/poll! ch)]
              (swap! deltas conj delta)
              (when-not (:finish_reason delta)
                (Thread/sleep 50)
                (recur)))))
        ;; Should have received at least one text delta
        (is (some :content @deltas) "Should have text deltas")
        ;; Should have a finish_reason delta
        (is (some :finish_reason @deltas) "Should have finish_reason")))))
