(ns hive-agent.loop.output-limit-test
  "A reply the provider cut at the output-token limit (finish_reason length,
   an earlier bug report) is not an empty reply. The kernel
   continues the turn with a split-your-writes notice and a larger
   max_tokens, never counts it toward the empty-reply exit, and only true
   empties (no text, no tool calls, a normal stop) do. Fakes only: scripted
   llm-fns and a reified ILLMProvider, no with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.core :as ss]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.empty-reply :as er]
            [hive-agent.llm.anthropic :as anthropic]
            [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.request-fsm]
            [hive-agent.llm.output-budget :as ob]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.repeat-break :as rb]))

(def ^:private cut
  {:content "" :finish_reason "length" :usage {:completion_tokens 16384}})

(def ^:private tool-call
  (rb/with-tool-results
   {:tool_calls [{:id "c1" :function {:name "bash" :arguments "{}"}}]}
   [{:role "tool" :tool_call_id "c1" :content "ok"}]))

(defn- scripted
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

(deftest a-cut-reply-is-not-empty
  (doseq [fr ["length" "max_tokens" "max_output_tokens"]]
    (is (er/truncated? {:content "" :finish_reason fr}) fr)
    (is (not (er/empty-reply? {:content "" :finish_reason fr})) fr))
  (testing "true empties still are"
    (is (er/empty-reply? {:content "" :finish_reason "stop"}))
    (is (er/empty-reply? {}))
    (is (not (er/truncated? {:content "" :finish_reason "stop"}))))
  (testing "a cut reply with an error goes the error rail"
    (is (not (er/truncated? {:error {:m 1} :finish_reason "length"})))))

(deftest the-tally-keeps-cuts-apart-from-empties
  (let [t (reduce er/step er/empty-tally [{} cut cut])]
    (is (zero? (:count t)) "a cut resets the empty count")
    (is (= 2 (:truncated t)))
    (is (= 2 (er/output-boost t))))
  (let [t (reduce er/step er/empty-tally [cut cut {}])]
    (is (= 1 (:count t)))
    (is (zero? (er/output-boost t)) "any other reply resets the boost"))
  (is (er/truncation-exhausted? {:truncated (inc er/truncation-retries)}))
  (is (not (er/truncation-exhausted? {:truncated er/truncation-retries}))))

;; =============================================================================
;; The kernel
;; =============================================================================

(deftest three-cuts-in-a-row-no-longer-kill-the-run
  (let [calls (atom [])
        out   (bb-ling/run-bb-ling
               {:task "t" :max-turns 20
                :llm-fn (scripted calls [tool-call cut cut cut tool-call {:content "done"}])})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= "done" (:result out)))
    (testing "each call after a cut carries the continuation notice and a growing boost"
      (is (= [(er/continuation)] (:budget/notices (nth @calls 2))))
      (is (= [1 2 3] (mapv :llm/output-boost (subvec @calls 2 5))))
      (is (nil? (:llm/output-boost (nth @calls 5))) "a real reply resets it"))
    (is (re-find #"Split large writes" er/continuation-text))))

(deftest cuts-and-empties-interleaved-do-not-add-up
  (let [out (bb-ling/run-bb-ling
             {:task "t" :max-turns 30
              :llm-fn (scripted (atom []) [{} {} cut {} {} cut {:content "done"}])})]
    (is (= :outcome/completed (:adt/variant out))
        "two empties, a cut, two empties: never three true empties in a row")))

(deftest only-true-empties-reach-the-strike-limit
  (let [calls (atom [])
        out   (bb-ling/run-bb-ling {:task "t" :max-turns 30
                                    :llm-fn (scripted calls [{:content "" :finish_reason "stop"}])})]
    (is (= :outcome/empty-reply (:adt/variant out)))
    (is (= (inc er/default-retries) (count @calls)))))

(deftest an-endless-cut-still-ends
  (let [calls (atom [])
        out   (bb-ling/run-bb-ling {:task "t" :max-turns 50
                                    :llm-fn (scripted calls [cut])})]
    (is (= :outcome/truncated (:adt/variant out))
        "the bound reached ends truncated (resumable), never EMPTY_REPLY")
    (is (re-find #"^\[TRUNCATED\] " (:result out)))
    (is (= (inc er/truncation-retries) (count @calls))
        "the cut reply, then its truncation-retries continuations")
    (is (re-find #"output-token limit" (:result out)))
    (is (re-find #"finish_reason=length \(output-limit stop\)" (:result out)))))

(deftest the-first-cut-is-announced-once-as-a-truncated-sense
  (let [heard (atom [])
        out   (bb-ling/run-bb-ling
               {:task "t" :max-turns 20
                :on-truncation (fn [tally turn] (swap! heard conj [(:truncated tally) turn]))
                :llm-fn (scripted (atom []) [cut cut cut {:content "done"}])})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= [[1 1]] @heard) "one call, on the first cut of the run, never on later ones"))
  (let [shouts (atom [])
        port   (bba/truncation-shouter (fn [aid et data] (swap! shouts conj [aid et data]))
                                       "ling-1" "t" {:project-id "p"})
        _      (port {:truncated 1 :last-empty {:finish-reason "length" :output-tokens 16384}} 3)
        [[aid et data]] @shouts
        sense  (ss/perceive classes/default-registry nil
                            {:agent-id aid :event-type et :message (:message data) :data data})]
    (is (= :progress et) "non-terminal: the run still continues")
    (is (= :sense/truncated (:sense/class sense)))
    (is (not (:sense/terminal? sense)) "the live ling is not read as ended")
    (is (not (contains? data :termination)) "a non-terminal shout names no termination")
    (is (nil? (get-in sense [:sense/detail :termination]))
        "so the sense detail cannot read the live ling as ended")))

;; =============================================================================
;; The provider adapter and the wire
;; =============================================================================

(deftest the-adapter-raises-max-tokens-and-drops-cut-tool-calls
  (let [seen     (atom [])
        script   (atom [{:content "" :finish_reason "length"
                         :tool_calls [{:id "w" :type "function"
                                       :function {:name "write" :arguments "{\"content\":\"abc"}}]}
                        {:content "done" :finish_reason "stop"}])
        ran      (atom [])
        provider (reify proto/ILLMProvider
                   (chat-completion [_ params]
                     (swap! seen conj params)
                     (let [[h & t] @script] (reset! script (vec t)) h))
                   (chat-completion-stream [_ _] (throw (ex-info "no" {}))))
        llm-fn   (bb-provider/provider->llm-fn
                  provider {:model "anthropic/claude-opus-4-7" :max_tokens 16384}
                  (fn [tcs] (swap! ran into tcs) []))
        out      (bb-ling/run-bb-ling {:task "t" :llm-fn llm-fn :max-turns 10})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (empty? @ran) "a cut tool call (half its arguments) is never executed")
    (is (= [16384 32768] (mapv :max_tokens @seen)))
    (is (some #(= er/continuation-text (:content %)) (:messages (second @seen))))))

(deftest output-budget-math
  (is (= 64000 (ob/model-cap "anthropic/claude-opus-4-7")))
  (is (= 64000 (ob/model-cap "claude-sonnet-4-6")))
  (is (= 32000 (ob/model-cap "claude-opus-4-1-20250805")))
  (is (= ob/unknown-model-cap (ob/model-cap nil)))
  (is (= 16384 (ob/boosted 16384 0 64000)))
  (is (= 32768 (ob/boosted 16384 1 64000)))
  (is (= 64000 (ob/boosted 16384 3 64000)) "never past the model's cap")
  (is (= {:max_tokens 8192} (ob/boost-params {:max_tokens 8192} 0)))
  (is (= 180000 (ob/read-timeout-ms 4000 180000)))
  (is (= 400000 (ob/read-timeout-ms 16000 180000)) "scaled below the ceiling")
  (is (= ob/read-timeout-ceiling-ms (ob/read-timeout-ms 64000 180000))
      "64000 x 25 ms would be 1600 s; capped so a hung socket is noticed")
  (is (= ob/read-timeout-ceiling-ms (ob/read-timeout-ms ob/anthropic-first-call-tokens 180000))
      "the default call: 800 s unbounded, capped at the ceiling")
  (is (= 2000000 (ob/read-timeout-ms 64000 2000000)) "a larger configured floor still wins"))

(deftest the-default-call-read-timeout-is-bounded
  (binding [hive-agent.llm.request-fsm/*http-timeouts* {:conn-timeout 15000 :socket-timeout 180000}]
    (is (= ob/read-timeout-ceiling-ms
           (:socket-timeout (anthropic/non-stream-timeouts {:max_tokens ob/anthropic-first-call-tokens}))))
    (is (= 180000 (:socket-timeout (anthropic/non-stream-timeouts {}))))))

(deftest a-non-streamed-read-timeout-reads-only-an-int-max-tokens
  (doseq [[why configured body expected]
          [["a small explicit max_tokens keeps the configured floor"
            180000 {:max_tokens 1024} 180000]
           ["a negative configured timeout is read as 0, not a contract failure"
            -5 {:max_tokens 1024} 25600]
           ["a non-int max_tokens keeps the configured timeouts"
            180000 {:max_tokens 2048.5} 180000]]]
    (binding [hive-agent.llm.request-fsm/*http-timeouts* {:conn-timeout 15000 :socket-timeout configured}]
      (is (= expected (:socket-timeout (anthropic/non-stream-timeouts body))) why))))

(deftest the-first-continuation-after-a-default-call-cut-is-larger
  (doseq [model ["claude-opus-4-7" "anthropic/claude-sonnet-4-6"]]
    (let [first-call (:max_tokens (codec/build-request-body
                                   {:model model :messages [{:role "user" :content "hi"}]}))
          boosted    (:max_tokens (ob/boost-params {:model model} 1))]
      (is (> boosted first-call) model)
      (is (<= boosted (ob/model-cap model)) model))))

(def ^:private boost-cases
  "[why params boost expected-max_tokens]: a boosted call never asks for
   more than the model's known output limit, and a smaller explicit
   max_tokens from the caller stays the base the boost doubles."
  [["cap below the 32000 default: never asked for 32000"
    {:model "openai/gpt-4o"} 1 16384]
   ["cap below the default, many cuts: still the cap"
    {:model "gpt-4o-mini"} 5 16384]
   ["cap below the default, explicit larger value: clamped to the cap"
    {:model "gpt-4o" :max_tokens 20000} 1 16384]
   ["cap below the default, explicit smaller value: it is the base"
    {:model "gpt-4o" :max_tokens 4096} 1 8192]
   ["cap above the default: the default doubles up to the cap"
    {:model "anthropic/claude-opus-4-7"} 1 64000]
   ["cap above the default, explicit smaller value: it is the base"
    {:model "claude-sonnet-4-6" :max_tokens 8192} 1 16384]
   ["cap above the default, explicit smaller value, two cuts"
    {:model "claude-sonnet-4-6" :max_tokens 8192} 2 32768]
   ["no known cap: today's behaviour, the default up to unknown-model-cap"
    {:model "mistral-large-latest"} 1 32768]
   ["no model at all: the same"
    {} 1 32768]
   ["no known cap, explicit value past unknown-model-cap: never lowered"
    {:model "mistral-large-latest" :max_tokens 50000} 1 50000]
   ["no boost: params unchanged"
    {:model "gpt-4o"} 0 nil]])

(deftest a-boost-never-asks-past-the-model-cap
  (doseq [[why params boost expected] boost-cases]
    (is (= expected (:max_tokens (ob/boost-params params boost))) why))
  (testing "known-model-cap answers nil for a model it does not know"
    (doseq [[model cap] [["gpt-4o" 16384] ["claude-opus-4-7" 64000]
                         ["mistral-large-latest" nil] [nil nil]]]
      (is (= cap (ob/known-model-cap model)) (str model))))
  (testing "boosted with no base starts from the cap when the cap is smaller"
    (doseq [[base boost cap expected] [[nil 1 16384 16384] [nil 0 16384 16384]
                                       [nil 1 64000 64000] [nil 0 64000 32000]
                                       [4096 1 16384 8192]]]
      (is (= expected (ob/boosted base boost cap)) (pr-str [base boost cap])))))

(deftest thinking-stays-inside-max-tokens
  (is (= 12288 (get-in (ob/fit-thinking {:max_tokens 16384 :thinking {:type "enabled" :budget_tokens 20000}})
                       [:thinking :budget_tokens])))
  (is (= 4000 (get-in (ob/fit-thinking {:max_tokens 16384 :thinking {:type "enabled" :budget_tokens 4000}})
                      [:thinking :budget_tokens])))
  (is (nil? (:thinking (ob/fit-thinking {:max_tokens 1500 :thinking {:type "enabled" :budget_tokens 1024}}))))
  (is (= {:max_tokens 100 :thinking {:type "adaptive"}}
         (ob/fit-thinking {:max_tokens 100 :thinking {:type "adaptive"}}))
      "adaptive thinking is budgeted by the API inside max_tokens already"))

(deftest the-anthropic-body-caps-max-tokens-at-the-model-limit
  (let [body (fn [p] (codec/build-request-body (merge {:messages [{:role "user" :content "hi"}]} p)))]
    (is (= ob/anthropic-first-call-tokens (:max_tokens (body {:model "claude-opus-4-7"})))
        "a Claude first call asks for room past hidden thinking")
    (is (< 16384 (:max_tokens (body {:model "anthropic/claude-sonnet-4-6"}))))
    (is (= 8192 (:max_tokens (body {:model "claude-3-5-haiku-latest"})))
        "the first-call default is still capped by the model's own limit")
    (is (= 64000 (:max_tokens (body {:model "anthropic/claude-opus-4-7" :max_tokens 200000}))))
    (is (= 8192 (:max_tokens (body {:model "claude-3-5-haiku-latest" :max_tokens 16384}))))))
