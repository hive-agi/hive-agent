(ns hive-agent.loop.bb-cost-metering-test
  "The bb loop meters each answered turn: Venice list price x usage, the
   DeepSeek cache split, :budget/cost-accumulated with the split, the turn's
   USD on the assistant transcript row, and an unknown model as nil USD."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.events.bridge :as lev]
            [hive-contracts.agent.ports :as ports]))

(defn- own-or
  "An emitter that keeps AGENT-ID's payloads in SINK and passes every other
   loop's payload on to EMIT unchanged."
  [agent-id sink emit]
  (fn [payload]
    (if (= agent-id (:agent-id payload))
      (swap! sink conj payload)
      (emit payload))))

(defn- run-one
  "Run a one-turn bb loop on an echo provider answering RESP; returns the
   loop's cost, and the cost events and recorded transcript payloads of
   AGENT-ID only."
  [agent-id model resp]
  (let [events (atom []) entries (atom [])
        emit-cost  lev/budget-cost-accumulated!
        emit-entry lev/transcript-entry-recorded!]
    (with-redefs [lev/budget-cost-accumulated!   (own-or agent-id events emit-cost)
                  lev/transcript-entry-recorded! (own-or agent-id entries emit-entry)]
      (let [factory (bba/make-bb-loop-factory {:provider (bbp/->echo [resp])})
            lp      (factory agent-id {:task "say done" :max-turns 2 :chat-points? false
                                       :model model :shout-fn (fn [& _])
                                       :turn-end-gate nil :stall-ms 0 :inbox-consumer nil})]
        (ports/start! lp {})
        (ports/collect-response! lp {:timeout-ms 20000})
        {:cost (ports/cost lp) :events @events :entries @entries}))))

(def ^:private usage
  {:prompt_tokens 1000 :completion_tokens 100
   :prompt_cache_hit_tokens 800 :prompt_cache_miss_tokens 200})

(deftest venice-deepseek-turn-is-priced-with-its-cache-split
  (let [{:keys [cost events entries]}
        (run-one "bb-cost-venice" "venice:deepseek-v4-1-flash"
                 {:role "assistant" :content "done" :usage usage})
        ;; 200 fresh x 0.30 + 800 hit x 0.0075 + 100 out x 1.20, per 1M
        usd (/ (+ (* 200 0.30) (* 800 0.0075) (* 100 1.20)) 1.0e6)
        close? #(and (number? %) (< (Math/abs (- usd (double %))) 1.0e-12))]
    (is (close? (:total-cost-usd cost)))
    (is (= [1000 100 800 0 200]
           ((juxt :prompt-tokens :completion-tokens :cache-read-tokens
                  :cache-write-tokens :fresh-input-tokens) cost)))
    (is (= 1 (count events)))
    (let [ev (first events)]
      (is (close? (:total-usd ev)))
      (is (close? (:delta-usd ev)))
      (is (= 800 (:cache-read-tokens ev)))
      (is (= 200 (:fresh-input-tokens ev))))
    (testing "the turn's USD rides on the assistant row only"
      (is (close? (:cost-usd (last entries))))
      (is (= :assistant (:role (last entries))))
      (is (every? #(= 0.0 (:cost-usd %)) (butlast entries))))))

(deftest unknown-model-reads-nil-never-zero
  (let [{:keys [cost events entries]}
        (run-one "bb-cost-unknown" "venice:no-such-model"
                 {:role "assistant" :content "done" :usage usage})]
    (is (nil? (:total-cost-usd cost)))
    (is (= 1 (:unpriced-calls cost)))
    (is (= 800 (:cache-read-tokens cost)) "the split is still carried")
    (is (nil? (:total-usd (first events))))
    (is (nil? (:delta-usd (first events))))
    (is (nil? (:cost-usd (last entries))))))
