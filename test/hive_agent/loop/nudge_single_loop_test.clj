(ns hive-agent.loop.nudge-single-loop-test
  "A nudge (ss reply -> hivemind nudge -> agent dispatch) to a ling whose loop
   is RUNNING is queued into that loop's inbox and read at its next turn;
   it never starts a second loop under the same agent id. Only an idle or
   finished ling is (re)started, and exactly once."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-spi.addon.headless :as headless]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.events.bridge :as bridge]))

(use-fixtures :each (fn [t] (run-guard/reset-all!) (t) (run-guard/reset-all!)))

(defn- wait-until [pred]
  (loop [n 0]
    (cond (pred) true
          (> n 300) false
          :else (do (Thread/sleep 10) (recur (inc n))))))

;; ---------------------------------------------------------------------------
;; Kernel: the inbox is read at the turn boundary
;; ---------------------------------------------------------------------------

(deftest the-kernel-injects-inbox-messages-on-the-next-call
  (let [box    (inbox/make)
        seen   (atom [])
        calls  (atom 0)
        llm-fn (fn [_ state]
                 (swap! seen conj (mapv :content (:budget/notices state)))
                 (case (swap! calls inc)
                   1 (do (inbox/offer! box {:role "user" :content "nudge: report"})
                         {:tool_calls [{:id "t1" :function {:name "x" :arguments "{}"}}]})
                   {:content "done"}))
        out    (bb-ling/run-bb-ling {:task "work" :llm-fn llm-fn :max-turns 10 :inbox box})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= [[] ["nudge: report"]] @seen) "the nudge rode the very next call, once")
    (is (not (inbox/open? box)) "a completed run closes its inbox")))

(deftest a-message-that-arrives-on-the-final-turn-is-answered-not-dropped
  (let [box    (inbox/make)
        seen   (atom [])
        calls  (atom 0)
        llm-fn (fn [_ state]
                 (swap! seen conj (mapv :content (:budget/notices state)))
                 (case (swap! calls inc)
                   1 (do (inbox/offer! box {:role "user" :content "one more thing"})
                         {:content "first answer"})
                   {:content "answered the nudge"}))
        out    (bb-ling/run-bb-ling {:task "work" :llm-fn llm-fn :max-turns 10 :inbox box})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= 2 @calls) "the run went on to answer the queued message")
    (is (= ["one more thing"] (second @seen)))
    (is (= "answered the nudge" (:result out)))))

(deftest a-closed-inbox-refuses-offers
  (let [box (inbox/make)]
    (is (= [] (inbox/drain-or-close! box)))
    (is (false? (inbox/offer! box {:role "user" :content "late"})))))

;; ---------------------------------------------------------------------------
;; Loop: one live loop per agent id
;; ---------------------------------------------------------------------------

(defn- gated-loop
  "A real bb loop for AGENT-ID whose llm blocks on GATE each call and
   records every call's notices into SEEN."
  [agent-id gate seen]
  (bba/make-bb-agentic-loop
   {:agent-id agent-id :max-turns 20 :chat-points? false :stall-ms 0
    :shout-fn (fn [& _]) :reap-fn (fn [_])
    :llm-fn (fn [_ state]
              (swap! seen conj (mapv :content (:budget/notices state)))
              @gate
              (if (some #(re-find #"nudge" (str %)) (mapcat identity @seen))
                {:content "done after nudge"}
                {:tool_calls [{:id (str (count @seen)) :function {:name "x" :arguments "{}"}}]}))}))

(deftest a-second-start-under-a-live-agent-id-is-refused
  (let [gate (promise) seen (atom [])
        a (gated-loop "ling-a" gate seen)
        b (gated-loop "ling-a" (promise) (atom []))]
    (with-redefs [bridge/session-started! (fn [_]) bridge/session-ended! (fn [_])
                  bridge/turn-started! (fn [_]) bridge/llm-response-received! (fn [_])
                  bridge/transcript-entry-recorded! (fn [_])]
      (agentic/start! a {:task "original"})
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"already has a running loop"
                            (agentic/start! b {:task "nudge"})))
      (is (identical? a (run-guard/live "ling-a")))
      (agentic/abort! a)
      (is (nil? (run-guard/live "ling-a")) "an ended run releases its id"))))

;; ---------------------------------------------------------------------------
;; Adapter: dispatch (the nudge path) to a running vs an idle ling
;; ---------------------------------------------------------------------------

(defn- quiet [f]
  (with-redefs [bridge/session-started! (fn [_]) bridge/session-ended! (fn [_])
                bridge/turn-started! (fn [_]) bridge/llm-response-received! (fn [_])
                bridge/transcript-entry-recorded! (fn [_])
                bridge/headless-status-changed! (fn [_])
                bridge/dispatch-timed-out! (fn [_])]
    (f)))

(deftest a-nudge-to-a-running-loop-is-queued-and-consumed-next-turn
  (quiet
   (fn []
     (let [gate     (promise)
           seen     (atom [])
           made     (atom 0)
           events   (atom [])
           factory  (fn [id _cfg] (swap! made inc) (gated-loop id gate seen))
           backend  (adapter/make-agentic-loop-backend factory :test #{})
           ctx      {:id "ling-run" :cwd "/tmp"}]
       (with-redefs [bridge/dispatch-completed! #(swap! events conj [:completed %])
                     bridge/dispatch-failed! #(swap! events conj [:failed %])]
         (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
         (headless/headless-dispatch! backend ctx {:task "original" :task-id "t-0" :timeout-ms 5000})
         (is (wait-until #(seq @seen)) "the original run is in its first call")
         (headless/headless-dispatch! backend ctx {:task "nudge: status?" :task-id "t-1" :timeout-ms 5000})
         (Thread/sleep 50)
         (is (= 1 @made) "no second loop was built for the nudge")
         (deliver gate :go)
         (is (wait-until #(some (fn [ns] (some #{"nudge: status?"} ns)) @seen))
             "the nudge was injected as a user message at the next turn")
         (is (wait-until #(= 1 (count @events))))
         (Thread/sleep 50)
         (is (= [:completed] (mapv first @events))
             "one completion for the one run; the nudge announced none of its own")
         (is (= 1 @made)))))))

(deftest a-nudge-to-an-idle-ling-starts-exactly-one-run
  (quiet
   (fn []
     (let [gate     (doto (promise) (deliver :go))
           seen     (atom [])
           made     (atom 0)
           events   (atom [])
           factory  (fn [id _cfg] (swap! made inc) (gated-loop id gate seen))
           backend  (adapter/make-agentic-loop-backend factory :test #{})
           ctx      {:id "ling-idle" :cwd "/tmp"}]
       (with-redefs [bridge/dispatch-completed! #(swap! events conj [:completed %])
                     bridge/dispatch-failed! #(swap! events conj [:failed %])]
         (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
         (is (= 1 @made))
         (headless/headless-dispatch! backend ctx {:task "nudge: wake" :task-id "t-1" :timeout-ms 5000})
         (is (wait-until #(= 1 (count @events))))
         (Thread/sleep 50)
         (is (= [:completed] (mapv first @events)) "resumed exactly once")
         (is (= 1 @made) "the idle loop itself was started; no extra loop")
         (is (nil? (run-guard/live "ling-idle")) "the finished run released its id"))))))
