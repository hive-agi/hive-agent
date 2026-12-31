(ns hive-agent.loop.nudge-recycle-config-test
  "A nudge (ss reply -> hivemind nudge -> agent dispatch) that restarts an
   ended ling builds its new loop from the ling's own dispatch ctx, so the
   run keeps the model and provider the ling was spawned with. And a nudge
   whose registry row has ended while the ling's run is live elsewhere is
   queued into that live run, never recycled past it."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.events.bridge :as bridge]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-agent.loop.finished-runs :as finished]))

(use-fixtures :each (fn [t] (run-guard/reset-all!) (t) (run-guard/reset-all!)))

(defn- wait-until [pred]
  (loop [n 0]
    (cond (pred) true
          (> n 300) false
          :else (do (Thread/sleep 10) (recur (inc n))))))

(defn- gated-loop
  "A real bb loop for AGENT-ID whose llm blocks on GATE each call, records
   each call's notices into SEEN, and finishes once it has seen a nudge or
   on its first call when FINISH? is true."
  [agent-id gate seen finish? & [cfg]]
  (bba/make-bb-agentic-loop
   {:task (:task cfg)
    :agent-id agent-id :max-turns 20 :chat-points? false :stall-ms 0
    :shout-fn (fn [& _]) :reap-fn (fn [_])
    :llm-fn (fn [_ state]
              (swap! seen conj (mapv :content (:budget/notices state)))
              @gate
              (if (or finish? (some #(re-find #"nudge" (str %)) (mapcat identity @seen)))
                {:content "done"}
                {:tool_calls [{:id (str (count @seen)) :function {:name "x" :arguments "{}"}}]}))}))

(defn- quiet [f]
  (with-redefs [bridge/session-started! (fn [_]) bridge/session-ended! (fn [_])
                bridge/turn-started! (fn [_]) bridge/llm-response-received! (fn [_])
                bridge/transcript-entry-recorded! (fn [_])
                bridge/headless-status-changed! (fn [_])
                bridge/dispatch-timed-out! (fn [_])]
    (f)))

(deftest a-nudge-to-an-ended-ling-is-refused-and-builds-no-loop
  (quiet
   (fn []
     (let [cfgs    (atom [])
           events  (atom [])
           factory (fn [id cfg]
                     (swap! cfgs conj cfg)
                     (gated-loop id (doto (promise) (deliver :go)) (atom []) true cfg))
           backend (adapter/make-agentic-loop-backend factory :test #{})
           ctx     {:id "ling-sol" :cwd "/tmp" :model "gpt-6-sol" :provider :chatgpt}]
       (with-redefs [bridge/dispatch-completed! #(swap! events conj [:completed %])
                     bridge/dispatch-failed! #(swap! events conj [:failed %])]
         (headless/headless-spawn! backend ctx {:first-turn-grace-ms 0})
         (headless/headless-dispatch! backend ctx {:task "first nudge" :task-id "t-1" :timeout-ms 5000})
         (is (wait-until #(= 1 (count @events))) "the first nudge ran the idle loop")
         (is (= "gpt-6-sol" (:model (first @cfgs))) "the run is sent the ling's own model")
         (is (= :chatgpt (:provider (first @cfgs))) "and bills the ling's own provider")
         (let [refused (try (headless/headless-dispatch! backend ctx {:task "second nudge" :task-id "t-2" :timeout-ms 5000})
                            nil
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))]
           (is (= :ling/run-finished (:error refused))
               "a nudge to the ended ling is refused, not restarted"))
         (Thread/sleep 50)
         (is (= 1 (count @cfgs)) "no new loop was built in the ling's worktree")
         (is (= [:completed] (mapv first @events)) (pr-str @events)))))))

(defn- ending-loop
  "A loop that ends its run with RESULT the moment it starts."
  [result]
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state [_] @state)
      (start! [_ _] (reset! state (ss/agent-session-state :session/done)) {:session-id "stub"})
      (send-message! [_ _] {:queued? false :reason :not-running})
      (collect-response! [_ _] result)
      (abort! [_] {:aborted? true})
      (cost [_] {:total-cost-usd 0.0 :turns 1})
      (transcript [_] []))))

(deftest a-nudge-that-recycles-an-involuntarily-ended-ling-keeps-its-own-config
  (quiet
   (fn []
     (doseq [[label ending] [["evicted" {:aborted? true :killed-by :session-registry :tool-calls-made 1}]
                             ["crashed" {:error true :error-message "boom"}]]]
       (run-guard/reset-all!) (finished/reset-all!)
       (let [cfgs    (atom [])
             factory (fn [_ cfg]
                       (swap! cfgs conj cfg)
                       (ending-loop (if (= 1 (count @cfgs)) ending {:result "ok"})))
             backend (adapter/make-agentic-loop-backend factory :test #{})
             id      (str "ling-sol-" label)
             ctx     {:id id :cwd "/tmp" :model "gpt-6-sol" :provider :chatgpt}]
         (headless/headless-spawn! backend ctx {:task "first" :first-turn-grace-ms 0})
         (is (wait-until #(finished/lookup id)) label)
         (headless/headless-dispatch! backend ctx {:task "second nudge" :task-id "t-2" :timeout-ms 5000})
         (is (wait-until #(= 2 (count @cfgs))) (str label ": the ended ling was recycled"))
         (let [recycled (last @cfgs)]
           (is (= "gpt-6-sol" (:model recycled))
               (str label ": the restarted run is sent the ling's own model"))
           (is (= :chatgpt (:provider recycled))
               (str label ": it bills the ling's own provider, not the host default"))
           (is (= "/tmp" (:cwd recycled)) (str label ": and runs in the ling's own worktree"))
           (is (= "second nudge" (:task recycled)) label)))))))

(deftest a-nudge-past-an-ended-registry-row-is-queued-into-the-live-run
  (quiet
   (fn []
     (let [made-a  (atom 0)
           events  (atom [])
           backend-a (adapter/make-agentic-loop-backend
                      (fn [id _cfg]
                        (swap! made-a inc)
                        (gated-loop id (doto (promise) (deliver :go)) (atom []) true))
                      :test-a #{})
           gate    (promise)
           seen-b  (atom [])
           backend-b (adapter/make-agentic-loop-backend
                      (fn [id _cfg] (gated-loop id gate seen-b false))
                      :test-b #{})
           ctx     {:id "ling-two-doors" :cwd "/tmp"}]
       (with-redefs [bridge/dispatch-completed! #(swap! events conj [:completed %])
                     bridge/dispatch-failed! #(swap! events conj [:failed %])]
         ;; Door A ran the ling once; its registry keeps the ended loop.
         (headless/headless-spawn! backend-a ctx {:first-turn-grace-ms 0})
         (headless/headless-dispatch! backend-a ctx {:task "first" :task-id "t-a" :timeout-ms 5000})
         (is (wait-until #(= 1 (count @events))))
         ;; Door B now holds the ling's live run.
         (headless/headless-spawn! backend-b ctx {:first-turn-grace-ms 0})
         (headless/headless-dispatch! backend-b ctx {:task "work" :task-id "t-b" :timeout-ms 5000})
         (is (wait-until #(seq @seen-b)) "the live run is in its first call")
         ;; A nudge through door A reaches the live run.
         (headless/headless-dispatch! backend-a ctx {:task "nudge: status?" :task-id "t-n" :timeout-ms 5000})
         (Thread/sleep 50)
         (is (= 1 @made-a) "door A built no second loop past its ended row")
         (deliver gate :go)
         (is (wait-until #(some (fn [ns] (some #{"nudge: status?"} ns)) @seen-b))
             "the nudge was injected into the live run")
         (is (wait-until #(= 2 (count @events))))
         (Thread/sleep 50)
         (is (= [:completed :completed] (mapv first @events))
             "no dispatch failed and the nudge announced no run of its own"))))))
