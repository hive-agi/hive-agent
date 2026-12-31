(ns hive-agent.loop.ling-route-probe-test
  "Stub-only integration probe for dispatch routing, stalled status, and first-call exit."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-spi.addon.headless :as headless]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.provider.wave :as wave]
            [hive-agent.provider.catalog :as catalog]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.loop.spawn :as spawn]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]))

(deftest dispatch-of-existing-ling-keeps-its-route-and-reports-stalled-age
  (let [configs (atom [])
        routed (atom [])
        state (atom (ss/agent-session-state :session/idle))
        gate (promise)
        started (promise)
        fake (reify agentic/IAgenticLoop
               (session-state [_] @state)
               (start! [_ _]
                 (reset! state (ss/agent-session-state :session/running))
                 (deliver started true)
                 {})
               (send-message! [_ _] nil)
               (collect-response! [_ _] (deref gate 10000 {:timeout true}))
               (abort! [_] (deliver gate {:error true}) {:aborted? true})
               (cost [_] {:turns 1 :tool-calls 0 :last-progress-at (- (System/currentTimeMillis) 90000)})
               (transcript [_] []))
        adapter (adapter/make-agentic-loop-backend
                 (fn [_ cfg] (swap! configs conj cfg) fake) :stub #{})
        backend (reify headless/IHeadlessBackend
                  (headless-id [_] :stub)
                  (headless-spawn! [_ ctx opts] (headless/headless-spawn! adapter ctx opts))
                  (headless-dispatch! [_ ctx opts]
                    (swap! routed conj ctx)
                    (headless/headless-dispatch! adapter ctx opts))
                  (headless-status [_ ctx ds-status] (headless/headless-status adapter ctx ds-status))
                  (headless-kill! [_ ctx] (headless/headless-kill! adapter ctx))
                  (headless-interrupt! [_ ctx] (headless/headless-interrupt! adapter ctx)))
        env {:table vendors/seed-table
             :catalog (catalog/catalog {:table vendors/seed-table
                                        :subscriptions {:providers {:claude {}}}
                                        :direct-oauth-providers #{:anthropic}})
             :default-request {:provider :anthropic}
             :fallbacks (fn [] ["openrouter/unrelated"])}
        door (wave/single-ling-backend backend (wave/substrate-opts env))
        ctx {:id "route-probe" :cwd "/tmp" :provider :anthropic :model "claude-opus-5-5"}]
    (headless/headless-spawn! door ctx {})
    (headless/headless-dispatch! door {:id "route-probe" :cwd "/tmp" :model "openrouter/unrelated"}
                                 {:task "work" :timeout-ms 10000})
    (try
      (is (= [:anthropic "claude-opus-5-5" :oauth]
             ((juxt :provider :model :auth-mode) (first @configs)))
          "the existing loop was created on Anthropic")
      (is (= [:anthropic "claude-opus-5-5" :oauth]
             ((juxt :provider :model :auth-mode) (first @routed)))
          "the door restores the original route rather than the dispatch caller's model")
      (is (= 1 (count @configs)) "dispatch reused the existing loop")
      ;; The dispatch starts the loop on its own future: the status is read
      ;; once that start happened, not raced against it.
      (is (deref started 5000 false) "the dispatch started the existing loop")
      (let [status (headless/headless-status door ctx :working)]
        (is (= :running (:slave/status status)))
        (is (<= 90000 (:liveness-age-ms status))
            "a blocked backend cannot look freshly alive merely because its registry says working"))
      (finally (deliver gate {:result "done" :outcome-variant :outcome/completed})))))

(deftest first-turn-call-failure-shouts-one-terminal-error
  (let [shouts (atom [])
        loop (bba/make-bb-agentic-loop
              {:agent-id "route-failure" :task "probe" :chat-points? false
               :stall-ms 0
               :shout-fn (fn [id event data] (swap! shouts conj [id event data]))
               :llm-fn (fn [_ _] {:error {:error :llm/call-failed
                                           :message "handler error"
                                           :recovery/rail :permanent}})})]
    (agentic/start! loop {})
    (let [result (agentic/collect-response! loop {:timeout-ms 5000})
          terminal (filterv (comp xs/terminal-events second) @shouts)]
      (is (= :outcome/error (:outcome-variant result)))
      (is (= 0 (:tool-calls-made result)))
      (is (= 1 (count terminal)))
      (is (= :error (second (first terminal)))))))

(deftrifecta stalled-loop-age
  hive-agent.loop.spawn/liveness-age-ms
  {:golden-path "test/golden/loop/stalled-loop-age.edn"
   :apply? true
   :cases {:stalled [100000 10000]
           :recent [100000 99000]
           :clock-reversal [1000 2000]
           :no-progress [1000 nil]}
   :gen (gen/tuple (gen/choose 0 100000) (gen/one-of [(gen/return nil) (gen/choose 0 100000)]))
   :pred #(or (nil? %) (and (number? %) (<= 0 %)))
   :num-tests 100
   :mutations [["pretend alive" (fn [_ _] 0)]
               ["negative age" (fn [now last-progress]
                                 (when last-progress (- now last-progress)))]]})
