(ns hive-agent.loop.spawn-auth-recovery-test
  "Spawn path of the auth-recovery rail (OAUTH-CACHE-STALE, 2026-10-08): a
   ling whose FIRST LLM call 4xxs on a stale OAuth credential gets one
   reload-and-retry before the run is marked error. The ling is built by the
   real bb-loop factory; the provider, the credential source and the shout
   port are injected stubs. No var is redefined, no file is touched."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.auth.credential-source :as csrc]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]))

(defn- provider
  "Accepts only the token \"tok-NEW\"; any other answers 429 seven_day."
  [cached calls]
  (reify proto/ILLMProvider
    (chat-completion [_ _]
      (swap! calls inc)
      (if (= "tok-NEW" (:token @cached))
        {:role "assistant" :content "done" :finish_reason "stop"}
        (throw (ex-info "Anthropic API error: 429"
                        {:status 429 :claim "seven_day" :reset 1791800000}))))
    (chat-completion-stream [_ _] (throw (ex-info "no streaming" {})))))

(defn- source [cached on-disk]
  (reify csrc/ICredentialSource
    (current [_] @cached)
    (reload! [_] (reset! cached on-disk))))

(defn- spawn! [prov src shouts]
  (let [factory (bba/make-bb-loop-factory {:provider prov})
        loop    (factory "ling-spawn" {:project-id "proj" :parent-id "coord-1" :task "t"
                                       :model "claude-opus-5-5" :provider :anthropic
                                       :chat-points? false :stall-ms 0 :max-turns 3
                                       :credential-source src
                                       :shout-fn (fn [_ e d] (swap! shouts conj [e d]) nil)})]
    (agentic/start! loop {})
    (agentic/collect-response! loop {:timeout-ms 10000})))

(defn- recovery-shouts [shouts]
  (filterv #(and (= :progress (first %)) (= :llm/auth-recovery (:event (second %)))) @shouts))

(deftest a-first-call-429-on-a-switched-account-reloads-and-the-ling-completes
  (let [cached (atom {:token "tok-OLD" :account "acct-a"})
        calls (atom 0) shouts (atom [])
        result (spawn! (provider cached calls)
                       (source cached {:token "tok-NEW" :account "acct-b"})
                       shouts)
        [[_ data] :as rs] (recovery-shouts shouts)]
    (is (= 2 @calls) "the 4xx'd first call and one retry")
    (is (= :outcome/completed (:outcome-variant result)) (pr-str result))
    (testing "one progress shout through the run's own port, hashes only"
      (is (= 1 (count rs)))
      (is (= :retry (:verdict data)))
      (is (re-find #"auth-recovery anthropic 429" (:message data)))
      (is (not-any? #(str/includes? (pr-str %) "tok-") @shouts)))))

(deftest an-unchanged-credential-ends-the-run-as-today
  (let [cached (atom {:token "tok-OLD" :account "acct-a"})
        calls (atom 0) shouts (atom [])
        result (spawn! (provider cached calls)
                       (source cached {:token "tok-OLD" :account "acct-a"})
                       shouts)]
    (is (= 1 @calls) "seven_day with nothing new on disk fails fast, no extra retry")
    (is (= :outcome/error (:outcome-variant result)))
    (is (= [:fall-through] (mapv (comp :verdict second) (recovery-shouts shouts))))))
