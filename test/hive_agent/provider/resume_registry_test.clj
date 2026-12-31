(ns hive-agent.provider.resume-registry-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.provider.rewire :as rewire]
            [hive-agent.provider.rewire-trifecta-test :as rt]
            [hive-mcp.agent.ling.headless-registry :as registry]
            [hive-spi.addon.headless :as headless]))

(defn- recording-backend [seen]
  (reify headless/IHeadlessBackend
    (headless-id [_] :hive-agent)
    (headless-spawn! [_ ctx opts]
      (swap! seen conj [ctx opts])
      (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(deftest resume-pass-through-registered-host-gate
  (let [seen (atom [])
        registered (atom nil)
        previous (registry/get-headless-backend :hive-agent)
        previous-opts (registry/headless-metadata :hive-agent)]
    (try
      (rewire/rewire! (atom {:backend (recording-backend seen)})
                      {:routing-env (fn [_] (rt/env-of #{:kimi}))
                       :register! (fn [id backend opts]
                                    (reset! registered [id backend opts])
                                    (registry/register-headless! id backend opts))
                       :update-wave! (fn [& _] nil)})
      (let [[id door _] @registered
            resume {:run-id "prior-run" :prompt "continue"}
            spawn-opts {:resume resume :chat-run-id "next-run" :task "continue"}
            capabilities (registry/headless-capabilities id)]
        (testing "the host registry sees the addon registration, not just an isolated metadata map"
          (is (= :hive-agent id))
          (is (identical? door (registry/get-headless-backend id)))
          (is (contains? capabilities :chat-points)))
        (testing "the registered single-ling door delivers both chat-point inputs"
          (is (= "r" (headless/headless-spawn! (registry/get-headless-backend id)
                                               {:id "r" :model "kimi"} spawn-opts)))
          (is (= resume (get-in @seen [0 1 :resume])))
          (is (= "next-run" (get-in @seen [0 1 :chat-run-id])))))
      (finally
        (registry/deregister-headless! :hive-agent)
        (when previous
          (registry/register-headless! :hive-agent previous previous-opts))))))
