(ns hive-agent.loop.spawn-model-forward-test
  "hive-mcp puts :requested-model (the name the caller asked for, before alias
   or prefix resolution) and :available-models (the resolved provider's served
   list) into the spawn ctx. build-spawn-config forwards both into the run
   config, unchanged when present and absent when absent, so a provider
   rejection names the requested name and the served models instead of the
   configured fallback. Injected provider, no network."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.resilience :as resilience]
            [hive-agent.loop.bb-agentic :as bb]
            [hive-agent.loop.schema :as schema]
            [hive-agent.loop.spawn :as spawn]
            [hive-contracts.agent.ports :as agentic]))

(def ^:private served ["k3" "k2.6-turbo"])

(def ^:private ctx-with-both
  {:id "fwd-ling" :model "kimi-code/k3" :provider :kimi
   :requested-model "kimi" :available-models served})

(deftest a-ctx-with-both-keys-yields-a-config-with-both
  (let [cfg (spawn/build-spawn-config ctx-with-both {} ["fallback-a"])]
    (is (= "kimi" (:requested-model cfg)))
    (is (= served (:available-models cfg)))))

(deftest a-ctx-without-them-yields-a-config-without-the-keys
  (let [cfg (spawn/build-spawn-config {:id "fwd-ling" :model "kimi-code/k3" :provider :kimi}
                                      {} ["fallback-a"])]
    (is (not (contains? cfg :requested-model)))
    (is (not (contains? cfg :available-models))))
  (testing "nil values are absent too, not nil keys"
    (let [cfg (spawn/build-spawn-config {:id "x" :requested-model nil :available-models nil}
                                        {} [])]
      (is (not (contains? cfg :requested-model)))
      (is (not (contains? cfg :available-models)))))
  (testing "no default is invented from the model or the fallback chain"
    (let [cfg (spawn/build-spawn-config {:id "x" :model "m"} {} ["m" "n"])]
      (is (not-any? #(contains? cfg %) [:requested-model :available-models])))))

(defn- rejecting-404 []
  (reify proto/ILLMProvider
    (chat-completion [_ _] (throw (ex-info "kimi API error: 404 model not found" {:status 404})))
    (chat-completion-stream [_ _] (throw (ex-info "stream not used" {})))))

(defn- terminal-error
  "The :error shout data of a bb loop built from the spawn config of CTX,
   run against a provider that answers 404."
  [ctx]
  (let [shouts (atom [])
        cfg    (merge (spawn/build-spawn-config ctx {:task "probe"} [])
                      {:chat-points? false :stall-ms 0 :max-turns 5 :llm-retries 0
                       :shout-fn (fn [_ event data] (swap! shouts conj [event data]))})
        lp     ((bb/make-bb-loop-factory {:provider (rejecting-404)}) (:id ctx) cfg)]
    (agentic/start! lp {})
    (agentic/collect-response! lp {:timeout-ms 10000})
    (some (fn [[event data]] (when (= :error event) data)) @shouts)))

(deftest a-404-names-the-requested-name-and-the-served-models
  (with-redefs [resilience/configured-models (constantly ["configured-fallback"])]
    (let [data (terminal-error ctx-with-both)
          msg  (str (:message data))]
      (is (some? data) "the run ends with an :error shout")
      (is (str/includes? msg "model \"k3\" sent to provider kimi"))
      (is (str/includes? msg "(requested \"kimi\")") msg)
      (is (str/includes? msg "configured models for kimi: k3, k2.6-turbo") msg)
      (is (not (str/includes? msg "configured-fallback"))
          "the served list from the spawn wins over the configured fallback"))))

(deftest run-config-declares-the-two-optional-keys
  (let [declared (set (map first (m/children schema/RunConfig)))]
    (is (contains? declared :requested-model))
    (is (contains? declared :available-models)))
  (is (m/validate schema/RunConfig {:task "t" :requested-model "kimi" :available-models served}))
  (is (m/validate schema/RunConfig {:task "t"}) "both stay optional")
  (is (not (m/validate schema/RunConfig {:task "t" :requested-model 7})))
  (is (not (m/validate schema/RunConfig {:task "t" :available-models "k3"}))))
