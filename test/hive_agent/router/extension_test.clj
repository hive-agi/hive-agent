(ns hive-agent.router.extension-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.router.extension :as sut]))

(def member-a {:provider "test-provider-a" :model "test-model-a" :weight 1})
(def member-b {:provider "test-provider-b" :model "test-model-b" :weight 1})

(defn test-config
  [strategy]
  {:router {:pools {:frontier [member-a member-b]}
            :work-classes {:review :frontier}
            :tiers {:review-tier :review}
            :strategies {:frontier strategy}
            :health {:window-ms 100000
                     :thresholds {:error 1}}}})

(deftest routes-round-robin-and-advances-the-cursor
  (sut/reset-state!)
  (binding [sut/*config-fn* (constantly (test-config :round-robin))]
    (let [opts {:task "test"}
          spawn-ctx {:request {:tier "review-tier"}}
          first-result (sut/spawn-overlay opts spawn-ctx)
          second-result (sut/spawn-overlay opts spawn-ctx)]
      (is (= ["test-model-a" "test-model-b"]
             (mapv :model [first-result second-result])))
      (is (= 2 (:cursor (sut/strategy-ctx 10000)))
          "two routed spawns advance the cursor twice"))))

(deftest no-tier-preserves-opts-and-cursor
  (sut/reset-state!)
  (binding [sut/*config-fn* (constantly (test-config :round-robin))]
    (let [opts {:task "test" :model "original-model"}]
      (is (identical? opts (sut/spawn-overlay opts {:request {}})))
      (is (= 0 (:cursor (sut/strategy-ctx 10000)))))))

(deftest config-failure-preserves-opts
  (sut/reset-state!)
  (binding [sut/*config-fn* (fn [] (throw (ex-info "unavailable" {})))]
    (let [opts {:task "test" :tier "review-tier"}]
      (is (identical? opts (sut/spawn-overlay opts {:request {:tier "review-tier"}}))))))

(deftest unhealthy-member-is-skipped
  (sut/reset-state!)
  (binding [sut/*config-fn* (constantly (test-config :health-aware))]
    (let [now (System/currentTimeMillis)]
      (sut/record-event! {:provider "test-provider-a"
                          :model "test-model-a"
                          :class :error
                          :at now})
      (is (= #{["test-provider-a" "test-model-a"]}
             (:unhealthy (sut/strategy-ctx now))))
      (is (= "test-model-b"
             (:model (sut/spawn-overlay {} {:request {:tier "review-tier"}})))))))
