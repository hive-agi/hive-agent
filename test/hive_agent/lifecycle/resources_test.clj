(ns hive-agent.lifecycle.resources-test
  "hive-agent.lifecycle.resources: a golden over a ling's resource lifecycle
   through the hive-spi IResourceOwner port and registry: make, attach
   channels, release, release again."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is]]
            [hive-agent.lifecycle.resources :as resources]
            [hive-spi.lifecycle.ports :as lifecycle]
            [hive-spi.lifecycle.registry :as reg]
            [hive-test.golden :refer [deftest-golden]]))

(defn- lifecycle-trace []
  (let [id    "resources-test-ling"
        owner (resources/make-ling-resources id (fn [] ["src/a.clj"]))
        ch1   (async/chan)
        ch2   (async/chan)
        _     (resources/register-channel! id ch1)
        _     (resources/register-channel! id ch2)
        _     (resources/register-channel! id ch1)
        held  (lifecycle/owned-resources owner)
        _     (resources/release-ling-resources! id)]
    {:owner-id          (lifecycle/owner-id owner)
     :held              (update held :cache-keys vec)
     :registered-after  (some? (reg/get-resource-owner id))
     :channels-closed   (mapv #(nil? (async/poll! %)) [ch1 ch2])
     :released-again    (resources/release-ling-resources! id)
     :unknown-ling-chan (some? (resources/register-channel! "nobody" (async/chan)))}))

(deftest-golden ling-resource-lifecycle
  "test/golden/lifecycle/resources.edn"
  (lifecycle-trace))

(deftest register-channel-returns-the-channel-unchanged
  (let [ch (async/chan)]
    (is (identical? ch (resources/register-channel! "nobody" ch)))))
