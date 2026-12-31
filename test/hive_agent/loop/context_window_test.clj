(ns hive-agent.loop.context-window-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.context-strategy :as cs]
            [hive-agent.loop.init :as init]
            [hive-agent.loop.schema :as schema]
            [malli.core :as m]))

(defn- history
  "A message vector that `cs/estimate-tokens` counts as `n` tokens."
  [n]
  [{:role "user" :content (apply str (repeat (* 4 n) \x))}])

(def ^:private measured
  "12% of a 128k window, the measured peak per-call context."
  (history 15360))

(deftest the-fraction-is-computed-against-the-cap
  (is (= 16000 (cs/effective-window {:context-window 16000 :model-window 128000})))
  (is (== 0.96 (cs/window-fraction {:context-window 16000 :model-window 128000} measured))))

(deftest an-unset-cap-leaves-the-model-window
  (is (= 128000 (cs/effective-window {:model-window 128000})))
  (is (== 0.12 (cs/window-fraction {:model-window 128000} measured))))

(deftest a-cap-never-widens-the-real-window
  (is (= 128000 (cs/effective-window {:context-window 1000000 :model-window 128000}))))

(deftest a-trigger-inert-at-128k-fires-at-16k
  (testing "same measured token count, same 0.9 trigger"
    (is (false? (cs/window-pressure? {:model-window 128000} 0.9 measured)))
    (is (true?  (cs/window-pressure? {:context-window 16000 :model-window 128000} 0.9 measured)))))

(deftest no-known-window-never-fires
  (is (nil? (cs/effective-window {})))
  (is (nil? (cs/window-fraction {} measured)))
  (is (false? (cs/window-pressure? {} 0.0 measured))))

(deftest the-run-config-accepts-both-windows
  (is (m/validate schema/RunConfig {:task "t" :context-window 16000 :model-window 128000}))
  (is (not (m/validate schema/RunConfig {:task "t" :context-window 0}))))

(deftest the-windows-travel-in-compress-opts-and-only-as-positive-integers
  (with-redefs [init/resolve-base-config         (constantly {:kg-compress false :context-strategy "raw"})
                init/resolve-llm-router          (constantly nil)
                init/resolve-transcript-store    (constantly nil)
                init/register-transcript-store!  (fn [_ store] store)
                init/create-kg-store             (constantly nil)
                init/seed-kg!                    (constantly nil)
                hive-agent.loop.io/ensure-kg-dir! (fn [id] (str "/nonexistent/" id))]
    (testing "positive integers are carried"
      (is (= {:context-window 32000 :model-window 128000}
             (-> (init/init-loop-context {:task "t" :agent-id "a" :tools []
                                          :context-window 32000 :model-window 128000})
                 :compress-opts
                 (select-keys [:context-window :model-window])))))
    (testing "absent or non-positive leaves them unset"
      (let [opts (:compress-opts (init/init-loop-context {:task "t" :agent-id "b" :tools []
                                                          :context-window 0}))]
        (is (nil? (:context-window opts)))
        (is (nil? (:model-window opts)))))))

(deftest token-budget-reaches-initial-context-builder
  (let [seen (atom nil)]
    (with-redefs [hive-agent.loop.init/resolve-base-config
                  (constantly {:kg-compress false :context-strategy "raw"})
                  hive-agent.loop.init/resolve-llm-router
                  (constantly nil)
                  hive-agent.loop.init/resolve-transcript-store
                  (constantly nil)
                  hive-agent.loop.init/register-transcript-store!
                  (fn [_ store] store)
                  hive-agent.loop.init/create-kg-store
                  (constantly nil)
                  hive-agent.loop.init/seed-kg!
                  (constantly nil)
                  hive-agent.loop.io/ensure-kg-dir!
                  (fn [id] (str "/nonexistent/" id))
                  hive-agent.context.core/build-context
                  (fn [opts] (reset! seen opts) [])]
      (init/init-loop-context {:task "t" :agent-id "a" :tools [] :token-budget 123})
      (is (= 123 (:token-budget @seen))))))
