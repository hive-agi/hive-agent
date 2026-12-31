(ns hive-agent.tools.bridge-warm-up-test
  "an earlier bug report: lings resumed right after a hive-mcp
   restart died within a few turns on 'handler error ... timeout' while the
   addons were still initialising. During the host's warm-up window a
   delegated call that times out in its handler is retried, with backoff;
   after the window a timeout is answered at once, as before."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.test-support.ungated :as ungated]))

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(defn- ctx [executor warm? sleeps]
  (assoc (bridge/make-context {:cwd "/tmp" :agent-id "w"})
         :resolve-executor (constantly executor)
         :warm-up? (constantly warm?)
         :warm-up-sleep (fn [ms] (swap! sleeps conj ms))))

(defn- flaky [fails calls]
  (fn [_tool _args]
    (if (<= (swap! calls inc) fails)
      {:success false :error "handler error: Timeout after 30000ms waiting for hive.carto"}
      {:success true :result "ok"})))

(defn- call [c]
  (:content (bridge/execute-tool-call c {:id "1" :function {:name "memory" :arguments {:command "search"}}})))

(deftest a-handler-timeout-in-the-warm-up-window-is-retried
  (let [calls (atom 0) sleeps (atom [])]
    (is (= "ok" (call (ctx (flaky 2 calls) true sleeps))))
    (is (= 3 @calls))
    (is (= 2 (count @sleeps)))
    (is (apply < @sleeps) "the backoff grows")))

(deftest the-retries-are-bounded
  (let [calls (atom 0) sleeps (atom [])]
    (is (str/includes? (call (ctx (flaky 99 calls) true sleeps)) "Timeout"))
    (is (= 4 @calls) "one call and three retries")))

(deftest outside-the-window-or-for-other-errors-nothing-is-retried
  (testing "warm host"
    (let [calls (atom 0) sleeps (atom [])]
      (is (str/includes? (call (ctx (flaky 1 calls) false sleeps)) "Timeout"))
      (is (= 1 @calls))))
  (testing "a non-timeout error during warm-up"
    (let [calls (atom 0) sleeps (atom [])
          ex    (fn [_ _] (swap! calls inc) {:success false :error "unknown command"})]
      (is (str/includes? (call (ctx ex true sleeps)) "unknown command"))
      (is (= 1 @calls)))))

(deftest a-tools-own-timeout-is-never-retried
  ;; CI 78298: a bash call past its own timeout_ms, retried during warm-up,
  ;; re-ran the command four times and hid the hung process from the probe
  (doseq [err ["Command timed out after 2000ms" "Tool call timed out after 30000ms"]]
    (let [calls (atom 0) sleeps (atom [])
          ex    (fn [_ _] (swap! calls inc) {:success false :error err})]
      (is (str/includes? (call (ctx ex true sleeps)) "timed out") err)
      (is (= 1 @calls) err)
      (is (= [] @sleeps) err))))
