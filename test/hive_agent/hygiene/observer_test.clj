(ns hive-agent.hygiene.observer-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.hygiene.observer :as sut]))

(def observation
  {:tool "memory" :command "add" :input {} :cwd "/test"
   :agent-id "test-agent" :at 1000 :outcome :ok})

(def config
  {:hygiene {:idle-gap-ms 5000
             :wrap-stale-context-tokens 10000
             :wrap-stale-active-ms 30000}})

(deftest session-identity-precedence
  (sut/reset-state!)
  (is (= "verified" (sut/session-of (assoc observation
                                          :caller-id "claimed"
                                          :verified-caller-id "verified"))))
  (is (= "claimed" (sut/session-of (assoc observation
                                         :caller-id "claimed"
                                         :verified-caller-id "  "))))
  (is (= "test-agent" (sut/session-of observation)))
  (is (nil? (sut/session-of (assoc observation :agent-id nil)))))

(deftest event-kind-exact-prefixed-and-default
  (sut/reset-state!)
  (is (= :memory-write (sut/event-kind {} observation)))
  (is (= :memory-write (sut/event-kind {} (assoc observation
                                                :tool "mcp__hive__memory"))))
  (is (= :kg-edge (sut/event-kind {} (assoc observation :command "kg edge"))))
  (is (= :tool-activity (sut/event-kind {} (assoc observation :tool "unknown"))))
  (is (= :context (sut/event-kind {:hygiene {:default-kind :context}}
                                  (assoc observation :tool "unknown")))))

(deftest unsuccessful-or-anonymous-observations-produce-no-event
  (sut/reset-state!)
  (is (nil? (sut/observation->event {} (assoc observation :outcome :error))))
  (is (nil? (sut/observation->event {} (assoc observation :agent-id nil))))
  (is (= {:session "test-agent" :kind :memory-write :at 1000}
         (sut/observation->event {} observation))))

(deftest two-observations-are-summarized
  (sut/reset-state!)
  (binding [sut/*config-fn* (constantly config)]
    (sut/observe! observation)
    (sut/observe! (assoc observation :at 2000))
    (is (= 2 (:events (sut/session-summary "test-agent" 3000))))
    (is (= {:memory-write 2}
           (:counts (sut/session-summary "test-agent" 3000))))))

(deftest missing-thresholds-disable-summaries
  (sut/reset-state!)
  (binding [sut/*config-fn* (constantly {:hygiene {}})]
    (sut/observe! observation)
    (is (nil? (sut/session-summary "test-agent" 3000)))))

(deftest config-failure-does-not-escape-observe
  (sut/reset-state!)
  (binding [sut/*config-fn* (fn [] (throw (ex-info "unavailable" {})))]
    (is (nil? (sut/observe! observation)))))
