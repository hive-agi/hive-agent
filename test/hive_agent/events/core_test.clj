(ns hive-agent.events.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive.events :as ev]
            [hive-agent.events.builders :as builders]
            [hive-agent.events.core :as events]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.events.taxonomy :as taxonomy]))

(deftest core-facade-reexports-event-slice
  (testing "core preserves the public event API after namespace split"
    (is (identical? taxonomy/bounded-contexts events/bounded-contexts))
    (is (identical? taxonomy/event-taxonomy events/event-taxonomy))
    (is (identical? builders/event events/event))
    (is (identical? dispatch/emit! events/emit!))))

(deftest event-adds-taxonomy-metadata
  (testing "event builder attaches id and bounded context"
    (is (= [:loop/turn-started
            {:agent-id "a1"
             :turn 1
             :strategy :default
             :event/id :loop/turn-started
             :event/context :loop}]
           (events/turn-started {:agent-id "a1"
                                 :turn 1
                                 :strategy :default})))))

(deftest event-rejects-unknown-event-id
  (testing "taxonomy is closed at the builder boundary"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"Unknown hive-agent event"
                          (events/event :unknown/event {})))))

(deftest llm-response-summary-is-stable
  (testing "LLM response events summarize bulky response payloads"
    (let [[event-id payload] (events/llm-response-received
                              {:agent-id "a1"
                               :turn 2
                               :model "m"
                               :response {:content "abcd"
                                          :tool_calls [{:id "c1"}]}})]
      (is (= :llm/response-received event-id))
      (is (= :llm (:event/context payload)))
      (is (= 1 (:tool-calls payload)))
      (is (= 4 (:content-len payload)))
      (is (false? (:error? payload)))
      (is (not (contains? payload :response))))))

(deftest emit-is-non-fatal-without-handler
  (testing "unhandled events are observability, not control-flow failures"
    (is (= (events/turn-started {:agent-id "a1" :turn 1 :strategy :default})
           (events/emit! (events/turn-started {:agent-id "a1"
                                               :turn 1
                                               :strategy :default}))))))

(deftest emit-dispatches-registered-handler
  (testing "registered hive-events handlers receive domain events"
    (let [seen (atom nil)
          id :loop/turn-started]
      (try
        (ev/register-handler! id
                              (fn [_cofx event-v]
                                (reset! seen event-v)
                                {}))
        (let [event-v (events/turn-started {:agent-id "a1"
                                            :turn 3
                                            :strategy :default})]
          (events/emit! event-v)
          (is (= event-v @seen)))
        (finally
          (ev/remove-handler! id))))))
