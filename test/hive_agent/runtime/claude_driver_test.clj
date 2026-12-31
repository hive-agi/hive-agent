(ns hive-agent.runtime.claude-driver-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.claude :as claude]
            [hive-agent.runtime.claude-driver :as driver]
            [hive-agent.runtime.event-stream :as stream]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.worker :as worker]))

(def session-id "00000000-0000-4000-8000-000000000099")

(defrecord SessionStub [callbacks events closed exited sent]
  stream/IEventStream
  (send-message! [_ message]
    (swap! sent conj message)
    (doseq [event events] ((:on-event callbacks) event))
    {:ok nil})
  (close! [_] (deliver closed true) {:ok nil})
  lifetime/IProcessExit
  (await-exit! [_ timeout-ms] (deref exited timeout-ms false)))

(defrecord SessionsStub [events closed exited sent]
  driver/IClaudeSessionFactory
  (open-session! [_ _ callbacks]
    (->SessionStub callbacks events closed exited sent)))

(deftest completed-response-waits-for-native-exit
  (let [closed (promise) exited (promise) sent (atom []) output (atom [])
        execution (driver/driver
                    (->SessionsStub
                      [{:type "assistant" :session_id session-id
                        :message {:content [{:type "text" :text "answer"}]}}
                       {:type "result" :session_id session-id :is_error false}]
                      closed exited sent))
        job (future (worker/execute! execution session-id "hello" #(swap! output conj %) (constantly false)))]
    (try
      (is (true? (deref closed 1000 false)))
      (is (= ::pending (deref job 0 ::pending)))
      (deliver exited true)
      (is (= {:state :succeeded} (deref job 1000 ::timeout)))
      (is (= [{:role :assistant :content "answer"}] @output))
      (is (= 1 (count @sent)))
      (finally (deliver exited true)))))

(deftest cancellation-closes-same-session-without-replay
  (let [closed (promise) exited (promise) sent (atom [])
        execution (driver/driver (->SessionsStub [] closed exited sent))
        job (future (worker/execute! execution session-id "hello" identity (constantly true)))]
    (try
      (is (true? (deref closed 1000 false)))
      (is (= ::pending (deref job 0 ::pending)))
      (deliver exited true)
      (is (= {:state :cancelled} (deref job 1000 ::timeout)))
      (is (= 1 (count @sent)))
      (finally (deliver exited true)))))

(deftest provider-refusal-fails-without-exporting-diagnostic
  (let [closed (promise) exited (promise) sent (atom []) output (atom [])
        execution (driver/driver
                    (->SessionsStub
                      [{:type "assistant" :session_id session-id :error "invalid_request"
                        :message {:content [{:type "text" :text "private diagnostic"}]}}
                       {:type "result" :session_id session-id :is_error true :subtype "success"}]
                      closed exited sent))]
    (deliver exited true)
    (is (= {:state :failed}
           (worker/execute! execution session-id "hello" #(swap! output conj %) (constantly false))))
    (is (empty? @output))
    (is (true? (deref closed 1000 false)))))

(deftest claude-execution-selects-only-supported-models
  (let [paths {:binary "/native/claude" :profile "/private/profile" :home "/home/operator"
               :claude-home "/home/operator/.claude" :workspace "/projects/owned"}
        execution (driver/driver (driver/->NativeSessions paths))
        selected (worker/with-model execution "haiku")]
    (is (satisfies? worker/IModelSelection execution))
    (is (identical? execution (worker/with-model execution nil)))
    (is (= "haiku" (get-in selected [:sessions :paths :model])))
    (is (nil? (get-in execution [:sessions :paths :model])))
    (is (= :claude/unsupported-model
           (:error (ex-data (try (worker/with-model execution "gpt-5")
                                 (catch clojure.lang.ExceptionInfo e e))))))
    (is (= :claude/model-selection-unavailable
           (:error (ex-data (try (worker/with-model
                                   (driver/driver (->SessionsStub [] (promise) (promise) (atom [])))
                                   "haiku")
                                 (catch clojure.lang.ExceptionInfo e e))))))))

(deftest selected-model-flows-through-native-session-launch
  (let [paths {:binary "/native/claude" :profile "/private/profile" :home "/home/operator"
               :claude-home "/home/operator/.claude" :workspace "/projects/owned"}
        sessions (:sessions (worker/with-model (driver/driver (driver/->NativeSessions paths)) "sonnet"))
        plans (atom [])]
    (with-redefs [claude/start!
                  (fn [launch-paths _callbacks]
                    (swap! plans conj (claude/launch-plan launch-paths)))]
      (driver/open-session! sessions session-id {})
      (driver/resume-session! sessions session-id {}))
    (is (= 2 (count @plans)))
    (doseq [plan @plans]
      (is (contains? (set (partition 2 1 (:argv plan))) ["--model" "sonnet"]))
      (is (contains? (set (partition 2 1 (:argv plan))) ["--tools" "Read"])))
    (is (= ["--session-id" session-id] (vec (take-last 2 (:argv (first @plans))))))
    (is (= ["--resume" session-id] (vec (take-last 2 (:argv (second @plans))))))))
