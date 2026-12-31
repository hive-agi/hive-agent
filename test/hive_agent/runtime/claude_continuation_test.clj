(ns hive-agent.runtime.claude-continuation-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.claude-driver :as driver]
            [hive-agent.runtime.claude-driver-test :as fixture]
            [hive-agent.runtime.worker :as worker]))

(defrecord ResumeFactory [calls closed exited sent]
  driver/IClaudeSessionFactory
  (open-session! [_ id _] (swap! calls conj [:new id]) (throw (ex-info "Unexpected new session" {})))
  driver/IClaudeSessionResume
  (resume-session! [_ id callbacks]
    (swap! calls conj [:resume id])
    (fixture/->SessionStub callbacks
      [{:type "assistant" :session_id "00000000-0000-4000-8000-000000000001"
        :message {:content [{:type "text" :text "foreign"}]}}
       {:type "assistant" :session_id id :message {:content [{:type "text" :text "answer"}]}}
       {:type "result" :session_id id :is_error false}]
      closed exited sent)))

(deftest restored-session-owns-prompt-output-and-process-exit
  (let [calls (atom []) closed (promise) exited (promise) sent (atom []) output (atom [])
        execution (driver/driver (->ResumeFactory calls closed exited sent))
        job (future (worker/execute-session! execution
                      "00000000-0000-4000-8000-000000000002" "follow-up" fixture/session-id
                      #(swap! output conj %) (constantly false)))]
    (try
      (is (true? (deref closed 1000 false)))
      (is (= ::pending (deref job 0 ::pending)))
      (deliver exited true)
      (is (= {:state :succeeded :native-session fixture/session-id} (deref job 1000 ::timeout)))
      (is (= [[:resume fixture/session-id]] @calls))
      (is (= fixture/session-id (:session_id (first @sent))))
      (is (= [{:role :assistant :content "answer"}] @output))
      (finally (deliver exited true)))))

(deftest unsupported-resume-does-not-start-a-new-session
  (let [sent (atom [])
        execution (driver/driver (fixture/->SessionsStub [] (promise) (promise) sent))]
    (is (thrown? clojure.lang.ExceptionInfo
                 (worker/execute-session! execution fixture/session-id "follow-up"
                                          fixture/session-id identity (constantly false))))
    (is (empty? @sent))))
