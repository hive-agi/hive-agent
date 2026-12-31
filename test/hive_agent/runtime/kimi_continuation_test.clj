(ns hive-agent.runtime.kimi-continuation-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.run-tools.dispatch :as rt-dispatch]
            [hive-agent.run-tools.scope :as rt-scope]
            [hive-agent.runtime.rpc-driver-test :as fixture]
            [hive-agent.runtime.kimi-driver :as kimi]
            [hive-agent.runtime.worker :as worker]))

(deftest continuation-restores-before-prompt-and-omits-replayed-history
  (doseq [[capabilities restore-method]
          [[{:loadSession true} "session/load"]
           [{:loadSession true :sessionCapabilities {:resume {}}} "session/resume"]]]
    (let [{:keys [calls factory closed exited]}
          (fixture/fixture
            (fn [method params callbacks]
              (cond
                (= method "initialize") [{:ok {:agentCapabilities capabilities}}]
                (= method restore-method)
                (do ((:on-notification callbacks)
                     {:method "session/update"
                      :params {:sessionId "owned"
                               :update {:sessionUpdate "agent_message_chunk"
                                        :content {:type "text" :text "old replay"}}}})
                    [{:ok {}}])
                :else (fixture/kimi-script method params callbacks))))
          output (atom [])]
      (deliver exited true)
      (is (= {:state :succeeded :native-session "owned"}
             (worker/execute-session! (kimi/driver factory) "new-run" "follow-up" "owned"
                                      #(swap! output conj %) (constantly false))))
      (is (= [{:role :assistant :content "answer"}] @output))
      (is (= ["initialize" "authenticate" restore-method "session/prompt"]
             (mapv second (filter #(= :send (first %)) @calls))))
      (is (= {:sessionId "owned" :cwd "/tmp/hive-workspace" :mcpServers []}
             (nth (first (filter #(= restore-method (second %)) @calls)) 2)))
      (is (true? (deref closed 1000 false))))))

(deftest unsupported-restoration-never-starts-a-replacement-session
  (let [{:keys [calls factory exited]} (fixture/fixture fixture/kimi-script)]
    (deliver exited true)
    (is (= :failed (:state (worker/execute-session! (kimi/driver factory)
                           "new-run" "follow-up" "owned" identity (constantly false)))))
    (is (= ["initialize" "authenticate"]
           (mapv second (filter #(= :send (first %)) @calls))))))

(deftest initial-turn-returns-session-coordinate
  (let [{:keys [factory exited]} (fixture/fixture fixture/kimi-script)]
    (deliver exited true)
    (is (= {:state :succeeded :native-session "owned"}
           (worker/execute-session! (kimi/driver factory) "new-run" "hello" nil
                                    identity (constantly false))))))

(deftest kimi-run-tools-bridge-attaches-and-stops
  (let [run-tools {:scope     (rt-scope/scope :hive-tools/read-only)
                   :dispatch  (reify rt-dispatch/IToolDispatch
                                (dispatch-call [_ _ _] {:text "ok" :error? false}))
                   :surface   (reify rt-dispatch/IToolSurface
                                (tool-schemas [_] []))
                   :guard-ctx {:workspace "/tmp" :sandbox-root kimi/sandbox-workspace}}
        script    (fn [method params callbacks]
                    (if (= method "initialize")
                      [{:ok {:agentCapabilities {:loadSession true
                                                 :sessionCapabilities {:resume {}}
                                                 :mcpCapabilities {:http true}}}}]
                      (fixture/kimi-script method params callbacks)))]
    (testing "session/new receives the http McpServer and closes it on completion"
      (let [{:keys [calls factory exited]} (fixture/fixture script)]
        (deliver exited true)
        (is (= {:state :succeeded :native-session "owned"}
               (worker/execute-session! (kimi/driver factory :read-only nil run-tools)
                                        "kimi-rt-1" "hello" nil identity (constantly false))))
        (let [new-params (nth (first (filter #(= "session/new" (second %)) @calls)) 2)
              srv        (first (:mcpServers new-params))]
          (is (= "http" (:type srv)))
          (is (= "hive" (:name srv)))
          (is (thrown? java.net.ConnectException
                       (.send (java.net.http.HttpClient/newHttpClient)
                              (.. (java.net.http.HttpRequest/newBuilder (java.net.URI/create (:url srv)))
                                  GET build)
                              (java.net.http.HttpResponse$BodyHandlers/ofString)))))))
    (testing "session/resume also receives the http McpServer"
      (let [{:keys [calls factory exited]} (fixture/fixture script)]
        (deliver exited true)
        (is (= {:state :succeeded :native-session "owned"}
               (worker/execute-session! (kimi/driver factory :read-only nil run-tools)
                                        "kimi-rt-2" "follow-up" "owned" identity (constantly false))))
        (let [res-params (nth (first (filter #(= "session/resume" (second %)) @calls)) 2)
              srv        (first (:mcpServers res-params))]
          (is (= "http" (:type srv)))
          (is (= "hive" (:name srv))))))))
