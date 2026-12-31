(ns hive-agent.runtime.acp-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.acp :as acp]))

(defrecord RpcStub [calls response]
  rpc/IJsonRpc
  (send-request! [_ method params]
    (swap! calls conj [:request method params])
    {:ok (count @calls)})
  (await-response [_ request-id timeout-ms]
    (swap! calls conj [:poll request-id timeout-ms])
    @response)
  (forget-response! [_ request-id]
    (swap! calls conj [:forget request-id]) {:ok nil})
  (notify! [_ method params]
    (swap! calls conj [:notify method params]) {:ok nil})
  (close! [_] (swap! calls conj [:close]) {:ok nil}))

(deftest restore-requires-negotiation-and-prefers-no-replay
  (let [calls (atom []) client (->RpcStub calls (atom {}))]
    (doseq [capabilities [{} {:loadSession false} {:loadSession "true"}
                         {:sessionCapabilities {:resume false}}]]
      (is (= :acp/restore-unsupported
             (:error (acp/restore-session! client {:agentCapabilities capabilities}
                                          "owned" "/workspace")))))
    (is (empty? @calls))
    (acp/restore-session! client {:agentCapabilities {:loadSession true}} "owned" "/workspace")
    (is (= [:request "session/load" {:sessionId "owned" :cwd "/workspace" :mcpServers []}]
           (last @calls)))
    (acp/restore-session! client {:agentCapabilities {:loadSession true :sessionCapabilities {:resume {}}}}
                         "owned" "/workspace")
    (is (= "session/resume" (second (last @calls))))
    (reset! calls [])
    (doseq [[id cwd] [["../foreign" "/workspace"] ["owned" "relative"] [nil "/workspace"]]]
      (is (= :acp/invalid-session
             (:error (acp/restore-session! client {:agentCapabilities {:loadSession true}} id cwd)))))
    (is (empty? @calls))))

(deftest capability-negotiation-mediates-native-execution
  (let [calls (atom []) client (->RpcStub calls (atom {}))]
    (acp/initialize! client)
    (acp/authenticate! client)
    (acp/new-session! client "/workspace")
    (is (= {:fs {:readTextFile true :writeTextFile true}}
           (get-in @calls [0 2 :clientCapabilities])))
    ;; No :terminal. This client implements none, and advertising a capability
    ;; we would then refuse makes a run HANG rather than fail, which is why
    ;; acp/client-capabilities withholds it. When the terminal is actually
    ;; implemented, this expectation and the one in writable-workspace-test
    ;; ("terminal is advertised in neither mode") move together.
    (is (not (contains? (get-in @calls [0 2 :clientCapabilities]) :terminal))
        "a terminal must not be advertised until it is implemented")
    (is (= [:request "authenticate" {:methodId "login"}] (second @calls)))
    (is (= [:request "session/new" {:cwd "/workspace" :mcpServers []}] (last @calls)))))

(deftest poll-and-cancel-never-resubmit
  (let [calls (atom [])
        response (atom {:error :rpc/timeout :request-id 1})
        client (->RpcStub calls response)
        id (:ok (acp/prompt! client "session-owned" "Hello"))]
    (is (= @response (acp/poll client id 0)))
    (is (= @response (acp/poll client id 0)))
    (is (= {:ok nil} (acp/cancel! client "session-owned")))
    (reset! response {:ok {:stopReason "cancelled"}})
    (is (= @response (acp/poll client id 0)))
    (is (= 1 (count (filter #(= :request (first %)) @calls))))
    (is (= [:notify "session/cancel" {:sessionId "session-owned"}]
           (nth @calls 3)))))

(deftest invalid-input-has-no-protocol-effects
  (let [calls (atom []) client (->RpcStub calls (atom {}))]
    (doseq [task ["" nil (apply str (repeat 65537 "x"))]]
      (is (= :acp/invalid-prompt (:error (acp/prompt! client "session" task)))))
    (is (= :acp/invalid-prompt (:error (acp/prompt! client "../session" "x"))))
    (is (= :acp/invalid-workspace (:error (acp/new-session! client "relative"))))
    (is (empty? @calls))))

(deftest only-owned-assistant-text-is-public
  (let [event {:method "session/update"
               :params {:sessionId "owned"
                        :update {:sessionUpdate "agent_message_chunk"
                                 :content {:type "text" :text "Hello"}}}}]
    (is (= {:role :assistant :content "Hello"} (acp/public-update "owned" event)))
    (is (nil? (acp/public-update "other" event)))
    (is (nil? (acp/public-update "owned"
                               (assoc-in event [:params :update :sessionUpdate]
                                         "agent_thought_chunk"))))))

(deftest new-session-and-restore-session-forward-mcp-servers
  (let [calls  (atom [])
        client (->RpcStub calls (atom {}))
        srv    [{:type "http" :name "hive" :url "http://127.0.0.1:1234/mcp"
                 :headers [{:name "Authorization" :value "Bearer tok"}]}]]
    (acp/new-session! client "/workspace" srv)
    (is (= [:request "session/new" {:cwd "/workspace" :mcpServers srv}] (last @calls)))
    (acp/restore-session! client {:agentCapabilities {:sessionCapabilities {:resume {}}}}
                          "owned" {:cwd "/workspace" :mcp-servers srv})
    (is (= [:request "session/resume" {:sessionId "owned" :cwd "/workspace" :mcpServers srv}]
           (last @calls)))))
