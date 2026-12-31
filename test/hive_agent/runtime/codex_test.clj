(ns hive-agent.runtime.codex-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.acp-test :as fixtures]
            [hive-agent.runtime.codex :as codex]))

(deftest native-subscription-protocol-and-readonly-defaults
  (let [calls (atom [])
        client (fixtures/->RpcStub calls (atom {}))]
    (codex/initialize! client)
    (codex/initialized! client)
    (codex/account! client)
    (codex/new-thread! client "/workspace")
    (codex/prompt! client "owned-thread" "Hello")
    (is (= ["initialize" "initialized" "account/read" "thread/start" "turn/start"]
           (mapv second @calls)))
    (is (= {:refreshToken false} (get-in @calls [2 2])))
    (is (= "never" (get-in @calls [3 2 :approvalPolicy])))
    (is (= "read-only" (get-in @calls [3 2 :sandbox])))
    (is (= {:type "readOnly" :networkAccess false}
           (get-in @calls [4 2 :sandboxPolicy])))
    (is (= "owned-thread" (get-in @calls [4 2 :threadId])))))

(deftest account-mode-is-explicit
  (is (codex/subscription-account? {:ok {:account {:type "chatgpt"}}}))
  (is (not (codex/subscription-account? {:ok {:account {:type "apiKey"}}})))
  (is (not (codex/subscription-account? {:ok {:account nil}}))))

(deftest only-owned-turn-completion-is-terminal
  (let [started {:method "turn/started"
                 :params {:threadId "t" :turn {:id "u" :status "inProgress"}}}
        complete {:method "turn/completed"
                  :params {:threadId "t" :turn {:id "u" :status "completed"}}}
        text {:method "item/agentMessage/delta"
              :params {:threadId "t" :turnId "u" :delta "Hello"}}]
    (is (nil? (codex/public-update "t" "u" started)))
    (is (= {:terminal true :status "completed"} (codex/public-update "t" "u" complete)))
    (is (nil? (codex/public-update "other" "u" complete)))
    (is (nil? (codex/public-update "t" "other" complete)))
    (is (= {:role :assistant :content "Hello"} (codex/public-update "t" "u" text)))
    (is (nil? (codex/public-update "t" "other" text)))
    (is (nil? (codex/public-update "t" "u" (assoc text :method "item/reasoning/textDelta"))))))

(deftest bad-identities-and-oversized-tasks-never-dispatch
  (let [calls (atom []) client (fixtures/->RpcStub calls (atom {}))]
    (is (= :codex/invalid-prompt (:error (codex/prompt! client "../other" "Hello"))))
    (is (= :codex/invalid-prompt
           (:error (codex/prompt! client "owned" (apply str (repeat 65537 "x"))))))
    (is (= :codex/invalid-turn (:error (codex/interrupt! client "owned" nil))))
    (is (empty? @calls))))
