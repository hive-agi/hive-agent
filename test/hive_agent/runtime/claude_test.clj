(ns hive-agent.runtime.claude-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.claude :as claude]
            [hive-agent.runtime.event-stream :as stream]))

(def owned-session "00000000-0000-4000-8000-000000000001")

(deftest provider-error-assistant-is-not-public-output
  (is (nil? (claude/public-update
              owned-session
              {:type "assistant" :session_id owned-session :error "invalid_request"
               :message {:content [{:type "text" :text "private provider diagnostic"}]}}))))

(defrecord StreamStub [calls]
  stream/IEventStream
  (send-message! [_ message] (swap! calls conj message) {:ok nil})
  (close! [_] {:ok nil}))

(deftest prompt-through-stream-port
  (let [calls (atom []) client (->StreamStub calls)]
    (is (= {:ok nil} (claude/prompt! client owned-session "Hello")))
    (is (= [{:type "user" :session_id owned-session :parent_tool_use_id nil
             :message {:role "user" :content "Hello"}}] @calls))
    (doseq [[id task] [["invalid" "Hello"] [owned-session ""] [owned-session (apply str (repeat 65537 "x"))]]]
      (is (= :claude/invalid-prompt (:error (claude/prompt! client id task)))))
    (is (= 1 (count @calls)))))

(deftest projection-enforces-ownership-and-explicit-completion
  (let [event {:type "assistant" :session_id owned-session
               :message {:content [{:type "thinking" :thinking "private"}
                                   {:type "text" :text "answer"}
                                   {:type "tool_use" :input {:private "hidden"}}]}}]
    (is (= {:role :assistant :content "answer"} (claude/public-update owned-session event)))
    (is (nil? (claude/public-update owned-session (assoc event :session_id "foreign"))))
    (is (nil? (claude/public-update owned-session (assoc event :parent_tool_use_id "subagent"))))
    (is (nil? (claude/public-update owned-session {:type "result" :session_id owned-session})))
    (is (= {:terminal true :status "completed"}
           (claude/public-update owned-session {:type "result" :session_id owned-session :is_error false})))
    (is (= {:terminal true :status "failed"}
           (claude/public-update owned-session {:type "result" :session_id owned-session :is_error true
                                                :errors ["private error"]})))))

(deftest native-launch-keeps-subscription-auth-and-restricts-tools
  (let [paths {:binary "/native/claude" :profile "/private/profile" :home "/home/operator"
               :claude-home "/home/operator/.claude" :workspace "/projects/owned"
               :session-id owned-session}
        plan (claude/launch-plan paths)
        argv (:argv plan)]
    (is (every? (set argv) ["--safe-mode" "--restricted" "--strict-mcp-config" "--permission-prompts"]))
    (is (not-any? (set argv) ["--bare" "--dangerously-skip-permissions"]))
    (is (contains? (set (partition 2 1 argv)) ["--tools" "Read"]))
    (is (contains? (set (partition 3 1 argv)) ["--ro-bind" "/projects/owned" "/tmp/hive-workspace"]))
    (is (= ["--session-id" owned-session] (vec (take-last 2 argv))))
    (is (= ["--resume" owned-session] (vec (take-last 2 (:argv (claude/launch-plan (assoc paths :resume? true)))))))
    (is (not-any? #{"ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN" "CLAUDECODE" "LD_PRELOAD"}
                  (:environment-keys plan)))
    (is (thrown? clojure.lang.ExceptionInfo (claude/launch-plan (assoc paths :session-id "--bad"))))))

(deftest selected-model-reaches-scripted-cli-without-changing-read-only-policy
  (let [paths {:binary "/native/claude" :profile "/private/profile" :home "/home/operator"
               :claude-home "/home/operator/.claude" :workspace "/projects/owned"
               :session-id owned-session}
        default-argv (:argv (claude/launch-plan paths))
        selected-argv (:argv (claude/launch-plan (assoc paths :model "sonnet")))
        resume-argv (:argv (claude/launch-plan (assoc paths :model "claude-opus-4-1" :resume? true)))]
    (is (not-any? #{"--model"} default-argv))
    (is (contains? (set (partition 2 1 selected-argv)) ["--model" "sonnet"]))
    (is (contains? (set (partition 2 1 resume-argv)) ["--model" "claude-opus-4-1"]))
    (is (= ["--resume" owned-session] (vec (take-last 2 resume-argv))))
    (doseq [argv [default-argv selected-argv resume-argv]]
      (is (contains? (set (partition 2 1 argv)) ["--tools" "Read"]))
      (is (contains? (set (partition 2 1 argv)) ["--permission-mode" "dontAsk"]))
      (is (contains? (set (partition 3 1 argv)) ["--ro-bind" "/projects/owned" "/tmp/hive-workspace"]))
      (is (every? (set argv) ["--safe-mode" "--restricted" "--strict-mcp-config" "--permission-prompts"]))
      (is (not-any? (set argv) ["--dangerously-skip-permissions" "Write" "Edit" "Bash"])))
    (doseq [model ["gpt-5" "claude-other-4" "sonnet --dangerously-skip-permissions" "claude-opus-"]]
      (is (= :claude/unsupported-model
             (:error (ex-data (try (claude/launch-plan (assoc paths :model model))
                                   (catch clojure.lang.ExceptionInfo e e)))))))))
