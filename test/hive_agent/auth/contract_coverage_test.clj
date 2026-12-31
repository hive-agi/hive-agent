(ns hive-agent.auth.contract-coverage-test
  "Contract-coverage gate for batch hive-agent-01: every public fn of the
   hive-agent.auth namespaces below carries an m/=> contract."
  (:require [hive-schemas.coverage :refer [deftest-contract-coverage]]))

(deftest-contract-coverage auth-batch-01-contract-coverage
  {:paths  (mapv #(str "src/hive_agent/auth/" % ".clj")
                 ["auth_code_listener" "browser" "chatgpt" "choice" "credential_source"
                  "credential_store" "events" "fsm" "kimi" "login" "mcp_tool" "oauth"
                  "pkce" "profile" "profile_fetch" "schema" "scope_policy" "token_exchanger"
                  "well_known"])
   :exempt {}})
