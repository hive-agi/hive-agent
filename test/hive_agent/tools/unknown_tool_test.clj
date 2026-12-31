(ns hive-agent.tools.unknown-tool-test
  "A delegated call the host refuses as an unknown tool names the subdomain
   route that still reaches it (an earlier bug report: after
   a hive.carto reload a ling got a bare \"Unknown tool: carto\" and blocked,
   while `code` with command=\"carto <verb>\" kept working)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.unknown-tool :as unknown-tool]))

(def ^:private contributions
  {"code"     {"carto" {:description "Cartography"} "cider" {:description "REPL"}}
   "analysis" {"lint" {:description "kondo"}}})

(deftest an-unknown-subdomain-names-its-root
  (let [msg (unknown-tool/routed-unknown-tool "carto" "Unknown tool: carto" contributions)]
    (is (str/starts-with? msg "Unknown tool: carto"))
    (is (str/includes? msg "call code with command=\"carto <verb>\""))
    (is (str/includes? msg "command=\"carto help\""))))

(deftest keyword-command-keys-are-matched-too
  (is (str/includes? (unknown-tool/routed-unknown-tool
                      "carto" "Unknown tool: carto" {"code" {:carto {}}})
                     "command=\"carto <verb>\"")))

(deftest everything-else-is-left-alone
  (testing "a name no root routes keeps the bare refusal"
    (is (= "Unknown tool: nope"
           (unknown-tool/routed-unknown-tool "nope" "Unknown tool: nope" contributions))))
  (testing "an error that is not the unknown-tool refusal is never decorated"
    (is (= "boom" (unknown-tool/routed-unknown-tool "carto" "boom" contributions))))
  (testing "no contributions at all"
    (is (= "Unknown tool: carto"
           (unknown-tool/routed-unknown-tool "carto" "Unknown tool: carto" nil)))))

(deftest the-bridge-answers-the-route-for-a-refused-delegated-call
  (with-redefs [unknown-tool/host-contributions (constantly contributions)]
    (let [executor (fn [tool-name _args]
                     {:success false :error (str "Unknown tool: " tool-name)})
          result   (#'bridge/dispatch-tool-call
                    (assoc bridge/empty-context :resolve-executor (constantly executor))
                    "call_1" "carto" {:command "read-form"})]
      (is (= "call_1" (:tool_call_id result)))
      (is (str/starts-with? (:content result) "Error: Unknown tool: carto"))
      (is (str/includes? (:content result) "call code with command=\"carto <verb>\"")))))
