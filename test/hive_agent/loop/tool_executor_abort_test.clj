;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.tool-executor-abort-test
  "an earlier bug report: a killed ling kept executing tool calls
   after its abort. Once the run's abort? flag is set, the tool executor
   refuses every call instead of running it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bb-agentic]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.tools.bridge :as bridge]
            [hive-contracts.agent.ports :as agentic]))

(def ^:private make-tool-executor #'bb-agentic/make-tool-executor)

(deftest refuses-tool-calls-once-the-run-is-aborted
  (let [ran   (atom [])
        abort (atom false)]
    (with-redefs [bridge/execute-tool-calls (fn [_ctx calls]
                                              (swap! ran into (map :id calls))
                                              (mapv (fn [c] {:role "tool" :tool_call_id (:id c)
                                                             :content "ran"})
                                                    calls))]
      (let [exec (make-tool-executor {:cwd "/tmp" :agent-id "t" :eval-target :coordinator
                                      :abort? abort}
                                     nil)]
        (testing "a live run executes its calls"
          (is (= ["ran"] (mapv :content (exec [{:id "a"}]))))
          (is (= ["a"] @ran)))
        (reset! abort true)
        (testing "an aborted run refuses every call, one answer per call id"
          (let [out (exec [{:id "b" :function {:name "file_write"}} {:id "c"}])]
            (is (= ["a"] @ran) "no call ran after the abort")
            (is (= ["b" "c"] (mapv :tool_call_id out)))
            (is (every? #(= "tool" (:role %)) out))
            (is (every? #(str/includes? (:content %) "aborted") out))))))))

(deftest the-loop-and-its-executor-share-one-abort-flag
  (testing "the factory hands the executor the flag abort! sets"
    (let [seen (atom nil)
          real bb-agentic/make-bb-agentic-loop]
      (with-redefs [bb-agentic/make-bb-agentic-loop (fn [cfg] (reset! seen cfg) (real cfg))]
        (let [loop ((bb-agentic/make-bb-loop-factory {:provider (bbp/->echo [])})
                    "abort-share-test" {:cwd "/tmp" :tools [] :max-turns 1})]
          (is (some? (:abort? @seen)) "the factory puts the run's abort flag on the config")
          (when-let [flag (:abort? @seen)]
            (is (false? @flag))
            (agentic/abort! loop)
            (is (true? @flag) "abort! sets the flag the executor reads")))))))
