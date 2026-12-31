(ns hive-agent.loop.chat-point-summary-test
  "Run summaries: what a reader needs to pick a run to resume."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.chat-point :as cp]))

(defn- u [s] {:role "user" :content s})
(defn- a [s] {:role "assistant" :content s})
(defn- a-tool [id] {:role "assistant" :tool_calls [{:id id :type "function"
                                                     :function {:name "x" :arguments "{}"}}]})

(deftest run-summary-flattens-a-run
  (is (= {:run-id "r9" :agent-id "lz-c" :project-id "hive-mcp" :model "m"
          :created 5 :parent-point {:run-id "r1" :seq 3 :turn 2}}
         (cp/run-summary {:run/id "r9" :run/task "t"
                          :run/parent {:run-id "r1" :seq 3 :turn 2}
                          :run/meta {:agent-id "lz-c" :project-id "hive-mcp" :model "m" :created 5}})))
  (is (= {:run-id "r0" :agent-id nil :project-id nil :model nil :created nil :parent-point nil}
         (cp/run-summary {:run/id "r0"}))))

(deftest ended-message-is-a-final-assistant-text
  (is (true? (cp/ended-message? (a "done"))))
  (is (true? (cp/ended-message? {:role :assistant :content "done" :tool_calls []})))
  (is (false? (cp/ended-message? (a-tool "c1"))))
  (is (false? (cp/ended-message? {:role "tool" :content "ok"})))
  (is (false? (cp/ended-message? (u "go"))))
  (is (false? (cp/ended-message? nil))))

(deftest run-summaries-are-newest-first
  (let [s (cp/memory-store)]
    (cp/put-run! s {:run/id "old" :run/meta {:agent-id "lz-a" :created 1}})
    (cp/put-run! s {:run/id "new" :run/meta {:agent-id "lz-a" :created 9}})
    (cp/put-run! s {:run/id "bare"})
    (is (= ["new" "old" "bare"] (map :run-id (cp/run-summaries s))))))

(deftest tip-summary-follows-the-lineage
  (let [s (cp/memory-store)]
    (cp/put-run! s {:run/id "root"})
    (cp/append-messages! s "root" (cp/stamp 0 1 [(u "task") (a "done")]))
    (cp/put-run! s {:run/id "kid" :run/parent {:run-id "root" :seq 1 :turn 1}})
    (cp/put-run! s {:run/id "crashed"})
    (cp/append-messages! s "crashed" (cp/stamp 0 3 [(u "task") (a-tool "c1")]))
    (is (= {:seq 1 :turn 1 :ended? true} (cp/tip-summary s "root")))
    (testing "a child with no messages of its own sits at its parent's point"
      (is (= {:seq 1 :turn 1 :ended? true} (cp/tip-summary s "kid"))))
    (testing "a run that died mid tool call has not ended"
      (is (= {:seq 1 :turn 3 :ended? false} (cp/tip-summary s "crashed"))))
    (testing "an unknown run has no tip"
      (is (nil? (cp/tip-summary s "nope"))))))
