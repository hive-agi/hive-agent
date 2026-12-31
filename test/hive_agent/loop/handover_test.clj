;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.handover-test
  "A run its lease ended says how to go on: the run, the work it left in its
   work trees and the exact resume call."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.handover :as handover]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.loop.worked-trees :as worked]
            [hive-contracts.agent.ports :as agentic]))

(def ^:private tree
  {:dir "/w/x" :branch "feat/x" :unpushed ["abc1234 first" "def5678 second"] :dirty ["src/a.clj"]})

(def ^:private run
  {:agent-id "ling-1" :cwd "/w/x" :started? true :resumable? true
   :scope {:run-id "run-9" :kanban-task-id "card-7"} :tree-fn (constantly tree)})

(use-fixtures :each (fn [f] (with-redefs [worked/current (constantly #{"/w/x"})] (f))))

(deftest only-a-run-its-lease-ended-gets-a-handover
  (doseq [k [:time-budget? :max-turns? :timeout]]
    (is (= "run-9" (get-in (handover/attach {k true :result "r"} run) [:handover :run-id])) (str k)))
  (doseq [result [{:result "done"} {:aborted? true} {:error true} {:parked? true}]]
    (is (= result (handover/attach result run))))
  (is (= {:timeout true} (handover/attach {:timeout true} (assoc run :started? false)))))

(deftest the-handover-says-what-is-left-and-how-to-go-on
  (let [result (handover/attach {:time-budget? true :result "REPORT"} run)
        text   (:result result)]
    (is (= [tree] (get-in result [:handover :trees])))
    (is (str/starts-with? text "REPORT\n\n"))
    (doseq [part ["run-9" "feat/x" "/w/x" "2 commits not pushed" "abc1234 first" "1 file not committed" "src/a.clj"
                  "\"resume\":{\"run_id\":\"run-9\"}" "\"kanban_task_id\":\"card-7\"" "\"name\":\"ling-1-r1\""]]
      (is (str/includes? text part) part)))
  (testing "a clean tree says so"
    (is (str/includes? (:result (handover/attach {:max-turns? true}
                                                 (assoc run :tree-fn (constantly (assoc tree :unpushed [] :dirty [])))))
                       "everything is pushed")))
  (testing "a tree that cannot be read costs its line, never the exit"
    (let [text (:result (handover/attach {:max-turns? true :result "r"}
                                         (assoc run :tree-fn (fn [_] (throw (ex-info "no git" {}))))))]
      (is (str/includes? text "run-9"))
      (is (not (str/includes? text "pushed")))))
  (testing "a run that recorded nothing cannot be resumed, and is not offered"
    (is (not (str/includes? (:result (handover/attach {:max-turns? true} (assoc run :resumable? false)))
                            "\"resume\"")))))

(deftest git-tree-reads-unpushed-commits-and-dirty-files
  (let [base (io/file (System/getProperty "java.io.tmpdir") (str "handover-" (random-uuid)))
        dir  (str (io/file base "work"))
        git  (fn [& args]
               (let [{:keys [exit err]} (apply sh/sh "git" "-C" dir "-c" "user.name=t" "-c" "user.email=t@t"
                                               "-c" "commit.gpgsign=false" args)]
                 (assert (zero? exit) err)))
        save (fn [f text] (spit (io/file dir f) text) (git "add" f) (git "commit" "-qm" (str "add " f)))]
    (try
      (.mkdirs (io/file dir))
      (sh/sh "git" "init" "-q" "--bare" (str (io/file base "remote")))
      (git "init" "-q" "-b" "feat/x")
      (git "remote" "add" "origin" (str (io/file base "remote")))
      (save "a" "1")
      (git "push" "-q" "origin" "feat/x")
      (is (= {:branch "feat/x" :unpushed [] :dirty []} (dissoc (handover/git-tree dir) :dir)))
      (save "b" "2")
      (spit (io/file dir "a") "changed")
      (spit (io/file dir "c") "new")
      (let [{:keys [unpushed dirty]} (handover/git-tree dir)]
        (is (= 1 (count unpushed)))
        (is (str/ends-with? (first unpushed) " add b"))
        (is (= #{"a" "c"} (set dirty))))
      (is (nil? (handover/git-tree (str base "-absent"))))
      (finally (run! io/delete-file (reverse (file-seq base)))))))

(deftest an-expired-run-hands-over-in-its-result-and-its-exit-shout
  (let [now*    (atom 0)
        shouts* (atom [])
        ling    (bba/make-bb-agentic-loop
                 {:agent-id (str "ho-" (random-uuid)) :task "t" :chat-points? false :stall-ms 0 :cwd "/w/x"
                  :clock (fn [] @now*) :time-budget-ms 1000 :max-turns 10 :tree-fn (constantly tree)
                  :heavy-wait-fn (constantly nil) :shout-fn (fn [_ e d] (swap! shouts* conj [e d]) nil)
                  :llm-fn (fn [_ state]
                            (swap! now* + 600)
                            (if (:budget/final? state)
                              {:content "REPORT"}
                              {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]}))})]
    (agentic/start! ling {})
    (let [result (agentic/collect-response! ling {:timeout-ms 5000})
          [[_ exit]] (filter (comp #{:truncated} first) @shouts*)]
      (is (= [tree] (get-in result [:handover :trees])))
      (is (= (:ling-run-id result) (get-in result [:handover :run-id])))
      (is (str/includes? (:message exit) "2 commits not pushed")))))

(deftest a-run-cut-from-outside-keeps-its-handover
  (is (= {:run-id "run-9"}
         (:handover (spawn/settle-timeout {:timeout true} {:timeout true :ling-run-id "run-9"
                                                           :handover {:run-id "run-9"}})))))
