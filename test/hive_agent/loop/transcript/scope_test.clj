(ns hive-agent.loop.transcript.scope-test
  "The project scope's journey from the spawn config to the store directory.

   `layout/store-dir` has always partitioned <root>/<project-id>/<agent-id>, and
   `datalevin-store/make-store` has always accepted :project-id. What was missing
   was the CHAIN that carries it: the session-started builder, its forwarder, the
   ensure-store effect and the lazy re-creation path each dropped the key, so
   every ling filed under `layout/default-project-id` and a project-scoped
   transcript query found nothing.

   These pin each link separately, because a single end-to-end assertion cannot
   say WHICH projection lost the key, and that is the failure mode that let this
   defect survive two correct fixes."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.events.builders :as builders]
            [hive-agent.loop.transcript.handlers :as th]
            [hive-agent.loop.transcript.layout :as layout]))

;; =============================================================================
;; Link 1: the event carries it
;; =============================================================================

(deftest session-started-event-carries-the-project-scope
  (testing "the builder keeps :project-id"
    (let [[_ payload] (builders/session-started
                       {:agent-id "ling-1" :model "m" :task "t"
                        :project-id "hive-mcp"})]
      (is (= "hive-mcp" (:project-id payload)))))
  (testing "a spawn with no scope stays global, exactly as before"
    (let [[_ payload] (builders/session-started {:agent-id "ling-1" :task "t"})]
      (is (nil? (:project-id payload))))))

(deftest entry-recorded-event-carries-the-project-scope
  (testing "the entry builder keeps it, for the lazy store path"
    (let [[_ payload] (builders/transcript-entry-recorded
                       {:agent-id "ling-1" :turn 1 :role :assistant
                        :content "x" :project-id "hive-mcp"})]
      (is (= "hive-mcp" (:project-id payload))))))

;; =============================================================================
;; Link 2: the handler forwards it to the effect that builds the store
;; =============================================================================

(deftest session-started-forwards-the-scope-to-ensure-store
  (let [fx (th/handle-session-started
            nil [:transcript/session-started
                 {:agent-id "ling-1" :model "m" :project-id "hive-mcp"}])]
    (is (= "hive-mcp" (get-in fx [:transcript-ensure-store! :project-id])))))

(deftest lazy-store-creation-lands-in-the-same-partition
  (testing "the lazy path forwards :project-id, so where a store lands does not
            depend on which path won the race"
    (let [fx (th/handle-entry-recorded
              nil [:transcript/entry-recorded
                   {:agent-id "no-store-here" :project-id "hive-mcp"
                    :turn 1 :role :assistant :content "x"}])]
      (is (= {:agent-id "no-store-here" :project-id "hive-mcp"}
             (:transcript-ensure-store! fx))
          "ensure-store! must receive the scope, not only the agent-id")))
  (testing "an unscoped entry still re-creates a store, under the default segment"
    (let [fx (th/handle-entry-recorded
              nil [:transcript/entry-recorded
                   {:agent-id "no-store-here" :turn 1 :role :assistant :content "x"}])]
      (is (= {:agent-id "no-store-here" :project-id nil}
             (:transcript-ensure-store! fx))))))

;; =============================================================================
;; Link 3: what the scope actually buys at the end of the chain
;; =============================================================================

(deftest the-partitioned-path-is-what-the-scope-buys
  (testing "layout puts the project ABOVE the agent"
    (is (= "/r/hive-mcp/ling-1"
           (str (layout/store-dir {:root "/r" :project-id "hive-mcp"
                                   :agent-id "ling-1"})))))
  (testing "no scope collapses to the default segment, the pre-fix location"
    (is (= (str "/r/" layout/default-project-id "/ling-1")
           (str (layout/store-dir {:root "/r" :agent-id "ling-1"})))))
  (testing "two lings with the same name in different projects stay apart"
    (is (not= (str (layout/store-dir {:root "/r" :project-id "a" :agent-id "w"}))
              (str (layout/store-dir {:root "/r" :project-id "b" :agent-id "w"}))))))
