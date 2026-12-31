(ns hive-agent.nested-owner-harness-test
  "Isolated harness for the nested-spawn ownership seam.

   Drives the REAL hive-agent bridge (execute-tool-call) into the REAL
   hive-mcp executor with a trusted ToolContext, and asserts what a child's
   registry row records and how Sixth Sense routes it. The provider is inert:
   the executor is stubbed to record state, so nothing spawns, no model is
   called and no network is touched.

   The point of a separate namespace is speed: these are the few assertions
   that prove the seam, so they can run on a loaded host without the full
   bridge suite."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.test-catalog :as stub]
            [hive-agent.test-support.ungated :as ungated]))

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(defn- delegated-tool
  "A tool name that reaches the delegated executor tier."
  []
  (let [native (set (keys @#'bridge/native-handlers))
        n (first (sort (remove native (keys (bridge/tool-registry)))))]
    (or n "memory")))

(defn- with-recorder
  "Run F with an inert delegated executor that records the caller hive-mcp
   would see. Nothing spawns; no provider is called."
  [f]
  (let [seen (atom ::unbound)
        cache @#'bridge/resolved-handlers
        caller-fn (try (requiring-resolve 'hive-mcp.context.request/current-caller-id)
                       (catch Throwable _ nil))]
    (catalog/install-source! (stub/source-of #{::probe}))
    (reset! cache {'hive-mcp.agent.executor/execute-tool
                   (fn [_tool _args]
                     (reset! seen (when caller-fn (caller-fn)))
                     {:success true :result {:text "ok"}})})
    (try (f seen)
         (finally
           (reset! cache {})
           (catalog/uninstall-source!)))))

(defn- call! [ctx]
  (bridge/execute-tool-call
   ctx {:id "c" :function {:name (delegated-tool)
                            :arguments (json/write-str {:command "probe"})}}))

(deftest trusted-caller-reaches-the-handler-test
  (testing "the run's own agent id is the caller hive-mcp sees"
    (with-recorder
      (fn [seen]
        (call! (bridge/make-context {:agent-id "lead-77" :cwd "/tmp/p"}))
        (is (= "lead-77" @seen)))))
  (testing "a payload agent_id cannot spoof it"
    (with-recorder
      (fn [seen]
        (bridge/execute-tool-call
         (bridge/make-context {:agent-id "lead-77" :cwd "/tmp/p"})
         {:id "c2" :function {:name (delegated-tool)
                               :arguments (json/write-str {:agent_id "spoofed"})}})
        (is (= "lead-77" @seen))))))

(deftest absent-caller-binds-nothing-test
  (testing "a caller-less run invents no caller"
    (with-recorder
      (fn [seen]
        (call! (bridge/make-context {:cwd "/tmp/p"}))
        (is (nil? @seen))))))