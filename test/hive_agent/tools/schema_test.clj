(ns hive-agent.tools.schema-test
  "The tool bridge's value objects, and the invariant that joins this subsystem
   to the LLM wire seam.

   A tool result is not a shape of its own: it is a canonical message with
   `:role \"tool\"` that gets appended straight into the history the wire codec
   later converts. So the sharp test here is not that the bridge returns
   something well-formed in isolation — it is that whatever the bridge returns
   survives `openrouter->anthropic-messages` as a paired tool_result block.

   Both halves of that journey were broken this month (BB-LING-400 on the codec
   side), and nothing tied them together."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.format :as fmt]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.schema :as llm]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.definitions :as defs]
            [hive-agent.tools.schema :as tschema]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]
            [hive-agent.tools.test-catalog :as stub]))

;; The delegated tier is PROJECTED from the host, and a bare test JVM has no
;; booted server — so without an injected source there is no delegated tool
;; for these value objects to be checked against.
(use-fixtures :each stub/with-profile-surface)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- delegated-tool []
  (first (sort (remove (set (keys @#'bridge/native-handlers))
                       (keys (bridge/tool-registry))))))

(defn- with-fake-executor [executor-fn f]
  (let [cache-atom @#'bridge/resolved-handlers]
    (bridge/clear-handler-cache!)
    (reset! cache-atom {'hive-mcp.agent.executor/execute-tool executor-fn})
    (try (f) (finally (bridge/clear-handler-cache!)))))

(defn- call [id args]
  {:id id :function {:name (delegated-tool) :arguments (json/write-str args)}})

;; =============================================================================
;; ToolResult is a canonical message
;; =============================================================================

(deftest tool-result-refines-canonical-message
  (testing "a well-formed tool result satisfies BOTH schemas"
    (let [tr {:role "tool" :tool_call_id "t1" :content "ok"}]
      (is (m/validate tschema/ToolResult tr))
      (is (m/validate llm/CanonicalMessage tr))))

  (testing "the role is pinned — an assistant message is not a tool result"
    (is (not (m/validate tschema/ToolResult
                         {:role "assistant" :tool_call_id "t1" :content "ok"}))))

  (testing "an unpairable result is not a ToolResult"
    (is (not (m/validate tschema/ToolResult {:role "tool" :content "ok"}))
        "missing :tool_call_id — nothing on the wire can answer to it")
    (is (not (m/validate tschema/ToolResult {:role "tool" :tool_call_id "t1"}))
        "missing :content — Anthropic rejects an empty tool_result block")))

(deftest what-the-bridge-returns-is-a-tool-result
  (testing "success path"
    (with-fake-executor
      (fn [_ _] {:success true :result {:text "done"}})
      (fn []
        (let [r (bridge/execute-tool-call bridge/empty-context (call "c1" {}))]
          (is (m/validate tschema/ToolResult r)
              (pr-str (m/explain tschema/ToolResult r)))))))

  (testing "error path still returns a valid tool result"
    (with-fake-executor
      (fn [_ _] {:success false :error "nope"})
      (fn []
        (let [r (bridge/execute-tool-call bridge/empty-context (call "c2" {}))]
          (is (m/validate tschema/ToolResult r))))))

  (testing "a thrown handler still returns a valid tool result"
    (with-fake-executor
      (fn [_ _] (throw (Exception. "boom")))
      (fn []
        (let [r (bridge/execute-tool-call bridge/empty-context (call "c3" {}))]
          (is (m/validate tschema/ToolResult r)))))))

;; =============================================================================
;; The cross-seam invariant
;; =============================================================================

(deftest bridge-output-survives-the-wire-codec
  (testing "an assistant tool_call answered by the bridge converts to a PAIRED
            tool_use/tool_result on the Anthropic wire"
    (with-fake-executor
      (fn [_ _] {:success true :result {:text "done"}})
      (fn []
        (let [tool-call {:id "t1" :type "function"
                         :function {:name (delegated-tool) :arguments "{}"}}
              results   (bridge/execute-tool-calls bridge/empty-context [tool-call])
              history   (into [{:role "user" :content "go"}
                               {:role "assistant" :content "calling"
                                :tool_calls [tool-call]}]
                              results)]
          (is (mi/valid? history)
              "the bridge's output must leave the history tool-pair balanced")
          (let [wire   (:messages (fmt/openrouter->anthropic-messages history))
                blocks (mapcat :content wire)
                uses   (->> blocks (filter #(= "tool_use" (:type %))) (map :id) set)
                res    (->> blocks (filter #(= "tool_result" (:type %)))
                            (map :tool_use_id) set)]
            (is (= #{"t1"} uses))
            (is (= uses res) "tool_use and tool_result must pair on the wire")))))))

(defspec every-bridge-result-keeps-the-history-balanced 40
  (prop/for-all [n       (gen/choose 1 4)
                 success gen/boolean]
    (with-fake-executor
      (fn [_ _] (if success
                  {:success true :result {:text "ok"}}
                  {:success false :error "nope"}))
      (fn []
        (let [calls   (mapv (fn [i] {:id (str "t" i) :type "function"
                                     :function {:name (delegated-tool) :arguments "{}"}})
                            (range n))
              results (bridge/execute-tool-calls bridge/empty-context calls)
              history (into [{:role "user" :content "go"}
                             {:role "assistant" :content "calling" :tool_calls calls}]
                            results)]
          (and (= n (count results))
               (every? #(m/validate tschema/ToolResult %) results)
               (mi/valid? history)))))))

;; =============================================================================
;; What the model is offered
;; =============================================================================

(deftest every-advertised-definition-is-a-tool-definition
  (testing "each schema handed to the model conforms to ToolDefinition"
    (doseq [d (defs/tool-definitions)]
      (is (m/validate tschema/ToolDefinition d)
          (str (get-in d [:function :name]) " -> "
               (pr-str (m/explain tschema/ToolDefinition d)))))))

(deftest registry-entries-conform
  (testing "every tool-registry entry declares a description and a known tier"
    (doseq [[nm entry] (bridge/tool-registry)]
      (is (m/validate tschema/RegistryEntry entry)
          (str nm " -> " (pr-str (m/explain tschema/RegistryEntry entry)))))))

(deftest executor-result-shape
  (testing "both executor replies the bridge knows how to read"
    (is (m/validate tschema/ExecutorResult {:success true :result "x"}))
    (is (m/validate tschema/ExecutorResult {:success false :error "x"}))
    (is (not (m/validate tschema/ExecutorResult {:result "x"}))
        ":success is what selects the branch — it cannot be absent")))

(deftest registry-resolves-tool-schemas
  (doseq [k (keys tschema/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))
