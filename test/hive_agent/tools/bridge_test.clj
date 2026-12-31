(ns hive-agent.tools.bridge-test
  "Tests for the tool execution bridge.

   Tests pure functions directly and integration paths via mock executor.
   All tests are nREPL-compatible (clojure.test)."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.definitions :as defs]
            [hive-agent.tools.test-catalog :as stub]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.loop.worked-trees :as worked]
            [hive-agent.test-support.ungated :as ungated]))

;; =============================================================================
;; Test Fixtures
;; =============================================================================

;; The stub source matters: the delegated tier is PROJECTED from the host, and
;; a bare test JVM has no booted server, so without it there is no delegated
;; tool for these tests to exercise. Injecting the port beats depending on
;; whether some concrete registry happens to be populated.
(use-fixtures :each
  (fn [f]
    (bridge/clear-handler-cache!)
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (try (f)
         (finally
           (catalog/uninstall-source!)
           (bridge/clear-handler-cache!)))))

;; =============================================================================
;; Helper: inject fake executor into resolved-handlers cache
;; =============================================================================

(use-fixtures :once ungated/without-grant-gate)

(defn- with-fake-executor
  "Set a fake executor in the bridge's handler cache, run f, then clean up."
  [executor-fn f]
  (let [cache-atom @#'bridge/resolved-handlers]
    (reset! cache-atom {'hive-mcp.agent.executor/execute-tool executor-fn})
    (try (f)
         (finally (reset! cache-atom {})))))

(deftest records-only-successful-worktree-writes
  (let [ling "evidence-bridge-test"
        root (System/getProperty "user.dir")
        call {:command "commit" :directory root :message "done"}]
    (try
      (worked/observe! ling root "git" call {:type "text" :isError true :text "no"})
      (is (empty? (worked/take! ling)) "a refused commit is not evidence")
      (worked/observe! ling root "git" call {:type "text" :text "ok"})
      (is (contains? (worked/take! ling) root))
      (is (empty? (worked/take! ling)) "completion consumes the set")
      (finally (worked/forget! ling)))))

;; =============================================================================
;; Tier awareness
;;
;; execute-tool-call dispatches NATIVE handlers first and only falls through to
;; the delegated hive-mcp executor for everything else. A delegation test named
;; a native tool therefore never reaches the fake — it runs the real handler.
;; That is how this namespace rotted: the tests were written when every tool was
;; delegated, and `bash`/`read_file`/`grep` later became native, so the
;; "exception" test was executing a real `ls` against the repo on every run.
;;
;; These two helpers read the tiers off the bridge itself, so the tests cannot
;; drift out of sync with it again.
;; =============================================================================

(def ^:private native-tool-names
  (set (keys @#'bridge/native-handlers)))

(defn- a-delegated-tool
  "A tool name that is guaranteed to reach the delegated executor."
  []
  (let [n (first (sort (remove native-tool-names (keys (bridge/tool-registry)))))]
    (assert n "bridge has no delegated tools — the tier split has changed")
    n))

;; =============================================================================
;; Argument Parsing Tests
;; =============================================================================

(deftest parse-arguments-test
  (testing "JSON string arguments are parsed to map"
    (let [result (#'bridge/parse-arguments "{\"path\": \"/tmp/test.txt\"}")]
      (is (map? result))
      (is (= "/tmp/test.txt" (:path result)))))

  (testing "Nested JSON is parsed correctly"
    (let [result (#'bridge/parse-arguments "{\"a\": {\"b\": 1}, \"c\": [1,2,3]}")]
      (is (= 1 (get-in result [:a :b])))
      (is (= [1 2 3] (:c result)))))

  (testing "Already-map arguments pass through"
    (let [input {:path "/tmp/test.txt"}
          result (#'bridge/parse-arguments input)]
      (is (= input result))))

  (testing "Nil arguments return empty map"
    (is (= {} (#'bridge/parse-arguments nil))))

  (testing "Malformed JSON returns empty map (graceful degradation)"
    (is (= {} (#'bridge/parse-arguments "not valid json{"))))

  (testing "Empty string returns empty map"
    (is (= {} (#'bridge/parse-arguments ""))))

  (testing "Blank/whitespace string returns empty map"
    (is (= {} (#'bridge/parse-arguments "   ")))))

;; =============================================================================
;; Execute Tool Call Tests (with mock executor)
;; =============================================================================

(deftest execute-tool-call-success-test
  (testing "Successful tool call returns content"
    (with-fake-executor
      (fn [_tool-name _args]
        {:success true :result {:text "file contents here"}})
      (fn []
        (let [result (bridge/execute-tool-call
                       bridge/empty-context
                       {:id "call_1"
                        :function {:name (a-delegated-tool)
                                   :arguments (json/write-str {:path "/tmp/test.txt"})}})]
          (is (= "tool" (:role result)))
          (is (= "call_1" (:tool_call_id result)))
          (is (= "file contents here" (:content result)))))))

  (testing "Failed tool call returns error message"
    (with-fake-executor
      (fn [_tool-name _args]
        {:success false :error "File not found: /tmp/nope.txt"})
      (fn []
        (let [result (bridge/execute-tool-call
                       bridge/empty-context
                       {:id "call_2"
                        :function {:name (a-delegated-tool)
                                   :arguments (json/write-str {:path "/tmp/nope.txt"})}})]
          (is (= "tool" (:role result)))
          (is (= "call_2" (:tool_call_id result)))
          (is (str/starts-with? (:content result) "Error:")))))))

(deftest execute-tool-call-failure-test
  (testing "Failed tool call returns error message"
    (with-fake-executor
      (fn [_tool-name _args]
        {:success false :error "File not found: /tmp/nope.txt"})
      (fn []
        (let [result (bridge/execute-tool-call
                       bridge/empty-context
                       {:id "call_2"
                        :function {:name "read_file"
                                   :arguments (json/write-str {:path "/tmp/nope.txt"})}})]
          (is (= "tool" (:role result)))
          (is (= "call_2" (:tool_call_id result)))
          (is (str/starts-with? (:content result) "Error:")))))))

(deftest execute-tool-call-exception-test
  (testing "Exception in handler returns error content (never crashes)"
    ;; Uses a DELEGATED tool on purpose. Naming a native one here made this
    ;; test shell out for real instead of exercising the error path.
    (with-fake-executor
      (fn [_ _] (throw (Exception. "handler exploded")))
      (fn []
        (let [result (bridge/execute-tool-call
                       bridge/empty-context
                       {:id "call_3"
                        :function {:name (a-delegated-tool)
                                   :arguments (json/write-str {:command "noop"})}})]
          (is (= "tool" (:role result)))
          (is (= "call_3" (:tool_call_id result)))
          (is (str/starts-with? (:content result) "Error:"))
          (is (str/includes? (:content result) "handler exploded")))))))

(deftest extra-params-reach-the-delegated-executor-as-top-level-params
  (testing "a compact schema's command-specific params ride in extra_params and are merged flat"
    (let [seen (atom nil)]
      (with-fake-executor
        (fn [_ args] (reset! seen args) {:success true :result {:text "ok"}})
        (fn []
          (bridge/execute-tool-call
           bridge/empty-context
           {:id "call_x"
            :function {:name (a-delegated-tool)
                       :arguments (json/write-str
                                   {:command "insert-form"
                                    :extra_params {"new-body" "(def x 1)" "scope" "/p"}})}})
          (is (= "insert-form" (:command @seen)))
          (is (= "(def x 1)" (:new-body @seen)) "extra key arrives top-level, keywordized")
          (is (= "/p" (:scope @seen)))
          (is (not (contains? @seen :extra_params)) "the carrier key is consumed")))))
  (testing "a call without extra_params is unchanged"
    (let [seen (atom nil)]
      (with-fake-executor
        (fn [_ args] (reset! seen args) {:success true :result {:text "ok"}})
        (fn []
          (bridge/execute-tool-call
           bridge/empty-context
           {:id "call_y"
            :function {:name (a-delegated-tool)
                       :arguments (json/write-str {:command "noop"})}})
          (is (= "noop" (:command @seen)))
          (is (not (contains? @seen :new-body))))))))

(deftest nested-extra-params-is-refused-and-flattening-runs-before-the-gates
  (testing "nested extra_params stays refused for command, file and url"
    (doseq [[label args]
            [["command" {:command "search" :extra_params {:extra_params {:command "add"}}}]
             ["file" {:command "carto read-file" :file "/tmp/in.clj"
                      :extra_params {:extra_params {:file "/etc/passwd"}}}]
             ["url" {:command "fetch" :url "https://example.com"
                     :extra_params {:extra_params {:url "http://127.0.0.1:7911/mcp"}}}]]]
      (let [called (atom false)]
        (with-fake-executor
          (fn [_ _] (reset! called true) {:success true :result {:text "ok"}})
          (fn []
            (let [result (bridge/execute-tool-call
                          (assoc bridge/empty-context :agent-id "ling-nested")
                          {:id "call_nested"
                           :function {:name (a-delegated-tool)
                                      :arguments (json/write-str args)}})]
              (is (str/includes? (:content result) "Error:")
                  (str label " nested extra_params must be refused"))
              (is (false? @called)
                  (str label " nested call must never reach the executor"))))))))
  (testing "an ambiguous extra_params (the same key in two places) is refused unrun"
    (let [called (atom false)]
      (with-fake-executor
        (fn [_ _] (reset! called true) {:success true :result {:text "ok"}})
        (fn []
          (let [result (bridge/execute-tool-call
                        (assoc bridge/empty-context :agent-id "ling-ambiguous")
                        {:id "call_ambiguous"
                         :function {:name (a-delegated-tool)
                                    :arguments (json/write-str
                                                {:command "search"
                                                 :extra_params {:command "add"}})}})]
            (is (str/includes? (:content result) "Error:")
                "ambiguous extra_params must be refused")
            (is (false? @called)
                "ambiguous call must never reach the executor"))))))
  (testing "one level of extra_params is flattened BEFORE grant and guard judge"
    (let [seen (atom {})
          ctx  (assoc bridge/empty-context
                      :agent-id "ling-flat"
                      :grant-refusal (fn [_ tool command]
                                       (swap! seen assoc :grant [tool command])
                                       nil)
                      :guard-decide (fn [_ m]
                                      (swap! seen assoc :guard (select-keys m [:tool :input]))
                                      nil))
          args {:command "search" :extra_params {"query" "hello" "command" "search"}}]
      (with-fake-executor
        (fn [_ sent] (swap! seen assoc :executor sent) {:success true :result {:text "ok"}})
        (fn []
          (bridge/execute-tool-call
           ctx {:id "call_flat"
                :function {:name (a-delegated-tool)
                           :arguments (json/write-str args)}})))
      (is (= "search" (second (:grant @seen)))
          "the grant gate judges the flattened command, not the shell")
      (is (= {:command "search" :query "hello"} (:input (:guard @seen)))
          "the guard gate sees the flattened argument without extra_params")
      (is (= {:command "search" :query "hello"} (:executor @seen))
          "the executor receives the very arguments the gates judged"))))

;;; =============================================================================
;;; Nested ownership across the REAL bridge seam
;;;
;;; The fix that makes a nested spawn ownable lives in two places: this bridge
;;; binds the run's trusted ToolContext :agent-id as hive-mcp's request caller
;;; while it delegates, and hive-mcp's executor turns that into the spawn's
;;; parent. Until now only the hive-mcp half was proven. These tests drive the
;;; real execute-tool call with a tool-call-shaped input and an INERT resolver,
;;; so what is asserted is the binding itself, not a mock of it.
;;; =============================================================================

(defn- with-recording-executor
  "Install an inert executor that records the caller hive-mcp would see, run
   F, restore. The executor answers success and calls no provider."
  [f]
  (let [seen (atom ::unbound)
        cache-atom @#'bridge/resolved-handlers]
    (reset! cache-atom {'hive-mcp.agent.executor/execute-tool
                        (fn [_tool-name _args]
                          (reset! seen (try ((requiring-resolve
                                             'hive-mcp.context.request/current-caller-id))
                                            (catch Throwable _ ::unavailable)))
                          {:success true :result {:text "ok"}})})
    (try (f seen)
         (finally (reset! cache-atom {})))))

(deftest delegated-call-binds-the-runs-trusted-caller-test
  (testing "the run agent-id is what hive-mcp sees as caller, not the arguments"
    (with-recording-executor
      (fn [seen]
        (let [ctx (bridge/make-context {:agent-id "lead-77" :cwd "/tmp/project"})]
          (bridge/execute-tool-call
           ctx {:id "c1" :function {:name (a-delegated-tool)
                                     :arguments (json/write-str {:agent_id "spoofed"})}})
          (is (= "lead-77" @seen)
              "the runner's own id reaches the handler; a payload agent_id does not")))))

  (testing "a leaked coordinator context is OVERRIDDEN by the run's identity"
    (with-recording-executor
      (fn [seen]
        (let [ctx (bridge/make-context {:agent-id "lead-77" :cwd "/tmp/project"})]
          (bridge/execute-tool-call
           ctx {:id "c2" :function {:name (a-delegated-tool)
                                     :arguments (json/write-str {:command "x"})}})
          (is (= "lead-77" @seen)
              "ambient must not win: that is how a child became a grandchild"))))))

(deftest leaked-ambient-context-is-overridden-test
  (testing "a coordinator context already on the thread loses to the run's own id"
    (let [seen (atom ::unbound)]
      (with-recording-executor
        (fn [s]
          (let [ctx (bridge/make-context {:agent-id "lead-77"})]
            (bridge/execute-tool-call
             ctx {:id "c9" :function {:name (a-delegated-tool)
                                       :arguments (json/write-str {:command "x"})}}))
          (reset! seen @s)))
      (is (= "lead-77" @seen)
          "whatever ambient the thread carried, the run's own id is the caller"))))

(deftest execute-tool-call-no-executor-test
  (testing "a delegated tool whose executor does not resolve answers an error, offline"
    ;; The executor resolution is stubbed through the ctx seam: with the host
    ;; on the test classpath the real one resolves and may reach the network.
    ;; The tool is a DELEGATED one; a native name (read_file) never consults
    ;; the executor and read the real /tmp/x instead.
    (let [result (bridge/execute-tool-call
                   (assoc bridge/empty-context :resolve-executor (constantly nil))
                   {:id "call_4"
                    :function {:name (a-delegated-tool)
                               :arguments (json/write-str {:command "noop"})}})]
      (is (= "tool" (:role result)))
      (is (= "call_4" (:tool_call_id result)))
      (is (str/starts-with? (:content result) "Error: Unknown tool"))
      (is (false? (:executor-resolved? (bridge/bridge-status)))
          "the real executor was never resolved"))))

(deftest execute-tool-call-delegates-name-verbatim-test
  (testing "a non-native tool name reaches the executor unchanged"
    ;; This replaces an alias test. The bridge no longer rewrites tool names:
    ;; anything without a native handler is delegated VERBATIM, and hive-mcp
    ;; owns its own resolution. A name absent from tool-registry is still
    ;; delegated — the registry drives introspection, not dispatch.
    (let [received-name (atom nil)]
      (with-fake-executor
        (fn [tool-name _args]
          (reset! received-name tool-name)
          {:success true :result {:text "memory results"}})
        (fn []
          (bridge/execute-tool-call
            bridge/empty-context
            {:id "call_5"
             :function {:name "memory_query"
                        :arguments (json/write-str {:command "query"})}})
          (is (= "memory_query" @received-name)))))))

(deftest execute-tool-call-args-passed-test
  (testing "Parsed arguments are correctly passed to executor"
    (let [received-args (atom nil)]
      (with-fake-executor
        (fn [_name args]
          (reset! received-args args)
          {:success true :result {:text "ok"}})
        (fn []
          (bridge/execute-tool-call
            bridge/empty-context
            {:id "call_6"
             :function {:name (a-delegated-tool)
                        :arguments (json/write-str {:pattern "defn" :path "/src" :max_results 10})}})
          (is (= {:pattern "defn" :path "/src" :max_results 10}
                 @received-args)))))))

;; =============================================================================
;; Execute Tool Calls (batch/parallel)
;; =============================================================================

(deftest execute-tool-calls-single-test
  (testing "Single call returns vector of one result"
    (with-fake-executor
      (fn [_ _] {:success true :result {:text "ok"}})
      (fn []
        (let [results (bridge/execute-tool-calls
                        bridge/empty-context
                        [{:id "c1"
                          :function {:name (a-delegated-tool)
                                     :arguments "{\"path\":\"/x\"}"}}])]
          (is (vector? results))
          (is (= 1 (count results)))
          (is (= "ok" (:content (first results)))))))))

(deftest execute-tool-calls-multiple-test
  (testing "Multiple calls return vector of results (executed in parallel)"
    (let [call-count (atom 0)
          delegated  (vec (take 2 (sort (remove native-tool-names
                                                (keys (bridge/tool-registry))))))]
      (with-fake-executor
        (fn [name _]
          (swap! call-count inc)
          {:success true :result {:text (str "result-" name)}})
        (fn []
          (let [results (bridge/execute-tool-calls
                          bridge/empty-context
                          [{:id "c1" :function {:name (delegated 0) :arguments "{}"}}
                           {:id "c2" :function {:name (delegated 1) :arguments "{}"}}])]
            (is (= 2 (count results)))
            (is (= 2 @call-count))
            (is (every? #(= "tool" (:role %)) results))))))))

;; --- piggyback delivery ----------------------------------------------------

(def ^:private pb-marker
  "---HIVEMIND---\n[{:a \"peer\" :ctx \"a2actx-1\"}]\n---/HIVEMIND---")

(defn- one-delegated-call []
  (let [name (first (sort (remove native-tool-names (keys (bridge/tool-registry)))))]
    [name [{:id "c1" :function {:name name :arguments "{}"}}]]))

(deftest piggyback-appends-to-the-last-result-test
  (testing "the drained text lands on the LAST result only"
    (let [delegated (vec (take 2 (sort (remove native-tool-names
                                               (keys (bridge/tool-registry))))))]
      (with-fake-executor
        (fn [name _] {:success true :result {:text (str "result-" name)}})
        (fn []
          (let [ctx     (assoc bridge/empty-context
                               :agent-id "ling-1"
                               :project-id "hive-mcp"
                               :drain-fn (fn [_ _] pb-marker))
                results (bridge/execute-tool-calls
                         ctx
                         [{:id "c1" :function {:name (delegated 0) :arguments "{}"}}
                          {:id "c2" :function {:name (delegated 1) :arguments "{}"}}])]
            (is (= 2 (count results)))
            (is (str/includes? (:content (last results)) pb-marker)
                "last result carries the piggyback")
            (is (not (str/includes? (:content (first results)) pb-marker))
                "earlier results do not")))))))

(deftest piggyback-drains-for-the-ctx-agent-test
  (testing "the drain is asked about ctx's agent-id and project-id"
    (let [seen (atom nil)
          [_ calls] (one-delegated-call)]
      (with-fake-executor
        (fn [name _] {:success true :result {:text (str "result-" name)}})
        (fn []
          (bridge/execute-tool-calls
           (assoc bridge/empty-context
                  :agent-id "ling-7"
                  :project-id "proj-9"
                  :drain-fn (fn [a p] (reset! seen [a p]) nil))
           calls)
          (is (= ["ling-7" "proj-9"] @seen)))))))

(deftest no-agent-id-means-no-drain-test
  (testing "a ctx with no agent-id has no reader, so nothing is drained"
    (let [called? (atom false)
          [_ calls] (one-delegated-call)]
      (with-fake-executor
        (fn [name _] {:success true :result {:text (str "result-" name)}})
        (fn []
          (let [results (bridge/execute-tool-calls
                         (assoc bridge/empty-context
                                :drain-fn (fn [_ _] (reset! called? true) pb-marker))
                         calls)]
            (is (false? @called?) "drain not consulted without an agent-id")
            (is (not (str/includes? (:content (last results)) pb-marker)))))))))

(deftest empty-drain-leaves-results-untouched-test
  (testing "nil and blank drains change nothing"
    (let [[_ calls] (one-delegated-call)]
      (with-fake-executor
        (fn [name _] {:success true :result {:text (str "result-" name)}})
        (fn []
          (doseq [drained [nil "" "   "]]
            (let [results (bridge/execute-tool-calls
                           (assoc bridge/empty-context
                                  :agent-id "ling-1"
                                  :drain-fn (fn [_ _] drained))
                           calls)]
              (is (= 1 (count results)))
              (is (= "tool" (:role (first results))))
              (is (string? (:content (first results)))))))))))

(deftest a-throwing-drain-does-not-fail-the-batch-test
  (testing "a drain that throws is suppressed; the tool results still come back"
    (let [[_ calls] (one-delegated-call)]
      (with-fake-executor
        (fn [name _] {:success true :result {:text (str "result-" name)}})
        (fn []
          (let [results (bridge/execute-tool-calls
                         (assoc bridge/empty-context
                                :agent-id "ling-1"
                                :drain-fn (fn [_ _] (throw (ex-info "drain down" {}))))
                         calls)]
            (is (= 1 (count results)))
            (is (= "tool" (:role (first results))))))))))

;; =============================================================================
;; Introspection Tests
;; =============================================================================

(deftest available-tools-test
  (testing "Returns the registry's key set — derived, not a magic number"
    (let [tools (bridge/available-tools)]
      (is (set? tools))
      (is (= (set (keys (bridge/tool-registry))) tools))))

  (testing "every natively-dispatchable tool is reported as available"
    ;; A native handler missing from tool-registry is dispatchable but invisible
    ;; to introspection and absent from the 'Unknown tool' message. clojure_eval
    ;; was exactly that until 2026-08-10.
    (is (empty? (remove (bridge/available-tools) native-tool-names))))

  (testing "the tools the bridge claims include the well-known ones"
    (let [tools (bridge/available-tools)]
      (doseq [t ["read_file" "file_write" "grep" "glob_files" "bash" "memory"]]
        (is (contains? tools t) (str t " should be available"))))))

(deftest bridge-status-test
  (testing "Status includes expected keys"
    (let [status (bridge/bridge-status)]
      (is (set? (:available-tools status)))
      (is (number? (:cached-handlers status)))
      (is (contains? status :executor-resolved?))))

  (testing "Executor shows as not resolved after cache clear"
    (bridge/clear-handler-cache!)
    (is (false? (:executor-resolved? (bridge/bridge-status))))))

;; =============================================================================
;; Tool Definitions Tests
;; =============================================================================

(deftest tool-definitions-test
  (testing "Returns vector of schemas, one per advertised tool"
    (let [schemas (defs/tool-definitions)]
      (is (vector? schemas))
      (is (seq schemas))
      (is (= (count (defs/tool-names)) (count schemas)))))

  (testing "Each schema has correct OpenRouter structure"
    (doseq [schema (defs/tool-definitions)]
      (is (= "function" (:type schema))
          (str "Schema type should be 'function', got: " (:type schema)))
      (is (string? (get-in schema [:function :name]))
          "Function name should be a string")
      (is (string? (get-in schema [:function :description]))
          "Function description should be a string")
      (is (map? (get-in schema [:function :parameters]))
          "Parameters should be a map")
      (is (= "object" (get-in schema [:function :parameters :type]))
          "Parameters type should be 'object'")
      (is (vector? (get-in schema [:function :parameters :required]))
          "Required should be a vector")))

  (testing "Every advertised tool is dispatchable by the bridge"
    ;; The model is offered exactly these names, so any one the bridge cannot
    ;; report as available is a tool the LLM can call into a void.
    (let [schema-names (defs/tool-names)
          bridge-names (bridge/available-tools)]
      (is (empty? (remove bridge-names schema-names))
          (str "advertised but not available: "
               (vec (remove bridge-names schema-names))))))

  (testing "Filtering by tool names works"
    (let [filtered (defs/tool-definitions #{"read_file" "bash"})]
      (is (= 2 (count filtered)))
      (is (= #{"read_file" "bash"}
             (set (map #(get-in % [:function :name]) filtered))))))

  (testing "Filtering with nil returns all"
    (is (= (count (defs/tool-definitions)) (count (defs/tool-definitions nil)))))

  (testing "Filtering with empty set returns none"
    (is (= 0 (count (defs/tool-definitions #{}))))))

(deftest tool-names-test
  (testing "Returns set of strings, one per advertised definition"
    (let [names (defs/tool-names)]
      (is (set? names))
      (is (every? string? names))
      (is (= (count (defs/tool-definitions)) (count names))))))

;; =============================================================================
;; Clear Handler Cache Tests
;; =============================================================================

(deftest clear-handler-cache-test
  (testing "Cache is empty after clear"
    (let [cache-atom @#'bridge/resolved-handlers]
      ;; Put something in cache
      (reset! cache-atom {'some/thing (fn [] :test)})
      (is (= 1 (count @cache-atom)))
      ;; Clear
      (bridge/clear-handler-cache!)
      (is (= 0 (count @cache-atom))))))
