(ns hive-agent.tools.grant-gate-test
  "A ling's tool calls are judged by its capability grant before they run,
   through the in-process loop (bb-ling -> provider -> bridge), not only
   through the host's dispatch gate.

   Regression: a ling spawned on the :hive-agent backend with grant
   {tools [memory:search hivemind], may_spawn false} was permitted to call
   memory add and bash, because the bridge never consulted the grant.

   The decision is the HOST's own `hive-mcp.agent.grant/call-refusal` over an
   in-memory registry row; only the registry port is replaced."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.grant-gate :as gate]
            [hive-agent.tools.test-catalog :as stub]
            [clojure.data.json :as json]))

(def ling-id "ling-limited")

(def registry
  "One spawned ling holding a limiting grant, as `agent spawn` records it."
  {ling-id {:slave/id     ling-id
            :slave/parent "coordinator"
            :slave/depth  1
            :slave/grant  {"tools" ["memory:search" "hivemind"] "may_spawn" false}}})

(defn- host-refuse
  "The host's grant seam, its registry port replaced by `registry`."
  []
  (gate/host-refusal-fn
   (fn [sym]
     (if (= sym (:get-slave gate/host-syms))
       registry
       (requiring-resolve sym)))))

(defn- install-executor!
  "Record every delegated call that reaches the host executor."
  [ran]
  (reset! @#'bridge/resolved-handlers
          {'hive-mcp.agent.executor/execute-tool
           (fn [tool args]
             (swap! ran conj [tool (:command args)])
             {:success true :result {:text (str "ran " tool " " (:command args))}})}))

(use-fixtures :each
  (fn [f]
    (bridge/clear-handler-cache!)
    (catalog/install-source! (stub/source-of #{"memory" "hivemind"}))
    (try (f)
         (finally
           (catalog/uninstall-source!)
           (bridge/clear-handler-cache!)))))

(defrecord ScriptedProvider [script seen]
  proto/ILLMProvider
  (chat-completion [_ params]
    (swap! seen conj (:messages params))
    (let [[head & tail] @script]
      (reset! script (vec tail))
      (or head {:role "assistant" :content "done"})))
  (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))

(defn- call [id tool args]
  {:id id :type "function"
   :function {:name tool :arguments (json/write-str args)}})

(defn- run-ling
  "Run a bb-ling whose first turn makes four calls, through the real bridge
   bound to `ctx`. Returns {:ran delegated-calls :results {call-id content}
   :touched? bool}."
  [ctx]
  (let [ran    (atom [])
        marker (java.io.File/createTempFile "grant-gate-test" ".marker")
        _      (.delete marker)
        seen   (atom [])
        prov   (->ScriptedProvider
                (atom [{:role "assistant"
                        :tool_calls [(call "c-add" "memory" {:command "add" :content "x"})
                                     (call "c-bash" "bash" {:command (str "touch " marker)})
                                     (call "c-search" "memory" {:command "search" :query "q"})
                                     (call "c-ask" "hivemind" {:command "ask" :question "may I?"})]}
                       {:role "assistant" :content "the answer"}])
                seen)
        _      (install-executor! ran)
        exec   (fn [tcs] (vec (bridge/execute-tool-calls ctx tcs)))
        out    (outcomes/outcome->result-map
                (bb-ling/run-bb-ling {:task "q"
                                      :llm-fn (bbp/provider->llm-fn prov {} exec {:max-retries 0})
                                      :max-turns 5}))
        tool-msgs (filter #(= "tool" (:role %)) (last @seen))]
    (try
      {:out      out
       :ran      (set @ran)
       :results  (into {} (map (juxt :tool_call_id (comp str :content))) tool-msgs)
       :touched? (.exists marker)}
      (finally (.delete marker)))))

(defn- ling-ctx [refuse]
  (assoc bridge/empty-context
         :agent-id ling-id
         :cwd (System/getProperty "java.io.tmpdir")
         :grant-refusal refuse
         :guard-decide (fn [_ _] nil)
         :drain-fn (fn [_ _] nil)))

(deftest a-limiting-grant-is-enforced-in-the-ling-loop
  (let [{:keys [out ran results touched?]} (run-ling (ling-ctx (host-refuse)))]
    (is (= "the answer" (:result out)) "the loop survives refused calls")
    (testing "memory add is refused before the executor, with the dispatch gate's text"
      (is (not (contains? ran ["memory" "add"])))
      (is (str/includes? (results "c-add") "REFUSED by grant - memory:add"))
      (is (str/includes? (results "c-add") "Missing capability"))
      (is (str/includes? (results "c-add") "hivemind ask")))
    (testing "bash is refused and never runs"
      (is (not touched?))
      (is (str/includes? (results "c-bash") "REFUSED by grant - bash")))
    (testing "memory search, which the grant holds, runs"
      (is (contains? ran ["memory" "search"]))
      (is (= "ran memory search" (results "c-search"))))
    (testing "the ask path stays open"
      (is (contains? ran ["hivemind" "ask"])))))

(deftest identity-is-the-loop-bound-agent-id-never-an-argument
  (testing "a model-written agent_id naming an unrestricted session changes nothing"
    (let [ctx (ling-ctx (host-refuse))
          out (bridge/execute-tool-call
               ctx (call "c1" "memory" {:command "add" :agent_id "coordinator"}))]
      (is (str/includes? (:content out) "REFUSED by grant - memory:add"))))
  (testing "a session with no recorded grant is unrestricted"
    (let [ran (atom [])
          _   (install-executor! ran)
          ctx (assoc (ling-ctx (host-refuse)) :agent-id "coordinator-x")
          out (bridge/execute-tool-call ctx (call "c1" "memory" {:command "add"}))]
      (is (= "ran memory add" (:content out))))))

(deftest a-gate-that-throws-fails-closed
  (let [ctx (ling-ctx (fn [_ _ _] (throw (ex-info "registry down" {}))))
        out (bridge/execute-tool-call ctx (call "c1" "memory" {:command "search"}))]
    (is (str/includes? (:content out) "REFUSED by grant"))
    (is (str/includes? (:content out) "fails closed"))))

(deftest a-ling-without-a-registry-row-is-refused
  (let [ran   (atom [])
        _     (install-executor! ran)
        ctx   (assoc (ling-ctx (host-refuse)) :agent-id "ling-without-a-row")
        ask   (fn [ctx tool args] (:content (bridge/execute-tool-call ctx (call "c1" tool args))))]
    (is (str/includes? (ask ctx "bash" {:command "true"}) "REFUSED by grant - bash"))
    (is (str/includes? (ask ctx "memory" {:command "add"}) "REFUSED by grant - memory:add"))
    (is (= [] @ran))
    (testing "it can still ask, and a coordinator needs no row"
      (is (= "ran hivemind ask" (ask ctx "hivemind" {:command "ask"})))
      (is (= "ran memory add" (ask (assoc ctx :agent-id "coordinator:s1") "memory" {:command "add"}))))
    (testing "a host whose check takes no word on lings is asked the way it knows"
      (let [old-host (gate/host-refusal-fn
                      {(:call-refusal gate/host-syms) (fn [_dom _get-slave id tool _command] (str id " " tool))
                       (:domain gate/host-syms)       (constantly {})
                       (:get-slave gate/host-syms)    registry})]
        (is (= "ling-x bash" (old-host "ling-x" "bash" nil)))))))

(deftest off-host-nothing-is-judged
  (is (nil? (gate/host-refusal-fn (constantly nil))))
  (is (nil? (gate/check nil (ling-ctx nil) "bash" nil))))

(deftest mutant-gate-skipped-lets-the-forbidden-calls-through
  ;; The bridge with the grant gate removed (no refusal fn): this is the
  ;; behaviour the regression showed live. The assertions of the enforcing
  ;; test above must all fail against it, which is what makes them a test.
  (let [{:keys [ran results touched?]} (run-ling (ling-ctx nil))]
    (is (contains? ran ["memory" "add"]) "mutant: memory add reached the executor")
    (is touched? "mutant: bash ran")
    (is (not (str/includes? (results "c-add") "REFUSED")))))

(deftest role-policy-refuses-bash-and-allows-read-file
  (let [marker (java.io.File/createTempFile "role-gate" ".txt")
        _ (spit marker "readable")
        ctx (assoc (bridge/make-context
                    {:agent-id ling-id :cwd (System/getProperty "java.io.tmpdir")
                     :allowed-tools ["read_file" "carto"]})
                   :grant-refusal nil :guard-decide (fn [_ _] nil))]
    (try
      (let [bash (bridge/execute-tool-call
                  ctx (call "bash-1" "bash" {:command (str "touch " marker)}))
            read (bridge/execute-tool-call
                  ctx (call "read-1" "read_file" {:path (str marker)}))]
        (is (str/includes? (:content bash) "REFUSED by role tool policy"))
        (is (str/includes? (:content read) "readable")))
      (finally (.delete marker)))))

(deftest role-exclusion-wins-and-no-role-remains-unrestricted
  (let [ran (atom [])
        _ (install-executor! ran)
        base (assoc (bridge/make-context {:agent-id ling-id})
                    :grant-refusal nil :guard-decide (fn [_ _] nil))
        denied (assoc base :allowed-tools ["memory"] :disallowed-tools ["memory"])]
    (is (str/includes? (:content (bridge/execute-tool-call
                                  denied (call "no" "memory" {:command "add"})))
                       "REFUSED by role tool policy"))
    (is (empty? @ran))
    (is (= "ran memory add"
           (:content (bridge/execute-tool-call
                      base (call "yes" "memory" {:command "add"})))))))
