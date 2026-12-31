(ns hive-agent.loop.tool-result-history-test
  "Every message a bb-ling sends is canonical, even when a tool in a parallel
   batch times out or throws an Error.

   Regression for lings dying on \"Message N declares role nil\": the bridge
   ran a multi-call batch through bounded-pmap, whose fallback for a timed-out
   or Throwable-failing item is nil, and the piggyback append then turned that
   nil into a role-less {:content ...} in the ling's history."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.llm.format :as fmt]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.test-catalog :as stub]
            [hive-agent.test-support.ungated :as ungated]))

(use-fixtures :each
  (fn [f]
    (bridge/clear-handler-cache!)
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (try (f)
         (finally
           (catalog/uninstall-source!)
           (bridge/clear-handler-cache!)))))

(use-fixtures :once ungated/without-grant-gate)

(defn- install-executor!
  "Put `executor-fn` where the bridge resolves the delegated tier."
  [executor-fn]
  (reset! @#'bridge/resolved-handlers
          {'hive-mcp.agent.executor/execute-tool executor-fn}))

(defn- delegated-tools []
  (let [native (set (keys @#'bridge/native-handlers))]
    (vec (take 2 (sort (remove native (keys (bridge/tool-registry))))))))

;; A recording LLM port that converts every request exactly as the Anthropic
;; codec does, so a non-canonical history fails here the way it fails live.
(defrecord RecordingProvider [script calls]
  proto/ILLMProvider
  (chat-completion [_ params]
    (swap! calls conj (:messages params))
    (fmt/openrouter->anthropic-messages (:messages params))
    (let [[head & tail] @script]
      (reset! script (vec tail))
      (or head {:role "assistant" :content "done"})))
  (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))

(defn- run-with-batch
  "Run a bb-ling whose first turn calls both delegated tools in one batch,
   through the real bridge executor bound to `ctx`."
  [ctx]
  (let [[t1 t2] (delegated-tools)
        calls   (atom [])
        prov    (->RecordingProvider
                 (atom [{:role "assistant"
                         :tool_calls [{:id "c1" :type "function"
                                       :function {:name t1 :arguments "{}"}}
                                      {:id "c2" :type "function"
                                       :function {:name t2 :arguments "{}"}}]}
                        {:role "assistant" :content "the answer"}])
                 calls)
        exec    (fn [tcs] (vec (bridge/execute-tool-calls ctx tcs)))
        llm-fn  (bbp/provider->llm-fn prov {} exec {:max-retries 0})
        out     (outcomes/outcome->result-map
                 (bb-ling/run-bb-ling {:task "q" :llm-fn llm-fn :max-turns 5}))]
    {:out out :calls @calls :t1 t1 :t2 t2}))

(defn- assert-canonical! [calls]
  (doseq [[i msgs] (map-indexed vector calls)
          [j m]    (map-indexed vector msgs)]
    (is (msg/known-role? (msg/role m))
        (str "call " i " message " j " is not canonical: " (pr-str m)))))

(deftest an-erroring-tool-in-a-batch-leaves-history-canonical
  (testing "a delegated tool that throws an Error (not an Exception)"
    (let [[_ t2] (delegated-tools)]
      (install-executor!
       (fn [name _]
         (if (= name t2)
           (throw (AssertionError. "tool blew up"))
           {:success true :result {:text (str "result-" name)}})))
      (let [{:keys [out calls]} (run-with-batch
                                 (assoc bridge/empty-context
                                        :agent-id "ling-1"
                                        :drain-fn (fn [_ _] "\n---HIVEMIND--- peer ---/HIVEMIND---")))]
        (assert-canonical! calls)
        (is (= "the answer" (:result out)) "the loop survives the failed tool")
        (let [results (filter #(= "tool" (msg/role %)) (last calls))]
          (is (= #{"c1" "c2"} (set (map msg/tool-call-id results)))
              "each tool_call is answered by its own tool result")
          (is (some #(re-find #"tool blew up" (str (msg/content %))) results)
              "the failure is reported to the model"))))))

(deftest a-timed-out-tool-in-a-batch-leaves-history-canonical
  (testing "a delegated tool that outlives the batch timeout"
    (let [[_ t2] (delegated-tools)]
      (install-executor!
       (fn [name _]
         (when (= name t2) (Thread/sleep 2000))
         {:success true :result {:text (str "result-" name)}}))
      (let [{:keys [out calls]} (run-with-batch
                                 (assoc bridge/empty-context
                                        :agent-id "ling-1"
                                        :tool-timeout-ms 100
                                        :drain-fn (fn [_ _] nil)))]
        (assert-canonical! calls)
        (is (= "the answer" (:result out)))
        (let [results (filter #(= "tool" (msg/role %)) (last calls))]
          (is (= #{"c1" "c2"} (set (map msg/tool-call-id results))))
          (is (some #(re-find #"(?i)timed out" (str (msg/content %))) results)))))))

(deftest the-formatter-names-where-a-bad-message-came-from
  (testing "a role-less message after an assistant tool turn is pointed at"
    (let [e (try (fmt/openrouter->anthropic-messages
                  [{:role "user" :content "q"}
                   {:role "assistant" :tool_calls [{:id "c1" :type "function"
                                                    :function {:name "x" :arguments "{}"}}]}
                   {:content "orphan"}])
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= :messages/unroutable-role (:reason (ex-data e))))
      (is (= :origin/tool-batch (:origin (ex-data e))))
      (is (re-find #"tool" (ex-message e)))))
  (testing "a nil entry is named as such"
    (let [e (try (fmt/openrouter->anthropic-messages [{:role "user" :content "q"} nil])
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :origin/nil-entry (:origin (ex-data e)))))))

(deftest canonical-history-repairs-or-drops-role-less-entries
  (let [{:keys [history repairs]}
        (bbp/canonical-history
         [{:role "user" :content "q"}
          {:role "assistant" :tool_calls [{:id "c1" :type "function"
                                           :function {:name "x" :arguments "{}"}}]}
          {:tool_call_id "c1" :content "result"}
          {:content "---HIVEMIND--- peer ---/HIVEMIND---"}
          {:content ""}
          nil])]
    (is (every? #(msg/known-role? (msg/role %)) history))
    (is (= ["user" "assistant" "tool" "user"] (mapv msg/role history)))
    (is (= [[:repaired-as "tool"] [:repaired-as "user"] [:dropped] [:dropped]]
           (mapv :action repairs)))
    (is (= [2 3 4 5] (mapv :index repairs)))))

(deftest a-role-less-tool-executor-result-does-not-kill-the-loop
  (testing "an executor that hands back a role-less entry: repaired, loop completes"
    (let [calls  (atom [])
          prov   (->RecordingProvider
                  (atom [{:role "assistant"
                          :tool_calls [{:id "c1" :type "function"
                                        :function {:name "x" :arguments "{}"}}]}
                         {:role "assistant" :content "the answer"}])
                  calls)
          exec   (fn [_] [{:tool_call_id "c1" :content "ok"} {:content "injected"}])
          llm-fn (bbp/provider->llm-fn prov {} exec {:max-retries 0})
          out    (outcomes/outcome->result-map
                  (bb-ling/run-bb-ling {:task "q" :llm-fn llm-fn :max-turns 5}))]
      (assert-canonical! @calls)
      (is (= "the answer" (:result out))))))
