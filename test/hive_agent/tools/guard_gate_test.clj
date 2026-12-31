(ns hive-agent.tools.guard-gate-test
  "A ling's tool calls pass the host guard seam before they run."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.guard-gate :as gate]
            [hive-agent.test-support.ungated :as ungated]))

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(defn- recording-decide
  "A decide fn answering `verdict` and recording every raw context it saw."
  [seen verdict]
  (fn [harness raw]
    (swap! seen conj [harness raw])
    (cond-> {:guard/verdict verdict :guard/reason "because" :guard/rule-id :guard/x}
      (= :deny verdict) (assoc :guard/citations ["20260930233616-517924c6"]))))

(defn- bash-call [cmd]
  {:id "call_1" :function {:name "bash" :arguments (str "{\"command\": \"" cmd "\"}")}})

(deftest check-hands-the-ling-identity-to-the-seam
  (let [seen (atom [])
        ctx  (bridge/make-context {:cwd "/repo" :agent-id "ling-7"})
        out  (gate/check (recording-decide seen :deny) ctx "bash" {:command "git checkout main"})]
    (is (= [[:mcp {:tool "bash" :input {:command "git checkout main"}
                   :agent-id "ling-7" :caller-id "ling-7" :cwd "/repo"}]]
           @seen))
    (is (= :deny (:verdict out)))
    (is (str/includes? (:text out) "REFUSED by the hive guard: bash"))
    (is (str/includes? (:text out) "Stated by: 20260930233616-517924c6"))
    (is (str/includes? (:text out) "Rule: :guard/x"))))

(deftest the-ling-id-reaches-the-seam-as-a-transport-identity
  ;; The guard trusts :caller-id (transport-stamped), never :agent-id (a
  ;; model's claim), when it resolves :agent/kind. A rule scoped to lings
  ;; (:rule/agent-kinds #{:ling}, hive-guard ling_hygiene.edn) fires only on
  ;; a trusted id; this seam stands in for that resolution.
  (let [kind-scoped (fn [_harness {:keys [caller-id tool input]}]
                      (if (and caller-id (= "bash" tool)
                               (re-find #"^\s*(cd \S+ && )?cat " (str (:command input))))
                        {:guard/verdict :deny :guard/reason "use fs read" :guard/rule-id :guard/ling-no-shell-file-read}
                        {:guard/verdict :allow}))
        ctx (bridge/make-context {:cwd "/repo" :agent-id "ling-7"})]
    (testing "tool calls"
      (is (= :deny (:verdict (gate/check kind-scoped ctx "bash" {:command "cd /repo && cat src/a.clj"}))))
      (is (nil? (gate/check kind-scoped ctx "bash" {:command "make 2>&1 | tail -5"}))))
    (testing "a context without an agent id carries no caller id"
      (is (nil? (gate/check kind-scoped (bridge/make-context {:cwd "/repo"}) "bash" {:command "cat a"}))))
    (testing "the turn-end gate hands the same identity"
      (let [seen (atom nil)
            gate-fn (gate/turn-end-gate (fn [_ raw] (reset! seen raw) {:guard/verdict :allow}) ctx)]
        (gate-fn {:final-text "done" :tool-calls []})
        (is (= "ling-7" (:caller-id @seen)))))))

(deftest check-is-a-soft-seam
  (let [ctx (bridge/make-context {:cwd "/repo" :agent-id "ling-7"})]
    (testing "no seam judges nothing"
      (is (nil? (gate/check nil ctx "bash" {}))))
    (testing "an allow is no verdict"
      (is (nil? (gate/check (recording-decide (atom []) :allow) ctx "bash" {}))))
    (testing "a seam that throws leaves the call unjudged"
      (is (nil? (gate/check (fn [_ _] (throw (ex-info "boom" {}))) ctx "bash" {}))))))

(deftest a-denied-call-never-runs
  (let [ran  (atom false)
        ctx  (assoc (bridge/make-context {:cwd "/tmp" :agent-id "ling-7"})
                    :guard-decide (fn [_ _]
                                    (reset! ran :judged)
                                    {:guard/verdict :deny :guard/reason "use a worktree"}))
        out  (bridge/execute-tool-call ctx (bash-call "touch /tmp/guard-gate-test-must-not-exist"))]
    (is (= :judged @ran))
    (is (= "call_1" (:tool_call_id out)))
    (is (str/includes? (:content out) "use a worktree"))
    (is (not (.exists (java.io.File. "/tmp/guard-gate-test-must-not-exist"))))))

(deftest a-warned-call-runs-and-carries-the-advisory
  (let [ctx (assoc (bridge/make-context {:cwd "/tmp" :agent-id "ling-7"})
                   :guard-decide (fn [_ _] {:guard/verdict :warn :guard/reason "heads up"}))
        out (bridge/execute-tool-call ctx (bash-call "echo ran-ok"))]
    (is (str/includes? (:content out) "ran-ok"))
    (is (str/includes? (:content out) "GUARD WARNING: heads up"))))
