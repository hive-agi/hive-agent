;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.shout-scope-trifecta-test
  "Trifecta (golden + property + mutation) for the bb loop's shout scope,
   `bb-agentic/shout-scope`: the routing keys every shout of a run carries.

   The bb loop's terminal shout and the headless adapter's share a run id,
   and sixth-sense keeps one of the two. Before the scope read
   exit-signal/routing-keys it carried only :parent-id :project-id :run-id,
   so when the loop's shout was the one kept the sense could not name the
   task. The contract pinned here: the scope is exactly the routing-keys of
   the spawn config that carry a value (one list, exit-signal's), and a run
   driven by a stub llm-fn stamps it on every shout, the :blocked
   repeat-break prelude and the terminal shout included."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-contracts.agent.ports :as agentic]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.repeat-break :as rb]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-config
  "A spawn config: every routing key present, nil or absent, plus keys that
   must never reach a shout."
  (gen/fmap (fn [m] (into {} (remove (comp #{::absent} val)) m))
            (gen/hash-map :run-id         (gen/elements [::absent nil "run-1"])
                          :parent-id      (gen/elements [::absent nil "coordinator:1"])
                          :project-id     (gen/elements [::absent nil "hive-agent"])
                          :task-id        (gen/elements [::absent nil "task-1"])
                          :kanban-task-id (gen/elements [::absent nil "card-1"])
                          :task           (gen/elements [::absent "the brief"])
                          :model          (gen/elements [::absent "m"])
                          :api-key        (gen/elements [::absent "secret"]))))

;; =============================================================================
;; Trifecta: bb-agentic/shout-scope
;; =============================================================================

(defn- scope-exact?
  "The scope is the config's routing-keys that carry a value: nothing else,
   nothing dropped."
  [[cfg scope]]
  (= scope (into {} (filter (fn [[k v]] (and (some? v) (some #{k} xs/routing-keys))))
                 cfg)))

(defn- scope-shaped?
  "A scope holds routing-keys only, each with a value."
  [scope]
  (and (map? scope)
       (every? (set xs/routing-keys) (keys scope))
       (every? some? (vals scope))))

(def ^:private pre-fix-scope
  "The scope as it was: three keys of its own, no task ids."
  (fn [cfg] (into {} (remove (comp nil? val)) (select-keys cfg [:parent-id :project-id :run-id]))))

(defn- dropping [k] (fn [cfg] (dissoc (xs/routing-scope cfg) k)))

(def ^:private keeps-nils
  "Mutant: nil values ride along, so a shout claims a task it does not have."
  (fn [cfg] (select-keys cfg xs/routing-keys)))

(def ^:private whole-config
  "Mutant: the config itself, task text and secrets included."
  (fn [cfg] (into {} (remove (comp nil? val)) cfg)))

(def ^:private full-config
  {:run-id "run-1" :parent-id "coordinator:1" :project-id "hive-agent"
   :task-id "task-1" :kanban-task-id "card-1"
   :task "the brief" :model "m" :api-key "secret"})

(deftrifecta bb-shout-scope
  hive-agent.loop.bb-agentic/shout-scope
  {:golden-path "test/golden/loop/bb-shout-scope.edn"
   :cases       {:full-spawn        full-config
                 :kanban-only       {:run-id "run-2" :kanban-task-id "card-2" :task "t"}
                 :no-task           {:run-id "run-3" :parent-id "coordinator:1" :project-id "p"}
                 :nil-task-ids      {:run-id "run-4" :task-id nil :kanban-task-id nil}
                 :empty             {}}
   :gen         gen-config
   :pred        scope-shaped?
   :num-tests   300
   :mutations   [["pre-fix three-key scope" pre-fix-scope]
                 ["drops :task-id"          (dropping :task-id)]
                 ["drops :kanban-task-id"   (dropping :kanban-task-id)]
                 ["drops :run-id"           (dropping :run-id)]
                 ["keeps nil values"        keeps-nils]
                 ["whole config"            whole-config]]})

;; The trifecta's property facet applies the subject to the generated value;
;; the exactness property needs the config beside the scope, so it is stated
;; here over the same generator.
(defspec shout-scope-is-exactly-the-valued-routing-keys 300
  (prop/for-all [cfg gen-config]
    (scope-exact? [cfg (bba/shout-scope cfg)])))

(deftest one-list-of-routing-keys
  (testing "the scope reads exit-signal's routing-keys, not a list of its own"
    (with-redefs [xs/routing-keys [:run-id]]
      (is (= {:run-id "run-1"} (bba/shout-scope full-config))))))

;; =============================================================================
;; The loop: every shout of a stub-driven run carries the scope
;; =============================================================================

(defn- run-shouts
  "Every [agent event data] shout of one bb run over `llm-fn` with spawn
   config `cfg`, collected through the loop's :shout-fn port, plus the
   collected result."
  [llm-fn cfg]
  (let [shouts (atom [])
        loop   (bba/make-bb-agentic-loop
                (merge {:agent-id     "ling-x"
                        :task         "do the thing"
                        :llm-fn       llm-fn
                        :shout-fn     (fn [a e d] (swap! shouts conj [a e d]) nil)
                        :chat-points? false
                        :stall-ms     0}
                       cfg))]
    (agentic/start! loop {})
    (let [result (agentic/collect-response! loop {:timeout-ms 5000})]
      {:shouts @shouts :result result})))

(def ^:private failing-bash
  "A stub llm-fn stuck sending the same failing call."
  (fn [_ _]
    (rb/with-tool-results
     {:tool_calls [{:id "t" :function {:name "bash" :arguments "{\"command\":\"ls\"}"}}]}
     [{:role "tool" :tool_call_id "t" :content "Error: Timed out"}])))

(def gen-run
  "A stub llm-fn (finishing, or stuck on a failing call) and the ids its
   spawn config carries."
  (gen/tuple (gen/elements [:finishes :stuck])
             (gen/fmap #(dissoc % :run-id :task :model :api-key) gen-config)))

(defspec every-loop-shout-carries-the-task-ids 25
  (prop/for-all [[kind ids] gen-run]
    (let [llm-fn             (case kind
                               :finishes (fn [_ _] {:content "done"})
                               :stuck    failing-bash)
          {:keys [shouts result]} (run-shouts llm-fn (assoc ids :repeat-break 3 :max-turns 10))
          expected           (assoc (xs/routing-scope ids) :run-id (:ling-run-id result))]
      (and (seq shouts)
           (every? (fn [[_ _ d]] (= expected (select-keys d xs/routing-keys))) shouts)))))

(deftest a-stuck-stub-shouts-one-blocked-with-the-task-ids-then-truncates
  (let [{:keys [shouts result]} (run-shouts failing-bash
                                            {:repeat-break 3 :max-turns 20
                                             :task-id "task-7" :kanban-task-id "kb-7"})
        blocked  (filterv #(= :blocked (second %)) shouts)
        terminal (filterv (comp xs/terminal-events second) shouts)]
    (is (true? (:repeat-break? result)))
    (is (= 1 (count blocked)))
    (is (= {:reason :repeat-break :tool "bash" :count 3 :task-id "task-7" :kanban-task-id "kb-7"}
           (select-keys (nth (first blocked) 2) [:reason :tool :count :task-id :kanban-task-id])))
    (is (= 1 (count terminal)))
    (is (= :truncated (second (first terminal))))
    (is (= {:termination :repeat-break :task-id "task-7" :kanban-task-id "kb-7"}
           (select-keys (nth (first terminal) 2) [:termination :task-id :kanban-task-id])))))
