(ns hive-agent.swarm.spawn-gate-line-test
  "The spawn gate and the line of waiting spawns: off, the gate answers as it
   always did; on, a spawn that passes every other check asks for a place."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.swarm.spawn-gate :as gate]
            [hive-agent.swarm.wip :as wip]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.host :as host]
            [hive-dsl.resolve :as resolve]))

(def ^:private crit {:state :crit :mem-available-gb 2.0})

(def ^:private spawn
  {:type "ling" :name "x" :cwd "/tmp/x" :task "do it" :model "venice:qwen" :parent "coordinator:c"})

(use-fixtures :each
  (fn [t]
    (ledger/clear!)
    (binding [gate/*slave-rows* (constantly [])
              gate/*check-resume* (constantly nil)
              gate/*host-reading* (constantly {:state :ok :mem-available-gb 32.0})]
      (t))))

(def ^:private off-configs
  "Everything config may hold that is not exactly {:enabled? true}."
  [nil {} [] "on" 7 {:enabled? false} {:enabled? nil} {:enabled? "true"} {:enabled? 1} {:enabled? :true}
   {:enabled? false :places {:ok 99999999999999999999N}}
   {:enabled? false :places {:ok Long/MAX_VALUE :low -1}}
   {:enabled? "true" :places "many" :read-only-presets 5}
   {:places {:ok 0} :max-swap-pct ##NaN}])

(defn- with-config
  "(f) with `config` under the key of the line, read as the host reads it."
  [config f]
  (let [real resolve/try-resolve]
    (with-redefs [resolve/try-resolve
                  (fn [sym]
                    (if (= 'hive-mcp.config.core/get-in-config sym)
                      (fn [path & [default]]
                        (cond (not= host/config-key path) default
                              (= ::throws config)          (throw (ex-info "broken config" {}))
                              :else                        config))
                      (real sym)))]
      (f))))

(deftest off-the-gate-answers-as-before
  (doseq [config (conj off-configs ::throws)]
    (with-config config
      (fn []
        (is (nil? (gate/gate :spawn spawn)) (pr-str config))
        (doseq [deps [nil false true 5 "" "1" [] ["1"] {} #{"1"}]]
          (is (nil? (gate/gate :batch-spawn {:operations [spawn (assoc spawn :name "y" :depends_on deps)]}))
              (pr-str config deps)))
        (binding [gate/*host-reading* (constantly crit)]
          (is (str/includes? (gate/gate :spawn spawn)
                             "refused, nothing was spawned: host memory is crit")))))))

(deftest off-nothing-is-computed-for-the-line
  (let [touched (atom [])
        note    (fn [k] (fn [& _] (swap! touched conj k) nil))]
    (with-config {:enabled? false}
      #(with-redefs [wip/read-limits (note :limits), queue/admit! (note :admit)]
         (gate/gate :spawn spawn)
         (gate/gate :batch-spawn {:operations [spawn]})
         (is (nil? (queue/pulse-entry)))))
    (is (= [] @touched))))

(defn- asked
  "[answer asks] of the gate with the line on."
  [verb params]
  (let [asks (atom nil)]
    (binding [gate/*queue-on?* (constantly true)
              gate/*admit!*    (fn [a] (reset! asks a) (when (seq a) "QUEUED"))]
      [(gate/gate verb params) @asks])))

(deftest on-a-sound-spawn-asks-for-a-place
  (let [params (assoc spawn :kanban_task_id "k" :presets ["explorer"])]
    (is (= ["QUEUED" [{:name "x" :parent "coordinator:c" :card "k" :presets ["explorer"]
                       :batch? false :depends-on? false :params params}]]
           (asked :spawn params)))))

(deftest on-crit-waits-instead-of-refusing
  (binding [gate/*host-reading* (constantly crit)]
    (is (= "QUEUED" (first (asked :spawn spawn))))))

(deftest a-refused-spawn-never-asks-for-a-place
  (doseq [bad [(assoc spawn :colour "red") (dissoc spawn :parent)]]
    (is (= [true nil] (update (asked :spawn bad) 0 #(str/includes? % "refused"))))))

(deftest a-spawn-another-check-of-the-moment-refuses-never-asks-for-a-place
  (binding [gate/*check-resume* (constantly "refused: the worktree is taken")]
    (is (= ["refused: the worktree is taken" nil]
           (asked :spawn (assoc spawn :resume {:run_id "r"})))))
  (ledger/record-429! :openai 600000)
  (is (= [true nil] (update (asked :spawn (assoc spawn :model "gpt-6-sol")) 0
                            #(str/includes? % "rate-limited")))))

(deftest a-dry-run-never-asks-for-a-place
  (is (= [nil nil] (asked :spawn (assoc spawn :dry_run true))))
  (is (= [nil nil] (asked :batch-spawn {:operations [spawn] :dry_run true}))))

(deftest children-in-the-line-count-against-the-bound-of-their-parent
  (let [rows     [{:slave/id "lead" :slave/depth 1} {:slave/id "k1" :slave/parent "lead" :slave/depth 2}]
        in-line  (fn [n] (mapv #(hash-map :id (str "w" %) :parent "lead") (range n)))
        answer   (fn [on? children & [name]]
                   (binding [gate/*slave-rows*     (constantly rows)
                             gate/*queue-on?*      (constantly on?)
                             gate/*asked-children* (constantly children)
                             gate/*admit!*         (constantly "QUEUED")]
                     (gate/gate :spawn (assoc spawn :parent "lead" :name (or name "x")))))]
    (is (= "QUEUED" (answer true (in-line 4))) "one at work and four in the line leave one of six")
    (let [text (answer true (in-line 5))]
      (is (str/includes? text "parent lead already holds 6 live children"))
      (is (str/includes? text "5 of them wait in the line")))
    (testing "a spawn does not count against itself when its turn comes, nor one that has its row"
      (is (= "QUEUED" (answer true (in-line 5) "w0")))
      (is (= "QUEUED" (answer true (conj (in-line 4) {:id "k1" :parent "lead"})))))
    (is (nil? (answer false (in-line 5))) "off, the line is not read")))

(deftest the-bounds-hold-for-a-lead-whose-row-names-no-parent
  (doseq [on? [false true]]
    (binding [gate/*queue-on?*      (constantly on?)
              gate/*asked-children* (constantly [])
              gate/*admit!*         (constantly nil)]
      (let [under-lead #(assoc spawn :parent "lead" :name %)]
        (binding [gate/*slave-rows* (constantly [{:slave/id "lead" :slave/depth 3}])]
          (is (str/includes? (str (gate/gate :spawn (under-lead "x"))) "depth 4, past the bound of 3")))
        (binding [gate/*slave-rows* (constantly [{:slave/id "lead" :slave/depth 1}])]
          (is (str/includes? (str (gate/gate :batch-spawn {:operations (mapv (comp under-lead str) (range 7))}))
                             "already holds 6 live children")))))))

(deftest depends-on-is-read-as-the-host-reads-it
  (doseq [[deps orders?] {nil false, false false, true false, 5 false, {} false, #{"1"} false,
                          [] false, "" true, "1" true, ["1"] true, '("1" "2") true}]
    (let [[_ [ask]] (asked :batch-spawn {:operations [(assoc spawn :depends_on deps)]})]
      (is (= orders? (:depends-on? ask)) (pr-str deps)))))

(deftest a-batch-asks-for-each-ling-without-its-plumbing
  (let [[_ asks] (asked :batch-spawn {:cwd "/tmp/shared" :parallel true
                                      :operations [(assoc spawn :id "1")
                                                   {"type" "ling" "name" "y" "parent" "lead"
                                                    "id" "2" "depends_on" ["1"]}]})]
    (is (= [["x" false] ["y" true]] (map (juxt :name :depends-on?) asks)))
    (is (= {:type "ling" :name "y" :parent "lead" :cwd "/tmp/shared"} (:params (second asks))))))
