(ns hive-agent.tools.result-cap-contract-test
  "Trifectas from the registered contracts of hive-agent.tools.result-cap,
   hive-agent.runtime.workspace and hive-agent.sixth-sense.lineage (three
   small pure leaves), and their coverage gates."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.runtime.workspace :as ws]
            [hive-agent.sixth-sense.lineage :as lin]
            [hive-agent.tools.result-cap :as rc]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

;; -----------------------------------------------------------------------------
;; result-cap
;; -----------------------------------------------------------------------------

(deftrifecta-from-schema cap-text
  hive-agent.tools.result-cap/cap-text
  {:in          [:cat [:maybe [:string {:max 60}]] [:int {:min 1 :max 40}]]
   :out         [:maybe :string]
   :rel         (fn [[s limit] out]
                  (if (and (string? s) (> (count s) limit))
                    (and (str/starts-with? out (subs s 0 limit))
                         (str/includes? out (str "this tool result was " (count s) " characters"))
                         (str/includes? out (str "only the first " limit " are kept")))
                    (= s out)))
   :golden-path "test/golden/tools/result-cap-cap-text.edn"
   :num-tests   200})

(deftrifecta-from-schema cap-message
  hive-agent.tools.result-cap/cap-message
  {:in          [:cat [:map [:role [:= "tool"]] [:tool_call_id [:string {:min 1 :max 4}]]
                       [:content [:or [:string {:max 60}] [:map-of :keyword :string]]]]
                 [:int {:min 1 :max 40}]]
   :out         rc/ToolMessage
   :rel         (fn [[msg limit] out]
                  (and (= (dissoc msg :content) (dissoc out :content))
                       (if (string? (:content msg))
                         (= (rc/cap-text (:content msg) limit) (:content out))
                         (= (:content msg) (:content out)))))
   :golden-path "test/golden/tools/result-cap-cap-message.edn"
   :num-tests   200})

(deftest the-default-ceiling-is-positive
  (is (pos-int? (rc/max-chars)))
  (is (= rc/default-max-chars (rc/max-chars))
      "the test JVM sets no HIVE_AGENT_TOOL_RESULT_MAX_CHARS"))

;; -----------------------------------------------------------------------------
;; workspace
;; -----------------------------------------------------------------------------

(deftrifecta-from-schema workspace-mode
  hive-agent.runtime.workspace/mode
  {:in          [:maybe [:map [:workspace-mode {:optional true} ws/Mode]]]
   :out         ws/Mode
   :rel         (fn [paths m] (= m (get paths :workspace-mode ws/default-mode)))
   :golden-path "test/golden/runtime/workspace-mode.edn"
   :num-tests   50})

(deftrifecta-from-schema workspace-bind-flag
  hive-agent.runtime.workspace/bind-flag
  {:in          [:or ws/Mode :keyword]
   :out         [:enum "--bind" "--ro-bind"]
   :rel         (fn [m flag] (= flag (if (= :read-write m) "--bind" "--ro-bind")))
   :golden-path "test/golden/runtime/workspace-bind-flag.edn"
   :num-tests   50})

(deftest an-unknown-mode-is-refused-not-downgraded
  (is (= :runtime/invalid-workspace-mode
         (try (ws/mode {:workspace-mode :everything}) nil
              (catch clojure.lang.ExceptionInfo e (:error (ex-data e))))))
  (testing "absolute-path? answers false for anything that is not an absolute string"
    (is (true? (ws/absolute-path? "/tmp")))
    (is (false? (ws/absolute-path? "tmp")))
    (is (false? (ws/absolute-path? nil)))))

;; -----------------------------------------------------------------------------
;; lineage
;; -----------------------------------------------------------------------------

(def ^:private GenId [:enum "a" "b" "c" "d" "e" :a :b])

(def ^:private GenParents [:map-of GenId GenId])

(defn- norm [x] (if (keyword? x) (name x) x))

(deftrifecta-from-schema lineage-closure
  hive-agent.sixth-sense.lineage/closure
  {:in          [:cat [:vector {:max 3} GenId] GenParents]
   :out         [:set lin/IdStr]
   :rel         (fn [[agents parents] out]
                  ;; ids normalize (:b and "b" are one agent), so one child may
                  ;; carry two parents: reason over the normalized PAIRS
                  (let [pairs (for [[c q] parents :let [c (norm c) q (norm q)] :when (not= c q)] [c q])
                        roots (set (map norm agents))
                        reach (loop [s roots]
                                (let [s' (into s (for [[c q] pairs :when (s q)] c))]
                                  (if (= s s') s (recur s'))))]
                    ;; the depth bound (32) is never reached by 7 ids
                    (= reach out)))
   :golden-path "test/golden/sixth-sense/lineage-closure.edn"
   :num-tests   300})

(deftrifecta-from-schema lineage-children-index
  hive-agent.sixth-sense.lineage/children-index
  {:in          GenParents
   :out         [:map-of lin/IdStr [:set lin/IdStr]]
   :rel         (fn [parents idx]
                  (= idx (reduce (fn [m [c p]] (let [c (norm c) p (norm p)]
                                                 (if (= c p) m (update m p (fnil conj #{}) c))))
                                 {} parents)))
   :golden-path "test/golden/sixth-sense/lineage-children-index.edn"
   :num-tests   200})

(deftrifecta-from-schema lineage-sense-parents
  hive-agent.sixth-sense.lineage/sense-parents
  {:in          [:vector {:max 4} [:map [:sense/agent GenId] [:sense/parent [:maybe GenId]]]]
   :out         lin/Parents
   :rel         (fn [senses out]
                  (= out (into {} (for [s senses :let [a (norm (:sense/agent s)) p (norm (:sense/parent s))]
                                        :when (and p (not= a p))] [a p]))))
   :golden-path "test/golden/sixth-sense/lineage-sense-parents.edn"
   :num-tests   200})

(deftest lineage-matching-and-expansion
  (testing "an empty set admits everyone; a parent in the set admits its child"
    (is (true? (lin/lineage-match? #{} "x" nil)))
    (is (true? (lin/lineage-match? #{"p"} "x" "p")))
    (is (false? (lin/lineage-match? #{"p"} "x" "q"))))
  (testing "slave rows with nested parent entities"
    (is (= {"c" "p"} (lin/slave-parents [{:slave/id "c" :slave/parent {:slave/id "p"}}]))))
  (testing "expand closes a receptor's agents and leaves an agentless one alone"
    (is (= #{"a" "b"} (:receptor/agents (lin/expand {:receptor/agents #{"a"}} {"b" "a"}))))
    (is (= {:receptor/kind :all} (lin/expand {:receptor/kind :all} {"b" "a"})))))

(deftest-contract-coverage result-cap-workspace-lineage-contract-coverage
  {:paths  ["src/hive_agent/tools/result_cap.clj"
            "src/hive_agent/runtime/workspace.clj"
            "src/hive_agent/sixth_sense/lineage.clj"]
   :exempt {}})
