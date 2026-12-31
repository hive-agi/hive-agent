(ns hive-agent.agents.definitions-test
  "The built-in agent definitions, and the conformance claim their namespace
   makes but nothing checked.

   definitions.clj states: 'Each definition conforms to the malli schema in
   hive-mcp.agent.agent-definition (required: :agent-type, :description,
   :system-prompt; ...)'. That claim was untested — a built-in definition
   missing a required key would only surface when a spawn tried to use it.

   The schema is reached via requiring-resolve, NOT a hard require. hive-agent
   is deliberately shedding its hive-mcp dependency (see the deps.edn comment:
   'Only hive-mcp.nats.client remains; it needs a port before this pin can
   go'), so this test must not deepen that coupling. When hive-mcp is absent
   the conformance check reports itself as skipped and the structural checks
   below still run."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-agent.agents.definitions :as defs]))

(def ^:private required-keys
  "The keys definitions.clj's own docstring declares mandatory."
  [:agent-type :description :system-prompt])

;; =============================================================================
;; Structural — no dependency on hive-mcp
;; =============================================================================

(deftest built-ins-are-present-and-distinct
  (let [agents (defs/get-built-in-agents)]
    (is (vector? agents))
    (is (= 4 (count agents)) "the four documented built-ins")
    (is (= #{"general-purpose" "explore" "plan" "verification"}
           (set (map :agent-type agents))))
    (testing "agent-types are unique — the index resolves by them"
      (is (= (count agents) (count (distinct (map :agent-type agents))))))))

(deftest every-built-in-carries-the-required-keys
  (doseq [a (defs/get-built-in-agents)]
    (doseq [k required-keys]
      (is (contains? a k)
          (str (:agent-type a) " is missing required key " k))
      (is (not (str/blank? (str (get a k))))
          (str (:agent-type a) " has a blank " k)))))

(deftest resolve-agent-definition-round-trips
  (doseq [a (defs/get-built-in-agents)]
    (is (= a (defs/resolve-agent-definition (:agent-type a)))
        (str "resolve must return the same definition for " (:agent-type a))))
  (testing "an unknown type resolves to nil rather than throwing"
    (is (nil? (defs/resolve-agent-definition "no-such-agent")))
    (is (nil? (defs/resolve-agent-definition nil)))))

(deftest read-only-agents-do-not-claim-write-tools
  (testing "explore and plan are documented read-only"
    (doseq [t ["explore" "plan"]]
      (let [a     (defs/resolve-agent-definition t)
            tools (set (:tools a))]
        ;; A read-only agent granted "*" would silently have write access.
        (is (not (contains? tools "*"))
            (str t " is documented read-only but claims all tools"))
        (is (not (contains? tools "file_write"))
            (str t " is documented read-only but claims file_write"))))))

;; =============================================================================
;; The conformance claim — checked when hive-mcp is reachable
;; =============================================================================

(deftest built-ins-conform-to-the-agent-definition-schema
  (if-let [explain (try (requiring-resolve 'hive-mcp.agent.agent-definition/explain)
                        (catch Throwable _ nil))]
    (doseq [a (defs/get-built-in-agents)]
      (is (nil? (explain a))
          (str (:agent-type a) " does not conform to AgentDefinition: "
               (pr-str (explain a)))))
    (is true
        (str "SKIPPED: hive-mcp.agent.agent-definition not on the classpath. "
             "The structural checks above still ran."))))
