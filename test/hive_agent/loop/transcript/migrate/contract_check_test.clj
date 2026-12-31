(ns hive-agent.loop.transcript.migrate.contract-check-test
  "Generative contract check over the PURE migration strata.

   `m/=>` only registers a function schema; nothing enforces it until someone
   checks. `malli.instrument/check` generates inputs from each registered :=>
   schema, invokes the var, and validates the return — so a schema that lies
   about its own function fails here.

   Scoped to `layout` and `migrate.plan` deliberately: both are total and pure,
   so generative invocation has no side effects. The boundary namespaces take a
   gateway typed `:any` and are covered by the injected-stub suites instead."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-agent.loop.transcript.layout]
            [hive-agent.loop.transcript.migrate.plan]))

(def ^:private pure-namespaces
  '[hive-agent.loop.transcript.layout
    hive-agent.loop.transcript.migrate.plan])

(defn- registered
  "Registered :=> schemas on the pure namespaces, as ns-sym -> #{fn-sym}."
  []
  (let [fs (m/function-schemas)]
    (into {} (map (fn [ns-sym] [ns-sym (set (keys (get fs ns-sym)))])) pure-namespaces)))

(deftest mallification-is-non-vacuous-test
  (testing "every pure namespace registered function schemas"
    (doseq [[ns-sym syms] (registered)]
      (is (seq syms) (str ns-sym " registered no :=> schemas — the check below would prove nothing"))))
  (testing "the whole pure public surface is schematised, not a token subset"
    (let [reg (registered)]
      (is (= '#{project-segment store-dir legacy-root legacy-store-dir store-id
                datahike-file-cfg reserved-project-id?}
             (get reg 'hive-agent.loop.transcript.layout)))
      (is (= '#{decide settle failed entry->tx tally outcome?}
             (get reg 'hive-agent.loop.transcript.migrate.plan))))))

(deftest pure-strata-satisfy-their-declared-contracts-test
  (testing "every m/=> on the pure strata holds under schema-generated inputs"
    (let [violations (mi/check {:filters [(apply mi/-filter-ns pure-namespaces)]})]
      (is (nil? violations)
          (str "malli contract violations: " (pr-str violations))))))
