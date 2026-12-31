;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.budget-judge-wiring-test
  "A judge nobody REQUIRES answers as :policy, and nothing says so.

   `budget/adjudicate` is a multimethod, so a judge only exists once the
   namespace holding its `defmethod` has been loaded. `:judge :hivemind` on a
   budget whose judge namespace was never required does not fail: it falls
   through `adjudicate :default`, which runs the policy chain, and the policy
   chain DENIES an exhausted run. A deployment that configured the swarm judge
   would get silence from the swarm it never asked.

   hivemind-judge was in exactly that state until 2026-09-20: required by this
   suite and by nothing under src/.

   These assertions read the require graph from the CLASSPATH SOURCE of the
   production adapter, not from the loaded image. Runtime reachability is
   load-order dependent — one neighbouring test requiring the judge directly
   makes every in-image check pass while production still cannot reach it, and
   that is the precise way this defect stayed invisible."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [hive-agent.loop.budget :as budget]
            ;; The production entry point, and deliberately the ONLY judge
            ;; loading this ns performs. Requiring a judge here directly would
            ;; make the runtime assertions below vacuous.
            [hive-agent.loop.bb-agentic]))

(def kernel-adapter
  "The JVM adapter that registers the bb kernel with the headless registry.
   It is the production namespace that owns loading the judges, because it is
   the one place that is always on the path when a ling actually runs."
  "hive_agent/loop/bb_agentic.clj")

(def judge-namespaces
  "Every judge that ships a `defmethod budget/adjudicate`, by the key it
   registers. A new judge adds a row here and a require to the adapter."
  {:llm      'hive-agent.loop.budget.llm-judge
   :hivemind 'hive-agent.loop.budget.hivemind-judge})

(defn- ns-form
  "The `ns` form of a classpath resource, read without loading it."
  [resource-path]
  (let [res (io/resource resource-path)]
    (assert res (str "not on the classpath: " resource-path))
    (with-open [r (java.io.PushbackReader. (io/reader res))]
      (loop []
        (let [f (read {:eof ::eof :read-cond :allow} r)]
          (cond
            (= ::eof f)                    nil
            (and (seq? f) (= 'ns (first f))) f
            :else                          (recur)))))))

(defn- required-nses
  "Namespace symbols the given ns form requires."
  [form]
  (->> form
       (filter #(and (seq? %) (= :require (first %))))
       (mapcat rest)
       (map #(if (sequential? %) (first %) %))
       (into #{})))

(deftest every-judge-is-required-by-the-production-adapter
  (testing "read from source, so a neighbouring test's require cannot fake it"
    (let [required (required-nses (ns-form kernel-adapter))]
      (doseq [[judge-key judge-ns] judge-namespaces]
        (is (contains? required judge-ns)
            (str judge-key " is unreachable in production: " kernel-adapter
                 " does not require " judge-ns
                 ", so :judge " judge-key " silently answers as :policy"))))))

(deftest the-source-read-actually-discriminates
  ;; Teeth. Without this, a required-nses that returned everything — or an
  ;; ns-form that silently returned nil and made `contains?` vacuous — would
  ;; leave the assertion above green forever.
  (let [required (required-nses (ns-form kernel-adapter))]
    (is (seq required) "the ns form must yield requires at all")
    (is (contains? required 'hive-agent.loop.bb-ling)
        "a require the adapter genuinely declares")
    (is (not (contains? required 'hive-agent.loop.budget.no-such-judge))
        "a namespace it does not declare must not be reported as required")))

(deftest a-registered-judge-does-not-answer-as-the-default-one
  (testing "in this image, the judges dispatch somewhere other than :default"
    (let [default-method (get-method budget/adjudicate :default)]
      (doseq [judge-key (keys judge-namespaces)]
        (is (some? (get-method budget/adjudicate judge-key))
            (str judge-key " has no method at all"))
        (is (not= default-method (get-method budget/adjudicate judge-key))
            (str judge-key " resolves to the :default method, i.e. to :policy")))
      (testing "and an unregistered key still does fall through, so the
                comparison above is a real discriminator"
        (is (= default-method (get-method budget/adjudicate :no-such-judge)))))))
