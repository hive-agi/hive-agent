(ns hive-agent.llm.provider-strata-test
  "The CPPB stratification of the provider subsystem, gated by READING THE
   SOURCE, not by a comment that says so.

   Strata, bottom up:
     provider.model    values and the seed. Requires NOTHING
     provider.policy   pure decisions. May require model and clojure.*
     provider.collect  the ONLY stratum that names hive-mcp or the environment
     provider          pipeline. Composes collect and policy, no I/O of its own
     llm.openrouter    boundary. Speaks HTTP, delegates the concept to provider

   Each rule is proven in BOTH states: the checker is also run against a
   synthetic ns form (or source text) that violates it, so a gate that
   silently stopped checking fails this suite instead of passing it."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

;; =============================================================================
;; Reading a namespace out of its source
;; =============================================================================

(defn- ns-path
  [ns-sym]
  (-> (name ns-sym) (str/replace "-" "_") (str/replace "." "/") (str ".clj")))

(defn- ns-source
  "The whole source text of `ns-sym`, read off the classpath."
  [ns-sym]
  (slurp (io/resource (ns-path ns-sym))))

(defn- ns-form
  "The `ns` form of `ns-sym`, read from its source file on the classpath."
  [ns-sym]
  (with-open [r (java.io.PushbackReader. (io/reader (io/resource (ns-path ns-sym))))]
    (read {:read-cond :allow} r)))

(defn- required-nses
  "The namespaces an `ns` form requires, as a set of symbols."
  [form]
  (->> form
       (drop 2)
       (filter #(and (sequential? %) (= :require (first %))))
       (mapcat rest)
       (map #(if (sequential? %) (first %) %))
       (filter symbol?)
       set))

(defn- forbidden-requires
  "Those required namespaces of `form` whose name matches any of `patterns`."
  [form patterns]
  (->> (required-nses form)
       (filter (fn [r] (some #(str/includes? (name r) %) patterns)))
       set))

(defn- world-markers
  "The world-reaching markers present in `source`. Soft resolution hides the
   host behind a quoted symbol, so requires alone cannot see it — this reads
   the text."
  [source]
  (into #{} (filter #(str/includes? source %))
        ["hive-mcp.config" "System/getenv" "clj-http" "requiring-resolve"]))

(def ^:private violating-ns-form
  '(ns some.pure.ns
     "A stratum that reaches for the world."
     (:require [hive-mcp.config.core :as config]
               [clj-http.lite.client :as http])))

(def ^:private violating-source
  "(ns some.pure.ns) (defn leak [] (System/getenv \"OPENROUTER_API_KEY\"))")

;; =============================================================================
;; The gates
;; =============================================================================

(deftest model-stratum-is-pure-values-test
  (testing "the domain namespace requires nothing at all"
    (is (= #{} (required-nses (ns-form 'hive-agent.llm.provider.model)))
        "the seed and its predicates must be readable without dragging a world along"))

  (testing "and reaches for no world in its body either"
    (is (= #{} (world-markers (ns-source 'hive-agent.llm.provider.model)))))

  (testing "the gates themselves still bite"
    (is (seq (forbidden-requires violating-ns-form ["config" "http"])))
    (is (contains? (world-markers violating-source) "System/getenv"))))

(deftest policy-stratum-is-pure-decisions-test
  (let [form (ns-form 'hive-agent.llm.provider.policy)]
    (testing "the promote namespace reads nothing: no config, no env, no collect"
      (is (empty? (forbidden-requires form ["config" "http" "provider.collect"])))
      (is (= '#{clojure.string hive-agent.llm.provider.model} (required-nses form))
          "policy may lean on the domain layer and clojure.string, nothing else")
      (is (= #{} (world-markers (ns-source 'hive-agent.llm.provider.policy)))
          "a decision that reads the world is not a decision")))

  (testing "the gate itself still bites"
    (is (seq (forbidden-requires violating-ns-form ["config"])))))

(deftest collect-stratum-is-the-only-world-reader-test
  (testing "collect owns the config, secret and environment seams"
    (let [src (world-markers (ns-source 'hive-agent.llm.provider.collect))]
      (is (contains? src "hive-mcp.config"))
      (is (contains? src "System/getenv"))
      (is (contains? src "requiring-resolve"))))

  (testing "and no sibling stratum shares them"
    (doseq [n '[hive-agent.llm.provider.model
                hive-agent.llm.provider.policy
                hive-agent.llm.provider]]
      (is (= #{} (set/intersection #{"hive-mcp.config" "System/getenv"}
                                   (world-markers (ns-source n))))
          (str n " must reach the world through provider.collect, not directly"))))

  (testing "collect decides nothing: it does not require policy"
    (is (not (contains? (required-nses (ns-form 'hive-agent.llm.provider.collect))
                        'hive-agent.llm.provider.policy)))))

(deftest pipeline-stratum-composes-collect-and-policy-test
  (let [form (ns-form 'hive-agent.llm.provider)]
    (testing "the pipeline requires both halves it composes"
      (is (set/subset? '#{hive-agent.llm.provider.collect
                          hive-agent.llm.provider.policy
                          hive-agent.llm.provider.model}
                       (required-nses form))))
    (testing "and speaks no HTTP of its own"
      (is (empty? (forbidden-requires form ["http" "clj-http"]))))))

(deftest boundary-delegates-the-concept-test
  (let [form (ns-form 'hive-agent.llm.openrouter)]
    (testing "the HTTP boundary owns the wire"
      (is (contains? (required-nses form) 'clj-http.lite.client)))
    (testing "and asks the pipeline which providers exist"
      (is (contains? (required-nses form) 'hive-agent.llm.provider)))
    (testing "it no longer reads the host config itself"
      (is (not (str/includes? (ns-source 'hive-agent.llm.openrouter) "hive-mcp.config"))
          "the config seam moved to provider.collect and must not grow back here"))))

(comment
  (require '[clojure.test :refer [run-tests]])
  (run-tests 'hive-agent.llm.provider-strata-test))
