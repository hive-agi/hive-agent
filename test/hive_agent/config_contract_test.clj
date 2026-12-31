(ns hive-agent.config-contract-test
  "hive-agent.config: a trifecta over the one resolver that takes its ambient
   sources as an argument (resolve-kg-backend), and a golden over the shapes
   the zero-arg resolvers answer with no config.edn present (the test alias
   sandboxes user.home)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [hive-agent.config :as config]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private KgBackendSources @#'config/KgBackendSources)

(defn- expected-backend
  "Spelled-out oracle: config wins over env; a known name in any case selects
   that backend, anything else falls back to :datalevin."
  [{:keys [config-value env-value]}]
  (let [v (or config-value env-value)]
    (case (some-> v name str/lower-case)
      "datahike"  :datahike
      :datalevin)))

(deftrifecta-from-schema resolve-kg-backend
  hive-agent.config/resolve-kg-backend
  {:in          [:cat KgBackendSources]
   :out         [:enum :datalevin :datahike]
   :rel         (fn [[sources] out] (= out (expected-backend sources)))
   :classify        (fn [_ out] out)
   :classify-domain #{:datalevin :datahike}
   :golden-path "test/golden/config/resolve-kg-backend.edn"
   :num-tests   200})

(deftest resolve-kg-backend-branches
  (is (= :datahike (config/resolve-kg-backend {:config-value "DataHike"})))
  (is (= :datahike (config/resolve-kg-backend {:env-value "datahike"})))
  (is (= :datalevin (config/resolve-kg-backend {:config-value :datalevin :env-value "datahike"})))
  (is (= :datalevin (config/resolve-kg-backend {:config-value "mongo"})))
  (is (= :datalevin (config/resolve-kg-backend {}))))

(deftest-golden resolver-shapes-without-config-edn
  "test/golden/config/resolver-shapes.edn"
  {:fallback-models   (config/resolve-default-fallback-models)
   :transcript-backends (mapv config/resolve-transcript-backend
                              ["datahike" "jsonl" "split" "SPLIT-QDRANT-DATALEVIN" "nope"])
   :spawn-budget      (config/resolve-spawn-budget)
   :fingerprint-keys  (vec (sort (keys (config/resolve-anthropic-fingerprint))))
   :overrides         (config/config-edn-overrides)
   :reasoning         (config/resolve-reasoning)})

(defn- zero-arity-output
  "The output schema of a contract's 0-arity, or nil when it has none."
  [schema]
  (let [arities (if (= :function (m/type schema)) (m/children schema) [schema])]
    (some #(let [info (m/-function-info %)]
             (when (= 0 (:min info)) (:output info)))
          arities)))

(deftest every-zero-arg-resolver-honours-its-contract
  (doseq [[sym v] (ns-publics 'hive-agent.config)
          :let [schema (get-in (m/function-schemas) ['hive-agent.config sym :schema])
                out    (some-> schema zero-arity-output)]
          :when out]
    (is (m/validate out (@v)) (str sym))))
