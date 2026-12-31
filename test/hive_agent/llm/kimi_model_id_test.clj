(ns hive-agent.llm.kimi-model-id-test
  "`kimi/model-id` strips every routing prefix (kimi-code/, kimi:, kimi/) so
   the Kimi API never receives a CLI-shaped id."
  (:require [clojure.string :as str]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.kimi :as kimi]))

(def ^:private original-model-id
  "The real model-id, captured before any mutant replaces the var."
  kimi/model-id)

(defn- kimi-code-kept
  "Pre-fix: only kimi: and kimi/ were stripped."
  [model]
  (let [m (str (or model "kimi-for-coding"))]
    (cond
      (str/starts-with? m "kimi:") (subs m 5)
      (str/starts-with? m "kimi/") (subs m 5)
      :else m)))

(defn- strip-skipped [model] (str (or model "kimi-for-coding")))

(defn- nil-stays-nil [model] (when model (original-model-id model)))

(defn- unprefixed? [m]
  (and (string? m) (not-any? #(str/starts-with? m %) kimi/model-prefixes)))

(def gen-model
  (gen/one-of [(gen/return nil)
               (gen/fmap (fn [[ps id]] (str (str/join ps) id))
                         (gen/tuple (gen/vector (gen/elements kimi/model-prefixes) 0 3)
                                    (gen/elements ["k3" "kimi-for-coding" "kimi-k2-turbo" "x"])))]))

(deftrifecta model-id-contract
  hive-agent.llm.kimi/model-id
  {:golden-path "test/golden/llm/kimi-model-id.edn"
   :cases       {:nil              nil
                 :bare-k3          "k3"
                 :cli-k3           "kimi-code/k3"
                 :colon-k3         "kimi:k3"
                 :slash-coding     "kimi/kimi-for-coding"
                 :stacked          "kimi:kimi-code/k3"
                 :family-id        "kimi-k2-turbo"}
   :gen         gen-model
   :pred        unprefixed?
   :num-tests   300
   :mutations   [["kimi-code-kept" kimi-code-kept]
                 ["strip-skipped" strip-skipped]
                 ["nil-stays-nil" nil-stays-nil]]})

(defspec model-id-is-idempotent 200
  (prop/for-all [m gen-model]
    (= (original-model-id m) (original-model-id (original-model-id m)))))
