;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wave-params-trifecta-test
  "Trifectas for the ling-wave dispatch surface: `auth` and member `provider`
   coercion, and the advertised `auth` property, whose text is built from the
   vendor table and must say where it applies."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-agent.llm.router :as router]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.swarm.mcp-tool :as mt]
            [hive-agent.swarm.wave-params :as wp]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.loop.budget :as budget]))

;;; ------------------------------------------------------------ auth param

(defn auth-case
  "normalize-auth of X, or {:refused param} for a value it refuses."
  [x]
  (try (wp/normalize-auth x)
       (catch clojure.lang.ExceptionInfo e {:refused (:param (ex-data e))})))

(def auth-inputs ["oauth" "api-key" :oauth :api-key nil "OAuth" "key" "apikey" 3])

(def ^:private original-auth auth-case)

(defn- lenient-auth [x]
  (let [out (original-auth x)] (if (map? out) :oauth out)))

(defn- api-key-dropped [x]
  (let [out (original-auth x)] (if (= :api-key out) :oauth out)))

(deftrifecta normalize-auth
  hive-agent.swarm.wave-params-trifecta-test/auth-case
  {:golden-path "test/golden/swarm/normalize-auth.edn"
   :cases       (into {} (map (fn [x] [(pr-str x) x])) auth-inputs)
   :gen         (gen/elements auth-inputs)
   :pred        #(or (contains? #{nil :oauth :api-key} %) (= {:refused "auth"} %))
   :num-tests   50
   :mutations   [["lenient-auth"    lenient-auth]
                 ["api-key-dropped" api-key-dropped]]})

;;; -------------------------------------------------------- member provider

(defn provider-case
  "normalize-member-provider of X, or {:refused param}."
  [x]
  (try (wp/normalize-member-provider x)
       (catch clojure.lang.ExceptionInfo e {:refused (:param (ex-data e))})))

(def provider-inputs
  ["kimi" :claude "moonshot:oauth" ["moonshot" "oauth"] [:anthropic :any] nil
   "openrouter" {"x" 1} ["a" "b" "c"]])

(def ^:private original-provider provider-case)

(defn- pair-string-unread [x]
  (if (and (string? x) (str/includes? x ":")) (keyword x) (original-provider x)))

(deftrifecta normalize-member-provider
  hive-agent.swarm.wave-params-trifecta-test/provider-case
  {:golden-path "test/golden/swarm/normalize-member-provider.edn"
   :cases       (into {} (map (fn [x] [(pr-str x) x])) provider-inputs)
   :gen         (gen/elements provider-inputs)
   :pred        #(or (nil? %) (keyword? %) (and (vector? %) (every? keyword? %))
                     (= {:refused "provider"} %))
   :num-tests   50
   :mutations   [["pair-string-unread" pair-string-unread]]})

(deftest wave-auth-is-the-default-and-a-member-auth-wins
  (let [spec (wp/wave-spec-from-params {:task "t" :auth "api-key"
                                        :providers [{"model" "kimi"}
                                                    {"model" "claude" "auth" "oauth"}]})]
    (is (= [:api-key :oauth] (mapv :auth (:providers spec))))
    (is (not (contains? (first (:providers spec)) :provider))
        "a member naming only a model leaves the vendor to the resolver")))

;;; ------------------------------------------------- turn_budget ask timeout

(defn ask-timeout-case
  "normalize-turn-budget of X, or {:refused param} for a value it refuses."
  [x]
  (try (wp/normalize-turn-budget x)
       (catch clojure.lang.ExceptionInfo e {:refused (:param (ex-data e))})))

(def ask-timeout-inputs
  [{"ask_timeout_ms" 45000 "judge" "hivemind"}
   {:ask_timeout_ms "30000"}
   {:ask-timeout-ms 1200 :initial 5}
   {"ask-timeout-ms" "750"}
   "{\"ask_timeout_ms\": 9000, \"judge\": \"hivemind\"}"
   {"judge" "hivemind"}
   {"ask_timeout_ms" "soon"}
   nil])

(def ^:private original-ask-timeout ask-timeout-case)

(defn- ask-timeout-dropped
  "The pre-fix surface: every other lease key survives, ask_timeout_ms is lost."
  [x]
  (let [out (original-ask-timeout x)]
    (if (map? out) (dissoc out :ask-timeout-ms) out)))

(defn- ask-timeout-unparsed
  "A surface that passes the raw value through instead of coercing it."
  [x]
  (let [out (original-ask-timeout x)]
    (if (contains? out :ask-timeout-ms) (update out :ask-timeout-ms str) out)))

(deftrifecta normalize-turn-budget-ask-timeout
  hive-agent.swarm.wave-params-trifecta-test/ask-timeout-case
  {:golden-path "test/golden/swarm/normalize-turn-budget-ask-timeout.edn"
   :cases       (into {} (map-indexed (fn [i x] [(str i " " (pr-str x)) x])) ask-timeout-inputs)
   :gen         (gen/elements ask-timeout-inputs)
   :pred        #(or (nil? %)
                     (= {:refused "turn_budget.ask_timeout_ms"} %)
                     (and (map? %) (not (contains? % :refused))
                          (or (not (contains? % :ask-timeout-ms))
                              (pos-int? (:ask-timeout-ms %)))))
   :num-tests   50
   :mutations   [["ask-timeout-dropped"  ask-timeout-dropped]
                 ["ask-timeout-unparsed" ask-timeout-unparsed]]})

(deftest ask-timeout-reaches-the-lease-the-hivemind-judge-reads
  (let [spec (wp/wave-spec-from-params {:task "t" :turn_budget {"judge" "hivemind" "ask_timeout_ms" 45000}
                                        :providers [{"model" "kimi"}
                                                    {"model" "claude"
                                                     "turn_budget" {"ask-timeout-ms" "1500"}}]})
        [wave-member own-member] (:providers spec)
        lease (fn [tb] (budget/initial (merge (dissoc tb :initial) {:max-turns (or (:initial tb) 10)})))]
    (is (= 45000 (:ask-timeout-ms (:turn-budget wave-member)))
        "a wave-level ask_timeout_ms is the member default")
    (is (= 1500 (:ask-timeout-ms (:turn-budget own-member)))
        "a member's own turn_budget wins")
    (is (= 45000 (:ask-timeout-ms (lease (:turn-budget wave-member))))
        "budget/initial carries it onto the budget hivemind-judge reads")))

;;; ------------------------------------------------------- advertised text

(defn surface
  "The advertised `auth` property at WHERE (:wave or :member)."
  [where]
  (case where
    :wave   (get-in mt/tool-def [:inputSchema :properties "auth"])
    :member (get-in mt/tool-def [:inputSchema :properties "providers" :items :properties "auth"])))

(defn- typed-enum? [prop]
  (and (= "string" (:type prop)) (= ["oauth" "api-key"] (:enum prop))))

(defn- complete-text?
  "Typed, enumerated, and naming every alias, key variable and where it applies."
  [prop]
  (let [d (:description prop)]
    (and (typed-enum? prop)
         (string? d)
         (every? #(str/includes? d %) (mapcat :aliases (vals vendors/seed-table)))
         (every? #(str/includes? d (get-in % [:routes :substrate/key :env])) (vals vendors/seed-table))
         (str/includes? d "[ling-wave dispatch]")
         (str/includes? d "`agent spawn` takes no auth"))))

(defn- one-line-member-text?
  "Typed, enumerated, and the one-line member override text."
  [prop]
  (and (typed-enum? prop)
       (= "Overrides the wave's auth for this member (oauth | api-key)." (:description prop))))

(defn- hardcoded-description [where]
  (assoc (surface where) :description "[ling-wave dispatch] How a member's model is paid for."))

(defn- untyped-property [where]
  (dissoc (surface where) :type))

(deftrifecta auth-surface
  hive-agent.swarm.wave-params-trifecta-test/surface
  {:golden-path "test/golden/swarm/auth-surface.edn"
   :cases       {"wave" :wave "member" :member}
   :gen         (gen/elements [:wave :member])
   :pred        #(or (complete-text? %) (one-line-member-text? %))
   :num-tests   10
   :mutations   [["hardcoded-description" hardcoded-description]
                 ["untyped-property"      untyped-property]]})

(defn- untyped-paths
  "Paths of every property in PROPS (recursively) that declares no :type."
  [props path]
  (mapcat (fn [[k v]]
            (concat (when-not (:type v) [(conj path k)])
                    (untyped-paths (:properties v) (conj path k))
                    (untyped-paths (get-in v [:items :properties]) (conj path k :items))))
          props))

(deftest every-advertised-property-is-typed
  (is (empty? (untyped-paths (get-in mt/tool-def [:inputSchema :properties]) []))
      "Kimi refuses a tool whose property declares no type")
  (is (not (contains? (get-in mt/tool-def [:inputSchema :properties "providers" :items :properties "provider"])
                      :enum))
      "a member provider may be \"vendor:substrate\", which no enum can hold")
  (is (= (surface :wave) (get-in mt/swarm-contribution ["ling-wave" :params "auth"]))
      "the swarm tool folds the same auth property"))

(deftest the-provider-text-names-every-vendor-and-refers-key-providers-to-auth
  (let [d    (get-in mt/tool-def [:inputSchema :properties "providers" :items :properties "provider" :description])
        auth (:description (surface :wave))]
    (doseq [a (mapcat :aliases (vals vendors/seed-table))]
      (is (str/includes? d a)))
    (is (str/includes? d "listed under auth"))
    (doseq [kv (vendors/key-only-vendors vendors/seed-table (router/known-provider-keys))]
      (is (str/includes? auth (name kv))))))
