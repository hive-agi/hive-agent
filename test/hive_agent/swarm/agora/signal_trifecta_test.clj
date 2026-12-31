;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.agora.signal-trifecta-test
  "Schema-derived facets for the Agora signal algebra, driven by its own `m/=>`
   contracts: `:in`/`:out` are read back from the registered function schemas,
   never copied into the test, so a contract that drifts is caught here.

   Ends with the contract-coverage gate: every public fn of
   hive-agent.swarm.agora.signal must keep an m/=> contract."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-agent.swarm.agora.signal :as s]))

;; =============================================================================
;; Contract I/O: read a var's registered m/=> back as its :in and :out
;; =============================================================================

(defn- arity
  "The `n`th arity (0-based) of the function schema registered for `v`."
  [v n]
  (let [{:keys [ns name]} (meta v)
        sch (some-> (get-in (m/function-schemas) [(ns-name ns) name :schema]) m/schema)]
    (when-not sch
      (throw (ex-info "no m/=> contract registered" {:var v})))
    (nth (if (= :function (m/type sch)) (m/children sch) [sch]) n)))

(defn- in  ([v] (in v 0))  ([v n] (first (m/children (arity v n)))))
(defn- out ([v] (out v 0)) ([v n] (second (m/children (arity v n)))))

;; =============================================================================
;; Construction
;; =============================================================================

(defn- expected-from-map
  "Spelled-out oracle for signal-from-map: which way it must answer."
  [{:keys [type signal strength confidence message]}]
  (let [t (or (when type (keyword type)) (when signal (keyword signal)))]
    (cond
      (nil? t)                       :missing-type
      (not (s/all-valid-signals t))  :invalid-type
      (nil? message)                 :missing-message
      :else {:type     t
             :strength (min 1.0 (max 0.0 (double (or strength confidence 1.0))))
             :message  message})))

;; The contract's SignalInput leaves every key optional, which is its true
;; domain, but a draw from it almost never carries both a known type and a
;; message (3 builds in 200). The facet's :in is that same contract input OR a
;; buildable instance of it, so both the refusal and the build branch are hit.
(def ^:private BuildableInput
  [:map
   [:type s/SignalType]
   [:strength {:optional true} [:or :int :double]]
   [:target {:optional true} :any]
   [:evidence {:optional true} [:sequential :any]]
   [:message :string]])

;; THEOREM: signal-from-map refuses exactly the inputs without a known type or
;; a message, and otherwise keeps the type and message and clamps the strength.
(hst/deftrifecta-from-schema signal-from-map-builds-or-refuses
  s/signal-from-map
  {:in  [:cat [:or (first (m/children (in #'s/signal-from-map))) BuildableInput]]
   :out (out #'s/signal-from-map)
   :rel (fn [[input] out]
          (let [want (expected-from-map input)]
            (if (map? want)
              (and (= want (select-keys out [:type :strength :message]))
                   (= (vec (or (:evidence input) [])) (:evidence out)))
              (and (string? (:error out)) (= input (:input out))))))
   :classify        (fn [_ out] (if (:error out) :refused :built))
   :classify-domain #{:refused :built}
   :classify-floor  5
   :golden-path "test/golden/swarm/agora/signal-from-map.edn"
   :num-tests 200})

;; THEOREM: a legacy string with no recognised [SIGNAL: x] prefix parses as a
;; :propose carrying the whole message, detected by :default.
(hst/deftrifecta-from-schema signal-from-legacy-defaults-to-propose
  s/signal-from-legacy
  {:in  (in #'s/signal-from-legacy)
   :out (out #'s/signal-from-legacy)
   :rel (fn [[msg] [sig cleaned method]]
          (case method
            :prefix  (= cleaned (:message sig) (str/trim cleaned))
            :default (and (= :propose (:type sig)) (= msg cleaned (:message sig)))))
   :golden-path "test/golden/swarm/agora/signal-from-legacy.edn"
   :num-tests 200})

;; THEOREM: format-signal-prefix is the inverse of the legacy parser: the
;; string it writes parses back to the same type and the trimmed message.
(hst/deftrifecta-from-schema format-prefix-round-trips-through-legacy
  s/format-signal-prefix
  ;; The contract accepts any keyword or string as a type (it only names it);
  ;; the round trip is a law of the RECOGNISED types, so this :in narrows it.
  {:in  [:cat s/SignalType :string]
   :out (out #'s/format-signal-prefix)
   :rel (fn [[t msg] out]
          (let [[sig cleaned method] (s/signal-from-legacy out)]
            (and (= :prefix method)
                 (= t (:type sig))
                 (= (str/trim msg) cleaned))))
   :mutation false
   :num-tests 200})

;; =============================================================================
;; Validation + classification
;; =============================================================================

;; THEOREM: valid-signal? accepts every constructed signal and no refusal.
(hst/deftrifecta-from-schema valid-signal-separates-signals-from-refusals
  s/valid-signal?
  {:in  [:cat s/SignalOrError]
   :out (out #'s/valid-signal?)
   :rel (fn [[x] out] (= out (not (contains? x :error))))
   :mutation false
   :num-tests 200})

;; THEOREM: signal-type reads :type and nothing else.
(hst/deftrifecta-from-schema signal-type-reads-type
  s/signal-type
  {:in  (in #'s/signal-type)
   :out (out #'s/signal-type)
   :rel (fn [[x] out] (= out (:type x)))
   :mutation false
   :num-tests 100})

;; THEOREM: a signal's contribution follows its type's class; anything outside
;; the three classes disrupts (:negative), and a map counts as its :type.
(hst/deftrifecta-from-schema contribution-follows-the-type-class
  s/equilibrium-contribution
  {:in  (in #'s/equilibrium-contribution)
   :out (out #'s/equilibrium-contribution)
   :rel (fn [[x] out]
          (let [t (if (map? x) (:type x) x)]
            (= out (cond (s/equilibrium-signals t) :positive
                         (s/neutral-signals t)     :neutral
                         :else                     :negative))))
   :classify        (fn [_ out] out)
   :classify-domain (out #'s/equilibrium-contribution)
   :classify-floor  3
   :golden-path "test/golden/swarm/agora/equilibrium-contribution.edn"
   :num-tests 300})

;; =============================================================================
;; Unified parse
;; =============================================================================

;; THEOREM: parse-signal dispatches on the input's shape: a typed map is
;; signal-from-map, a string is the legacy parser's signal, a known keyword is a
;; full-strength signal, and everything else is refused.
(hst/deftrifecta-from-schema parse-signal-dispatches-on-shape
  s/parse-signal
  {:in  (in #'s/parse-signal)
   :out (out #'s/parse-signal)
   :rel (fn [[x] out]
          (cond
            (and (map? x) (or (:type x) (:signal x))) (= out (s/signal-from-map x))
            (string? x)  (= out (first (s/signal-from-legacy x)))
            (keyword? x) (if (s/all-valid-signals x)
                           (and (= x (:type out)) (== 1.0 (:strength out)))
                           (string? (:error out)))
            :else        (string? (:error out))))
   :golden-path "test/golden/swarm/agora/parse-signal.edn"
   :num-tests 200})

(deftest parse-signal-keyword-default-message
  (testing "the 2-arity supplies the message a bare keyword lacks"
    (is (= "ok" (:message (s/parse-signal :approve "ok"))))
    (is (= "Signal: defer" (:message (s/parse-signal :defer nil))))))

(deftest legacy-prefix-path
  (testing "a recognised prefix is case-insensitive and its rest is trimmed"
    (is (= [{:type :no-change :strength 1.0 :target nil :evidence [] :message "fine"}
            "fine" :prefix]
           (s/signal-from-legacy "[signal: NO-CHANGE]   fine  "))))
  (testing "an unknown prefix keeps the whole message as a :propose"
    (let [[sig cleaned method] (s/signal-from-legacy "[SIGNAL: maybe] hm")]
      (is (= :propose (:type sig)))
      (is (= "[SIGNAL: maybe] hm" cleaned))
      (is (= :default method)))))

;; =============================================================================
;; The prompt schema
;; =============================================================================

(deftest json-schema-honours-its-contract
  (let [js (s/signal->json-schema)]
    (is (m/validate (out #'s/signal->json-schema) js))
    (is (= (set (map name s/signal-types))
           (set (get-in js [:properties :signal :enum])))
        "the advertised enum is signal-types, not a copy")))

(deftest-golden signal-json-schema-golden
  "test/golden/swarm/agora/signal-json-schema.edn"
  (s/signal->json-schema))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest-contract-coverage every-signal-fn-is-contracted
  {:paths  ["src/hive_agent/swarm/agora/signal.clj"]
   :exempt {}})
