(ns hive-agent.loop.transcript.domain-test
  "Property-based tests for pure transcript domain functions.
   No file I/O — tests only pure transformations."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.generators.core :as hg]
            [hive-agent.loop.transcript.domain :as domain]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-msg
  "Generator for message maps."
  (gen/let [role    (gen/elements ["user" "assistant" "tool" "system"])
            content hg/gen-non-blank-string]
    {:role role :content content}))

(def gen-msg-with-tools
  "Generator for message maps with optional tool_calls."
  (gen/let [role       (gen/elements ["user" "assistant" "tool" "system"])
            content    hg/gen-non-blank-string
            num-tools  (gen/choose 0 5)]
    {:role role :content content :tool_calls (repeat num-tools {:id "t"})}))

(def gen-opts
  "Generator for transcript entry opts."
  (gen/let [turn     (gen/choose 0 100)
            cost-usd (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})]
    {:turn turn :cost-usd cost-usd}))

(def gen-entry
  "Generator for transcript entries with :turn."
  (gen/let [role      (gen/elements ["user" "assistant" "tool" "system"])
            content   hg/gen-non-blank-string
            turn      (gen/choose 0 100)
            timestamp (gen/choose 1700000000000 1800000000000)]
    {:role role :content content :turn turn :timestamp timestamp}))

(def gen-cursor
  "Generator for transcript cursor maps."
  (gen/let [turn (gen/choose 0 100)]
    {:turn turn}))

;; =============================================================================
;; Property: format-entry produces valid schema
;; =============================================================================

(defspec format-entry-has-required-keys 50
  (prop/for-all [msg  gen-msg
                 opts gen-opts]
    (let [entry (domain/format-entry msg opts)]
      (and (contains? entry :role)
           (contains? entry :content)
           (contains? entry :turn)
           (contains? entry :timestamp)
           (contains? entry :tool-calls)
           (contains? entry :cost-usd)
           (string? (:role entry))
           (string? (:content entry))
           (integer? (:turn entry))
           (integer? (:timestamp entry))
           (integer? (:tool-calls entry))
           (number? (:cost-usd entry))))))

(defspec format-entry-preserves-role 50
  (prop/for-all [msg  gen-msg
                 opts gen-opts]
    (let [entry (domain/format-entry msg opts)]
      (= (:role msg) (:role entry)))))

(defspec format-entry-truncates-content-at-10k 20
  (prop/for-all [opts gen-opts]
    (let [long-content (apply str (repeat 20000 "x"))
          msg   {:role "user" :content long-content}
          entry (domain/format-entry msg opts)]
      (<= (count (:content entry)) 10000))))

;; =============================================================================
;; Property: serialize/parse roundtrip
;; =============================================================================

(defspec serialize-parse-roundtrip 50
  (prop/for-all [entry gen-entry]
    (let [serialized (domain/serialize-entry entry)
          parsed     (domain/parse-jsonl-line serialized)]
      (= entry parsed))))

;; =============================================================================
;; Property: should-record? filters correctly
;; =============================================================================

(deftest should-record-filters-nil
  (is (false? (domain/should-record? nil))))

(deftest should-record-filters-no-role
  (is (false? (domain/should-record? {:content "hello"}))))

(deftest should-record-filters-empty-content-no-tools
  (is (false? (domain/should-record? {:role "user" :content ""}))))

(deftest should-record-accepts-content
  (is (true? (domain/should-record? {:role "user" :content "hello"}))))

(deftest should-record-accepts-tool-calls-only
  (is (true? (domain/should-record? {:role "assistant" :content "" :tool_calls [{:id "t1"}]}))))

;; =============================================================================
;; Property: entries-since-cursor filtering
;; =============================================================================

(defspec entries-since-cursor-filters-correctly 50
  (prop/for-all [entries (gen/vector gen-entry 0 20)
                 cursor  gen-cursor]
    (let [result   (domain/entries-since-cursor entries cursor)
          threshold (:turn cursor)]
      (every? #(> (:turn %) threshold) result))))

(defspec entries-since-cursor-subset 50
  (prop/for-all [entries (gen/vector gen-entry 0 20)
                 cursor  gen-cursor]
    (let [result (domain/entries-since-cursor entries cursor)]
      (<= (count result) (count entries)))))

(defspec entries-since-cursor-zero-returns-all-positive 50
  (prop/for-all [entries (gen/vector (gen/let [e    gen-entry
                                               turn (gen/choose 1 100)]
                                       (assoc e :turn turn))
                                     1 10)]
    (let [result (domain/entries-since-cursor entries {:turn 0})]
      (= (count entries) (count result)))))
