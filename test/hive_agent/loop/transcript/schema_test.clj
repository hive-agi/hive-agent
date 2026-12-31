(ns hive-agent.loop.transcript.schema-test
  "The transcript entry as a value object, tied to the datalog attribute list
   that is its real single source.

   `store/transcript-schema` defines what a transcript entry is for both the
   Datalevin and Datahike backends. A malli entry written beside it would be a
   second statement of the same type — the drift this sweep keeps removing. So
   the sharp test is entry-covers-every-declared-attribute: it derives the
   attribute idents from the store schema and asserts the value object knows
   all of them."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.transcript.domain :as domain]
            [hive-agent.loop.transcript.schema :as ts]
            [hive-agent.loop.transcript.store :as store]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

(defn- declared-keys
  "The keys a malli :map schema declares."
  [schema]
  (into #{} (map first) (m/children (m/schema schema))))

;; =============================================================================
;; The tripwire
;;
;; This failed on its first run and was right to: the store schema describes
;; TWO entities, and only :transcript/* had a value object. The :tool-call/*
;; attributes — the ref target of :transcript/tool-calls — had none.
;; =============================================================================

(deftest every-declared-attribute-has-a-value-object
  (testing "each entity's attributes are covered by its own schema"
    (doseq [[ns-str schema] {"transcript" ts/TranscriptEntry
                             "tool-call"  ts/ToolCallEntity}]
      (let [declared (set (get ts/idents-by-entity ns-str))
            missing  (set/difference declared (declared-keys schema))]
        (is (seq declared) (str "no attributes found for entity " ns-str))
        (is (empty? missing)
            (str "store/transcript-schema declares " ns-str
                 " attributes no value object knows: " (sort missing))))))

  (testing "and no value object invents an attribute the store cannot persist"
    (let [modelled (into (declared-keys ts/TranscriptEntry)
                         (declared-keys ts/ToolCallEntity))
          extra    (set/difference modelled ts/attribute-idents)]
      (is (empty? extra)
          (str "value objects declare keys with no backing attribute: "
               (sort extra)))))

  (testing "the partition accounts for every ident — no third entity crept in"
    (is (= #{"transcript" "tool-call"} (set (keys ts/idents-by-entity))))))

(deftest attribute-idents-are-derived
  (testing "the ident set comes from the store schema, not a copy"
    (is (= (into #{} (map :db/ident) store/transcript-schema)
           ts/attribute-idents))
    (is (seq ts/attribute-idents))))

;; =============================================================================
;; The entry
;; =============================================================================

(def ^:private minimal
  {:transcript/agent-id "a1"
   :transcript/turn 1
   :transcript/role :assistant
   :transcript/timestamp 1700000000000})

(deftest minimal-entry-is-valid
  (testing "the four identifying keys are enough"
    (is (m/validate ts/TranscriptEntry minimal)))

  (testing "a vanilla backend that never writes split-store keys still conforms"
    (is (m/validate ts/TranscriptEntry
                    (assoc minimal :transcript/content "hi"
                           :transcript/cost-usd 0.01)))))

(deftest identifying-keys-are-required
  (doseq [k [:transcript/agent-id :transcript/turn
             :transcript/role :transcript/timestamp]]
    (is (not (m/validate ts/TranscriptEntry (dissoc minimal k)))
        (str k " must be required — an entry without it cannot be addressed"))))

(deftest role-vocabulary-is-closed
  (testing "the four roles a transcript records"
    (doseq [r [:user :assistant :tool :system]]
      (is (m/validate ts/TranscriptEntry (assoc minimal :transcript/role r)))))

  (testing "a string role is not a keyword role — the store indexes keywords"
    (is (not (m/validate ts/TranscriptEntry (assoc minimal :transcript/role "user")))))

  (testing "an invented role is rejected"
    (is (not (m/validate ts/TranscriptEntry (assoc minimal :transcript/role :narrator))))))

(deftest embedding-status-vocabulary
  (doseq [s [:pending :ready :failed]]
    (is (m/validate ts/TranscriptEntry (assoc minimal :transcript/embedding-status s))))
  (is (not (m/validate ts/TranscriptEntry
                       (assoc minimal :transcript/embedding-status :in-flight))))
  (testing "nil is allowed — vanilla backends leave it unset"
    (is (m/validate ts/TranscriptEntry (assoc minimal :transcript/embedding-status nil)))))

;; =============================================================================
;; The pure domain layer still agrees with the entry it feeds
;; =============================================================================

(defspec formatted-entries-carry-what-the-store-needs 100
  (prop/for-all [role    (gen/elements ["user" "assistant" "tool" "system"])
                 content gen/string-alphanumeric
                 turn    (gen/choose 0 500)]
    (let [e (domain/format-entry {:role role :content content} {:turn turn})]
      ;; format-entry produces the JSONL shape (unqualified keys), not the
      ;; datalog shape — this pins that it still carries the same facts.
      (and (= role (:role e))
           (= turn (:turn e))
           (int? (:timestamp e))
           (number? (:cost-usd e))
           (int? (:tool-calls e))))))

(deftest should-record-filters-noise
  (testing "entries with nothing to say are not persisted"
    (is (not (domain/should-record? nil)))
    (is (not (domain/should-record? {:content "hi"})) "no role")
    (is (not (domain/should-record? {:role "assistant" :content "   "}))))
  (testing "an empty assistant turn that made tool calls IS recorded"
    (is (domain/should-record? {:role "assistant" :content ""
                                :tool_calls [{:id "t1"}]}))))

(deftest an-entry-may-name-the-card-its-run-serves
  (testing "the attribute is additive and optional"
    (is (contains? ts/attribute-idents :transcript/kanban-task-id))
    (is (m/validate ts/TranscriptEntry (assoc minimal :transcript/kanban-task-id "20261206143627-3ea451b0")))
    (is (m/validate ts/TranscriptEntry minimal) "an entry without a card still conforms"))
  (testing "normalize-entry stamps it from opts or the message, and only then"
    (is (= "c-1" (:transcript/kanban-task-id
                  (store/normalize-entry {:role "user" :content "x"} {:agent-id "a" :kanban-task-id "c-1"}))))
    (is (= "c-2" (:transcript/kanban-task-id
                  (store/normalize-entry {:role "user" :content "x" :kanban-task-id "c-2"} {:agent-id "a"}))))
    (is (not (contains? (store/normalize-entry {:role "user" :content "x"} {:agent-id "a"})
                        :transcript/kanban-task-id)))))

(deftest registry-resolves-transcript-schemas
  (doseq [k (keys ts/registered)]
    (is (some? (reg/schema k)) (str k " does not resolve"))))
