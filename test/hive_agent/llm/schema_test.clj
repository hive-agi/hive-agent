(ns hive-agent.llm.schema-test
  "The LLM wire seam's coverage, synthesized from its own schemas.

   `deftrifecta-from-schema` derives the generator, the output oracle and the
   mutants from `hive-agent.llm.schema`, so a schema change re-aims the tests
   rather than leaving them asserting a stale shape. The hand-written deftests
   below cover what a schema cannot state on its own: that the registry resolves,
   and that the two BB-LING-400 defects are now type errors."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.llm.format :as fmt]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.schema :as schema]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Generable inputs
;; =============================================================================

(def NonBlank
  "A string the codec will not treat as empty. `:gen/elements` keeps generation
   off whitespace — a blank string is legally dropped, and an array of nothing
   but blanks is a refusal, not a conversion."
  [:string {:min 1 :gen/elements ["a" "hello" "tool output" "x-y"]}])

(def GenerableToolCall
  [:map {:closed false}
   [:id NonBlank]
   [:type [:= "function"]]
   [:function [:map {:closed false}
               [:name NonBlank]
               [:arguments [:= "{}"]]]]])

(def GenerableMessage
  "A canonical message that carries content, so conversion has something to
   convert."
  [:map {:closed false}
   [:role schema/Role]
   [:content NonBlank]
   [:tool_call_id {:optional true} NonBlank]
   [:tool_calls {:optional true} [:vector {:min 1 :max 3} GenerableToolCall]]])

(def GenerableHistory
  [:vector {:min 1 :max 6} GenerableMessage])

;; =============================================================================
;; Synthesized: openrouter->anthropic-messages
;; =============================================================================

(defn- wire-shaped?
  "Every emitted message is addressed to a role the API admits and carries at
   least one content block. This is the BB-LING-400 invariant as a relation."
  [_in out]
  (every? (fn [m]
            (and (contains? #{"user" "assistant"} (:role m))
                 (seq (:content m))))
          (:messages out)))

(deftrifecta-from-schema convert
  hive-agent.llm.format/openrouter->anthropic-messages
  {:in       [:cat GenerableHistory]
   :out      schema/ConversionResult
   :rel      wire-shaped?
   :mutation true
   :num-tests 120})

;; =============================================================================
;; Synthesized: tool-pair-diagnosis
;; =============================================================================

(defn- diagnosis-agrees-with-itself
  "`:balanced?` is exactly 'no dangling calls and no orphan results'."
  [_in out]
  (= (:balanced? out)
     (and (empty? (:dangling-calls out))
          (empty? (:orphan-results out)))))

(deftrifecta-from-schema diagnosis
  hive-agent.llm.message-integrity/tool-pair-diagnosis
  {:in       [:cat [:vector {:max 8} schema/CanonicalMessage]]
   :out      schema/ToolPairDiagnosis
   :rel      diagnosis-agrees-with-itself
   :mutation true
   :num-tests 120})

;; =============================================================================
;; Synthesized: normalize
;; =============================================================================

(defn- normalizes-to-balanced
  "normalize's whole contract: whatever went in, what comes out is balanced and
   is a fixpoint."
  [_in out]
  (and (:balanced? (mi/tool-pair-diagnosis out))
       (= (vec out) (mi/normalize out))))

;; Scalar-ish output ([:vector :any]) has no map entries to corrupt, so the
;; schema yields no mutants — mutation off, the relation carries the teeth.
(deftrifecta-from-schema normalize
  hive-agent.llm.message-integrity/normalize
  {:in        [:cat [:vector {:max 8} schema/CanonicalMessage]]
   :out       [:vector :any]
   :rel       normalizes-to-balanced
   :mutation  false
   :num-tests 120})

;; =============================================================================
;; What the schemas cannot say about themselves
;; =============================================================================

(deftest registry-resolves-every-registered-name
  (testing "every :hive-agent.llm/* key resolves to a compiled schema"
    (doseq [k (keys schema/registered)]
      (is (some? (reg/schema k)) (str k " does not resolve")))))

(deftest role-set-is-single-sourced
  (testing "the reader's role set is the schema's enum, not a copy"
    (is (= schema/known-roles msg/known-roles))
    (is (= schema/known-roles (set (rest schema/Role))))))

(deftest wire-schema-encodes-the-400
  (testing "the wire admits only user and assistant"
    (is (m/validate schema/WireMessage
                    {:role "user" :content [{:type "text" :text "hi"}]}))
    (is (not (m/validate schema/WireMessage
                         {:role "system" :content [{:type "text" :text "hi"}]})))
    (is (not (m/validate schema/WireMessage
                         {:role "tool" :content [{:type "text" :text "hi"}]})))
    (is (not (m/validate schema/WireMessage
                         {:role nil :content [{:type "text" :text "hi"}]}))))

  (testing "a message with no content blocks is not a wire message"
    (is (not (m/validate schema/WireMessage {:role "user" :content []}))))

  (testing "content blocks are dispatched on :type, and an unknown type fails"
    (is (m/validate schema/ContentBlock {:type "tool_use" :id "t1" :name "f" :input {}}))
    (is (m/validate schema/ContentBlock {:type "tool_result" :tool_use_id "t1" :content "ok"}))
    (is (not (m/validate schema/ContentBlock {:type "image" :data "..."})))))

(deftest conversion-output-conforms-on-the-known-shapes
  (testing "the exact exchange that used to 400 now conforms to ConversionResult"
    (let [out (fmt/openrouter->anthropic-messages
               [{"role" "system" "content" "sys"}
                {"role" "user" "content" "hi"}
                {"role" "assistant" "content" "calling"
                 "tool_calls" [{"id" "t1" "type" "function"
                                "function" {"name" "f" "arguments" "{}"}}]}
                {"role" "tool" "tool_call_id" "t1" "content" "res"}])]
      (is (m/validate schema/ConversionResult out)
          (pr-str (m/explain schema/ConversionResult out))))))
