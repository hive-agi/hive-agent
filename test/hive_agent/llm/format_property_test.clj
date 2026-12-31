(ns hive-agent.llm.format-property-test
  "Property-based tests for format adapter round-trip fidelity.

   Properties verified:
   P1: System extraction totality — every message list produces a valid result
   P2: Tool definition round-trip — openrouter->anthropic->reconstruct preserves name/schema
   P3: Response conversion totality — every Anthropic response produces valid OpenRouter response
   P4: Stop reason mapping is total — all known stop reasons map correctly
   P5: Content blocks always have :type field
   P6: Tool result grouping — consecutive tool results merge into single user message"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.data.json :as json]
            [hive-agent.llm.format :as fmt]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-role
  (gen/elements ["user" "assistant" "system" "tool"]))

(def gen-non-empty-string
  (gen/such-that (complement empty?) gen/string-alphanumeric))

(def gen-tool-call-id
  (gen/fmap #(str "call_" %) gen-non-empty-string))

(def gen-tool-call
  (gen/hash-map
   :id gen-tool-call-id
   :type (gen/return "function")
   :function (gen/hash-map
              :name gen-non-empty-string
              :arguments (gen/fmap json/write-str
                                   (gen/hash-map :key gen-non-empty-string)))))

(def gen-user-message
  (gen/hash-map :role (gen/return "user")
                :content gen-non-empty-string))

(def gen-system-message
  (gen/hash-map :role (gen/return "system")
                :content gen-non-empty-string))

(def gen-assistant-message
  (gen/one-of
   [(gen/hash-map :role (gen/return "assistant")
                  :content gen-non-empty-string)
    (gen/hash-map :role (gen/return "assistant")
                  :content gen-non-empty-string
                  :tool_calls (gen/vector gen-tool-call 1 3))]))

(def gen-tool-result-message
  (gen/hash-map :role (gen/return "tool")
                :tool_call_id gen-tool-call-id
                :content gen-non-empty-string))

(def gen-openrouter-conversation
  "Generate a valid OpenRouter conversation (system? + user + assistant/tool pairs)."
  (gen/let [has-system? gen/boolean
            system-msgs (if has-system?
                          (gen/vector gen-system-message 1 2)
                          (gen/return []))
            ;; Generate user/assistant pairs
            pair-count (gen/choose 1 4)
            pairs (gen/vector
                   (gen/let [user gen-user-message
                             assistant gen-assistant-message]
                     [user assistant])
                   pair-count)]
    (vec (concat system-msgs (apply concat pairs)))))

(def gen-openrouter-tool-def
  (gen/hash-map
   :type (gen/return "function")
   :function (gen/hash-map
              :name gen-non-empty-string
              :description gen-non-empty-string
              :parameters (gen/return {:type "object" :properties {} :required []}))))

(def gen-anthropic-response
  (gen/hash-map
   :content (gen/one-of
             [(gen/vector (gen/hash-map :type (gen/return "text")
                                        :text gen-non-empty-string)
                          1 3)
              (gen/return [{:type "text" :text "Hello"}
                           {:type "tool_use" :id "toolu_01" :name "bash" :input {:cmd "ls"}}])])
   :usage (gen/hash-map :input_tokens (gen/choose 1 10000)
                        :output_tokens (gen/choose 1 5000))
   :model (gen/elements ["claude-sonnet-4-20250514" "claude-opus-4-20250514"
                          "claude-haiku-4-5-20251001"])
   :stop_reason (gen/elements ["end_turn" "tool_use" "max_tokens"])))

;; =============================================================================
;; P1: System extraction totality
;; =============================================================================

(defspec system-extraction-totality 50
  (prop/for-all [msgs gen-openrouter-conversation]
    (let [result (fmt/openrouter->anthropic-messages msgs)]
      (and (map? result)
           (contains? result :system)
           (contains? result :messages)
           (vector? (:messages result))))))

;; =============================================================================
;; P2: Tool definition round-trip preserves name + schema
;; =============================================================================

(defspec tool-def-preserves-name-and-schema 50
  (prop/for-all [tools (gen/vector gen-openrouter-tool-def 1 5)]
    (let [anthropic-tools (fmt/openrouter->anthropic-tools tools)]
      (every? true?
              (map (fn [or-tool anth-tool]
                     (and (= (-> or-tool :function :name) (:name anth-tool))
                          (= (-> or-tool :function :description) (:description anth-tool))
                          (= (-> or-tool :function :parameters) (:input_schema anth-tool))))
                   tools anthropic-tools)))))

;; =============================================================================
;; P3: Response conversion totality
;; =============================================================================

(defspec response-conversion-totality 50
  (prop/for-all [resp gen-anthropic-response]
    (let [result (fmt/anthropic->openrouter-response resp)]
      (and (= "assistant" (:role result))
           (string? (:content result))
           (contains? result :usage)
           (contains? (:usage result) :prompt_tokens)
           (contains? (:usage result) :completion_tokens)
           (contains? (:usage result) :total_tokens)
           (= (+ (-> result :usage :prompt_tokens)
                  (-> result :usage :completion_tokens))
              (-> result :usage :total_tokens))))))

;; =============================================================================
;; P4: Stop reason mapping is total
;; =============================================================================

(defspec stop-reason-mapping-total 20
  (prop/for-all [reason (gen/elements ["end_turn" "tool_use" "max_tokens"])]
    (let [result (fmt/anthropic->openrouter-response
                  {:content [] :stop_reason reason})]
      (contains? #{"stop" "tool_calls" "length"} (:finish_reason result)))))

;; =============================================================================
;; P5: All messages in conversion output have proper structure
;; =============================================================================

(defspec all-output-messages-well-formed 50
  (prop/for-all [msgs gen-openrouter-conversation]
    (let [result (fmt/openrouter->anthropic-messages msgs)]
      (every? (fn [msg]
                ;; The wire admits only these two roles — `system` was hoisted
                ;; top-level and `tool` was folded into a user message. A nil or
                ;; unknown role here is the BB-LING-400 shape.
                (and (contains? #{"user" "assistant"} (:role msg))
                     (sequential? (:content msg))
                     (seq (:content msg))
                     (every? #(contains? % :type) (:content msg))))
              (:messages result)))))

;; =============================================================================
;; P6: Consecutive tool results group into single user message
;; =============================================================================

(defspec consecutive-tool-results-grouped 30
  (prop/for-all [n (gen/choose 1 5)]
    (let [tool-msgs (mapv (fn [i]
                            {:role "tool"
                             :tool_call_id (str "call_" i)
                             :content (str "result " i)})
                          (range n))
          result (fmt/openrouter->anthropic-messages tool-msgs)]
      ;; N consecutive tool results → 1 user message with N tool_result blocks
      (and (= 1 (count (:messages result)))
           (= "user" (-> result :messages first :role))
           (= n (count (-> result :messages first :content)))
           (every? #(= "tool_result" (:type %))
                   (-> result :messages first :content))))))

;; =============================================================================
;; P7: Key style is invisible to the codec (BB-LING-400)
;; =============================================================================

(defn- ->string-keyed
  "Re-key a message map (and its nested tool_calls) to string keys, the shape
   `clojure.data.json` yields without :key-fn."
  [m]
  (reduce-kv (fn [acc k v]
               (assoc acc (name k)
                      (cond
                        (and (= :tool_calls k) (sequential? v)) (mapv ->string-keyed v)
                        (and (= :function k) (map? v))          (->string-keyed v)
                        :else                                    v)))
             {} m))

(defspec key-style-is-invisible 50
  (prop/for-all [msgs gen-openrouter-conversation]
    (= (fmt/openrouter->anthropic-messages msgs)
       (fmt/openrouter->anthropic-messages (mapv ->string-keyed msgs)))))

;; =============================================================================
;; P8: An unroutable role never reaches the wire
;; =============================================================================

(defspec unroutable-role-always-throws 50
  ;; The "x-" prefix guarantees the token cannot canonicalize into a known
  ;; role — a bare alphanumeric generator could yield "User", which is valid.
  (prop/for-all [bad (gen/fmap #(str "x-" %) gen-non-empty-string)
                 msgs gen-openrouter-conversation]
    (try
      (fmt/openrouter->anthropic-messages
       (conj (vec msgs) {:role bad :content "x"}))
      false
      (catch clojure.lang.ExceptionInfo e
        (= :messages/unroutable-role (:reason (ex-data e)))))))
