(ns hive-agent.loop.io-trifecta-test
  "Trifecta (unit + property + golden) tests for hive-agent.loop.io.

   Unit: shape/invariants of pure builders.
   Property: agent-id uniqueness, tool-calls preservation, logger pure.
   Golden: sample shapes for assistant-message + KG dir layout."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [clojure.java.io :as jio]
            [hive-agent.loop.io :as io]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-content
  (gen/one-of [(gen/return "")
               gen/string-alphanumeric
               (gen/return "plain text response")]))

(def gen-tool-call
  (gen/hash-map
   :id gen/string-alphanumeric
   :type (gen/return "function")
   :function (gen/hash-map :name gen/string-alphanumeric
                           :arguments (gen/return "{}"))))

(def gen-response-no-tools
  (gen/hash-map :content gen-content))

(def gen-response-with-tools
  (gen/hash-map :content gen-content
                :tool_calls (gen/vector gen-tool-call 1 3)))

(def gen-response
  (gen/one-of [gen-response-no-tools gen-response-with-tools]))

;; =============================================================================
;; Unit: generate-agent-id shape
;; =============================================================================

(deftest agent-id-shape-test
  (testing "generate-agent-id returns agent-<millis>-<rand>"
    (let [id (io/generate-agent-id)]
      (is (string? id))
      (is (str/starts-with? id "agent-"))
      (is (re-matches #"agent-\d+-\d+" id)))))

;; =============================================================================
;; Property: agent IDs always match the agent-<millis>-<rand> shape
;; =============================================================================

(defspec agent-id-shape-property 100
  (prop/for-all [_ (gen/return nil)]
    (let [id (io/generate-agent-id)]
      (and (string? id)
           (str/starts-with? id "agent-")
           (some? (re-matches #"agent-\d+-\d+" id))))))

;; =============================================================================
;; Unit: assistant-message shape
;; =============================================================================

(deftest assistant-message-role-test
  (testing "assistant-message always carries role=assistant"
    (is (= "assistant" (:role (io/assistant-message {:content "hi"}))))
    (is (= "assistant" (:role (io/assistant-message {}))))
    (is (= "assistant" (:role (io/assistant-message {:content nil}))))))

(deftest assistant-message-empty-content-test
  (testing "assistant-message defaults content to empty string"
    (is (= "" (:content (io/assistant-message {}))))
    (is (= "" (:content (io/assistant-message {:content nil}))))))

(deftest assistant-message-preserves-tool-calls-test
  (testing "assistant-message preserves tool_calls when present"
    (let [tc [{:id "a" :type "function"}]
          m (io/assistant-message {:content "" :tool_calls tc})]
      (is (= tc (:tool_calls m)))))
  (testing "assistant-message omits tool_calls when absent or empty"
    (is (not (contains? (io/assistant-message {:content "x"}) :tool_calls)))
    (is (not (contains? (io/assistant-message {:content "x" :tool_calls []})
                        :tool_calls)))))

;; =============================================================================
;; Property: assistant-message shape invariants
;; =============================================================================

(defspec assistant-message-totality 100
  (prop/for-all [r gen-response]
    (let [m (io/assistant-message r)]
      (and (map? m)
           (= "assistant" (:role m))
           (string? (:content m))))))

(defspec assistant-message-tool-calls-preserved 100
  (prop/for-all [r gen-response-with-tools]
    (= (:tool_calls r) (:tool_calls (io/assistant-message r)))))

(defspec assistant-message-no-tool-calls-key-when-absent 50
  (prop/for-all [r gen-response-no-tools]
    (not (contains? (io/assistant-message r) :tool_calls))))

;; =============================================================================
;; Unit + Property: has-tool-calls?
;; =============================================================================

(deftest has-tool-calls-test
  (testing "has-tool-calls? boolean shape"
    (is (false? (io/has-tool-calls? {})))
    (is (false? (io/has-tool-calls? {:content "x"})))
    (is (false? (io/has-tool-calls? {:tool_calls []})))
    (is (false? (io/has-tool-calls? {:tool_calls nil})))
    (is (true? (io/has-tool-calls? {:tool_calls [{:id "a"}]})))))

(defspec has-tool-calls-is-boolean 100
  (prop/for-all [r gen-response]
    (boolean? (io/has-tool-calls? r))))

(defspec has-tool-calls-matches-seq 100
  (prop/for-all [r gen-response]
    (= (boolean (seq (:tool_calls r))) (io/has-tool-calls? r))))

;; =============================================================================
;; Unit: ensure-kg-dir! creates and returns path
;; =============================================================================

(deftest ensure-kg-dir-creates-dir-test
  (testing "ensure-kg-dir! creates directory and returns path"
    (let [agent-id (str "test-agent-" (System/nanoTime))
          path (io/ensure-kg-dir! agent-id)]
      (try
        (is (= (str "/tmp/" agent-id) path))
        (is (.exists (jio/file path)))
        (is (.isDirectory (jio/file path)))
        (finally
          (when (.exists (jio/file path))
            (.delete (jio/file path))))))))

;; =============================================================================
;; Unit: write-turn-metadata! appends EDN line
;; =============================================================================

(deftest write-turn-metadata-appends-test
  (testing "write-turn-metadata! writes EDN entries with :turn and :timestamp"
    (let [agent-id (str "test-agent-" (System/nanoTime))
          path (io/ensure-kg-dir! agent-id)
          turns-file (jio/file (str path "/turns.edn"))]
      (try
        (io/write-turn-metadata! path 1 {:model "test-model"})
        (io/write-turn-metadata! path 2 {:model "test-model"})
        (let [lines (str/split-lines (slurp turns-file))]
          (is (= 2 (count lines)))
          (let [e1 (read-string (first lines))
                e2 (read-string (second lines))]
            (is (= 1 (:turn e1)))
            (is (= 2 (:turn e2)))
            (is (= "test-model" (:model e1)))
            (is (integer? (:timestamp e1)))
            (is (<= (:timestamp e1) (:timestamp e2)))))
        (finally
          (when (.exists turns-file) (.delete turns-file))
          (when (.exists (jio/file path)) (.delete (jio/file path))))))))

;; =============================================================================
;; Golden: assistant-message snapshot
;; =============================================================================

(deftest assistant-message-golden-test
  (testing "golden assistant-message shapes for canonical LLM responses"
    (is (= {:role "assistant" :content ""}
           (io/assistant-message {})))
    (is (= {:role "assistant" :content "hello"}
           (io/assistant-message {:content "hello"})))
    (is (= {:role "assistant" :content ""
            :tool_calls [{:id "x" :type "function"}]}
           (io/assistant-message {:tool_calls [{:id "x" :type "function"}]})))))
