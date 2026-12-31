(ns hive-agent.llm.message-integrity-test
  "Invariant: an unbalanced tool_use/tool_result array NEVER survives
   normalize, and a valid array is left untouched. Covers the exact shapes
   hive-agent.kg.reconstructor.window produces at a turn cutoff."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.message-integrity :as mi]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Fixtures — message shapes
;; =============================================================================

(defn- assistant [content & ids]
  (cond-> {:role "assistant" :content content}
    (seq ids) (assoc :tool_calls (mapv (fn [id] {:id id :type "function"
                                                 :function {:name "f" :arguments "{}"}}) ids))))

(defn- tool-result [id content] {:role "tool" :tool_call_id id :content content})
(defn- usr [c] {:role "user" :content c})
(defn- sys [c] {:role "system" :content c})

;; =============================================================================
;; Verifier — valid? / validate
;; =============================================================================

(deftest valid-passes-balanced
  (testing "a balanced array is valid and normalize is a no-op"
    (let [msgs [(sys "s") (usr "do it") (assistant "calling" "a1")
                (tool-result "a1" "ok") (usr "next")]]
      (is (mi/valid? msgs))
      (is (= (vec msgs) (mi/normalize msgs)))
      (is (r/ok? (mi/validate msgs))))))

(deftest validate-flags-imbalance
  (testing "validate returns an Err with the diagnosis on imbalance"
    (let [res (mi/validate [(assistant "x" "a1")])]   ;; dangling call
      (is (r/err? res))
      (is (= :messages/tool-pair-imbalance (:error res)))
      (is (false? (:balanced? res))))))

;; =============================================================================
;; Enforcement — the window.clj orphan/dangling shapes
;; =============================================================================

(deftest drops-orphan-tool-result
  (testing "tool result with no preceding assistant call (window dropped the
            assistant turn) is removed — the 'call_orphan_*' case"
    (let [msgs [(sys "s")
                (tool-result "call_orphan_3" "result with no question")
                (usr "task")]
          out  (mi/normalize msgs)]
      (is (mi/valid? out))
      (is (not-any? mi/tool-result-id out))            ;; orphan gone
      (is (= [(sys "s") (usr "task")] out)))))

(deftest closes-dangling-tool-call
  (testing "assistant tool_call whose result fell outside the window is closed
            with a synthetic result so the tool_use turn is answered"
    (let [msgs [(assistant "calling two" "a1" "a2")
                (tool-result "a1" "answered")
                (usr "continue")]                       ;; a2 never answered
          out  (mi/normalize msgs)]
      (is (mi/valid? out))
      (is (= #{"a1" "a2"} (set (keep mi/tool-result-id out))))
      (testing "synthetic result is injected before the user turn, in order"
        (is (= "tool" (:role (nth out 2))))
        (is (= "a2" (mi/tool-result-id (nth out 2))))))))

(deftest trailing-dangling-flushed
  (testing "a tool_call at the very end with no result is closed at array end"
    (let [out (mi/normalize [(usr "go") (assistant "call" "z9")])]
      (is (mi/valid? out))
      (is (= "z9" (mi/tool-result-id (last out)))))))

(deftest mixed-orphan-and-dangling
  (testing "both defects in one array are fully repaired"
    (let [msgs [(assistant "a" "c1" "c2")
                (tool-result "c1" "ok")
                (tool-result "zz" "orphan")             ;; orphan
                (assistant "b" "c3")                     ;; c2 dangling, c3 dangling
                (usr "end")]
          out  (mi/normalize msgs)
          diag (mi/tool-pair-diagnosis out)]
      (is (mi/valid? out))
      (is (:balanced? diag))
      (is (zero? (count (:dangling-calls diag))))
      (is (zero? (count (:orphan-results diag)))))))

;; =============================================================================
;; Idempotency + report
;; =============================================================================

(deftest normalize-idempotent
  (testing "normalize is a fixed point"
    (let [msgs [(assistant "a" "c1" "c2") (tool-result "c1" "x") (tool-result "bad" "y") (usr "z")]
          once (mi/normalize msgs)]
      (is (= once (mi/normalize once))))))

(deftest report-marks-repair
  (let [clean [(usr "hi") (assistant "ok")]
        dirty [(assistant "a" "c1") (usr "z")]]
    (is (false? (:repaired? (mi/normalize-with-report clean))))
    (is (nil? (:diagnosis (mi/normalize-with-report clean))))
    (let [rep (mi/normalize-with-report dirty)]
      (is (true? (:repaired? rep)))
      (is (mi/valid? (:messages rep)))
      (is (some? (:diagnosis rep))))))

;; =============================================================================
;; Property: normalize ALWAYS yields a valid array, for any message soup
;; =============================================================================

(def ^:private gen-id (gen/fmap #(str "id" %) (gen/choose 0 6)))

(def ^:private gen-msg
  (gen/one-of
   [(gen/fmap (fn [c] (usr (str "u" c))) gen/nat)
    (gen/fmap (fn [ids] (apply assistant "a" (distinct ids)))
              (gen/vector gen-id 0 3))
    (gen/fmap (fn [id] (tool-result id "r")) gen-id)]))

(defspec normalize-always-valid 300
  (prop/for-all [msgs (gen/vector gen-msg 0 12)]
    (let [out (mi/normalize msgs)]
      (and (mi/valid? out)
           (:balanced? (mi/tool-pair-diagnosis out))
           ;; idempotent
           (= out (mi/normalize out))))))

;; =============================================================================
;; Found by the schema-driven property in hive-agent.llm.schema-test
;; =============================================================================

(deftest tool-calls-only-count-on-an-assistant-turn
  (testing "a stray :tool_calls on a user message is not a dangling call"
    ;; Only convert-assistant-message emits tool_use blocks, so a tool_call
    ;; declared anywhere else can never reach the wire and can never dangle.
    ;; Counting it made the operator-facing hint report a phantom imbalance.
    (let [msgs [{:role "user" :content "hi"
                 :tool_calls [{:id "phantom" :type "function"
                               :function {:name "f" :arguments "{}"}}]}]
          diag (mi/tool-pair-diagnosis msgs)]
      (is (:balanced? diag))
      (is (= 0 (:tool-call-ids diag)))
      (is (empty? (:dangling-calls diag)))
      (is (= (vec msgs) (mi/normalize msgs)))))

  (testing "the same ids on an assistant turn ARE counted"
    (let [msgs [(assistant "x" "real")]]
      (is (= 1 (:tool-call-ids (mi/tool-pair-diagnosis msgs))))
      (is (= ["real"] (:dangling-calls (mi/tool-pair-diagnosis msgs)))))))

(deftest normalize-is-idempotent-under-duplicate-call-ids
  (testing "one synthetic result per DECLARED call, not per distinct id"
    (let [msgs [{:role "assistant" :content "c"
                 :tool_calls [{:id "dup" :type "function" :function {:name "f" :arguments "{}"}}
                              {:id "dup" :type "function" :function {:name "g" :arguments "{}"}}]}]
          once (mi/normalize msgs)]
      (is (= 2 (count (filter #(= "tool" (:role %)) once))))
      (testing "and re-normalizing changes nothing — the documented fixpoint"
        (is (= once (mi/normalize once)))
        (is (mi/valid? once)))))

  (testing "a real result closes exactly one of the duplicates"
    (let [msgs [{:role "assistant" :content "c"
                 :tool_calls [{:id "dup" :type "function" :function {:name "f" :arguments "{}"}}
                              {:id "dup" :type "function" :function {:name "g" :arguments "{}"}}]}
                (tool-result "dup" "answered")]
          out  (mi/normalize msgs)]
      (is (= 2 (count (filter #(= "tool" (:role %)) out))))
      (is (= out (mi/normalize out))))))
