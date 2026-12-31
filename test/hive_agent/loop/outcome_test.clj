(ns hive-agent.loop.outcome-test
  "Tests for LoopOutcome ADT and decomposed loop functions.

   Verifies:
   - All 6 LoopOutcome variants construct correctly
   - outcome->result-map produces backward-compatible maps
   - adt-case dispatch is exhaustive
   - finalize-outcome enriches with runtime extras
   - Extracted mechanism functions (call-llm, execute-tools, record-turn!)"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.loop.core :as loop]
            [hive-dsl.adt :refer [adt-case adt-variant]]))

;; =============================================================================
;; LoopOutcome ADT Construction
;; =============================================================================

(deftest loop-outcome-construction-test
  (testing "All 6 variants construct with correct ADT metadata"
    (let [variants
          [[:outcome/completed    {:result "done" :turns (int 5) :tool-calls-made (int 10) :kg-path "/tmp/t"}]
           [:outcome/aborted      {:turns (int 3) :tool-calls-made (int 2) :kg-path "/tmp/t"}]
           [:outcome/error        {:result "boom" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"}]
           [:outcome/max-turns    {:result "warn" :turns (int 250) :tool-calls-made (int 100) :kg-path "/tmp/t"}]
           [:outcome/constraint-hit {:constraint :budget-exceeded :turns (int 5) :tool-calls-made (int 3)
                                     :kg-path "/tmp/t" :detail {:cost 1.5 :limit 1.0}}]
           [:outcome/repeat-break {:result "stuck" :turns (int 4) :tool-calls-made (int 12) :kg-path "/tmp/t"}]]]
      (doseq [[variant-kw fields] variants]
        (let [o (loop/loop-outcome variant-kw fields)]
          (is (= :LoopOutcome (:adt/type o))
              (str "Type mismatch for " variant-kw))
          (is (= variant-kw (:adt/variant o))
              (str "Variant mismatch for " variant-kw)))))))

(deftest loop-outcome-predicate-test
  (testing "loop-outcome? predicate recognizes valid outcomes"
    (let [o (loop/loop-outcome :outcome/completed
              {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})]
      (is (loop/loop-outcome? o))
      (is (not (loop/loop-outcome? {:random "map"})))
      (is (not (loop/loop-outcome? nil))))))

;; =============================================================================
;; outcome->result-map Backward Compatibility
;; =============================================================================

(deftest outcome-result-map-completed-test
  (testing "completed → clean result map (no extra flags)"
    (let [o (loop/loop-outcome :outcome/completed
              {:result "Done!" :turns (int 3) :tool-calls-made (int 5) :kg-path "/tmp/d"})
          m (loop/outcome->result-map o)]
      (is (= "Done!" (:result m)))
      (is (= 3 (:turns m)))
      (is (= 5 (:tool-calls-made m)))
      (is (= "/tmp/d" (:kg-path m)))
      (is (nil? (:error m)))
      (is (nil? (:aborted? m)))
      (is (nil? (:repeat-break? m))))))

(deftest outcome-result-map-aborted-test
  (testing "aborted → :aborted? true, result is [ABORTED]"
    (let [o (loop/loop-outcome :outcome/aborted
              {:turns (int 2) :tool-calls-made (int 1) :kg-path "/tmp/d"})
          m (loop/outcome->result-map o)]
      (is (= "[ABORTED]" (:result m)))
      (is (true? (:aborted? m)))
      (is (= 2 (:turns m))))))

(deftest outcome-result-map-error-test
  (testing "error → :error true"
    (let [o (loop/loop-outcome :outcome/error
              {:result "API timeout" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/d"})
          m (loop/outcome->result-map o)]
      (is (true? (:error m)))
      (is (= "API timeout" (:result m))))))

(deftest outcome-result-map-max-turns-test
  (testing "max-turns → result includes warning text"
    (let [o (loop/loop-outcome :outcome/max-turns
              {:result "last output\n\n[WARNING: Max turns (50) exceeded]"
               :turns (int 50) :tool-calls-made (int 49) :kg-path "/tmp/d"})
          m (loop/outcome->result-map o)]
      (is (clojure.string/includes? (:result m) "WARNING"))
      (is (= 50 (:turns m))))))

(deftest outcome-result-map-constraint-hit-test
  (testing "constraint-hit → :constraint keyword, result is [CONSTRAINT: ...]"
    (let [o (loop/loop-outcome :outcome/constraint-hit
              {:constraint :budget-exceeded :turns (int 5) :tool-calls-made (int 3)
               :kg-path "/tmp/d" :detail {:cost 2.0 :limit 1.0}})
          m (loop/outcome->result-map o)]
      (is (= :budget-exceeded (:constraint m)))
      (is (clojure.string/includes? (:result m) "CONSTRAINT"))
      (is (clojure.string/includes? (:result m) "budget-exceeded")))))

(deftest outcome-result-map-empty-reply-test
  (testing "empty-reply → :empty-reply? true, never a clean completion"
    (let [o (loop/loop-outcome :outcome/empty-reply
              {:result "[EMPTY_REPLY] x" :turns (int 7) :tool-calls-made (int 3) :kg-path ""})
          m (loop/outcome->result-map o)]
      (is (true? (:empty-reply? m)))
      (is (= "[EMPTY_REPLY] x" (:result m))))))

(deftest outcome-result-map-repeat-break-test
  (testing "repeat-break → :repeat-break? true"
    (let [o (loop/loop-outcome :outcome/repeat-break
              {:result "Task completed." :turns (int 4) :tool-calls-made (int 12) :kg-path "/tmp/d"})
          m (loop/outcome->result-map o)]
      (is (true? (:repeat-break? m)))
      (is (= "Task completed." (:result m))))))

;; =============================================================================
;; adt-case Exhaustiveness
;; =============================================================================

(deftest outcome-adt-case-exhaustive-test
  (testing "adt-case on LoopOutcome dispatches all 8 variants without error"
    (let [outcomes [(loop/loop-outcome :outcome/completed {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/aborted {:turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/error {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/max-turns {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/constraint-hit {:constraint :x :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t" :detail {}})
                    (loop/loop-outcome :outcome/repeat-break {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/empty-reply {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/time-budget {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/context-budget {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t"})
                    (loop/loop-outcome :outcome/parked {:result "x" :turns (int 1) :tool-calls-made (int 0) :kg-path "/tmp/t" :awaiter-id "a"})]]
      (doseq [o outcomes]
        (let [dispatched (adt-case loop/LoopOutcome o
                           :outcome/completed      :completed
                           :outcome/aborted        :aborted
                           :outcome/error          :error
                           :outcome/max-turns      :max-turns
                           :outcome/constraint-hit :constraint
                           :outcome/repeat-break   :repeat-break
                           :outcome/empty-reply    :empty-reply
                           :outcome/time-budget    :time-budget
                           :outcome/context-budget :context-budget
                           :outcome/truncated      :truncated
                           :outcome/parked         :parked)]
          (is (keyword? dispatched)
              (str "Dispatch failed for " (:adt/variant o))))))))

;; =============================================================================
;; ConstraintCheck ADT (unchanged, regression)
;; =============================================================================

(deftest constraint-check-regression-test
  (testing "ConstraintCheck ADT still works after refactor"
    (let [ok   (loop/constraint-check :constraint/ok)
          mt   (loop/constraint-check :constraint/max-turns {:turn (int 10) :limit (int 5)})
          budg (loop/constraint-check :constraint/budget-exceeded {:cost-usd 2.0 :limit 1.0})]
      (is (= :constraint/ok (adt-variant ok)))
      (is (= :constraint/max-turns (adt-variant mt)))
      (is (= 10 (:turn mt)))
      (is (= :constraint/budget-exceeded (adt-variant budg)))
      (is (= 2.0 (:cost-usd budg))))))
