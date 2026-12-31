(ns hive-agent.loop.bb-agentic-pure-test
  "The L1 calculations stratum of the agentic loop adapter.

   These functions decide how a run ENDS — what session state it lands in and
   what the swarm is told. Both mappings used to be a `case` with a fallthrough
   default of :session/done / :completed, so an outcome variant nobody had
   mapped would silently report SUCCESS. The maps are now explicit, their
   domains are asserted against the ADT registry, and the runtime fallback
   resolves to an error rather than a success.

   The totality tests are the load-bearing ones: adding a variant to
   LoopOutcome fails this suite until someone decides how that outcome ends a
   session. That is OCP with a tripwire — extension is allowed, silent
   extension is not."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.outcomes]
            [hive-dsl.adt :as adt]))

;; =============================================================================
;; Totality — the tripwire
;; =============================================================================

(deftest outcome-mapping-is-total
  (testing "every registered LoopOutcome variant has an explicit session mapping"
    (is (= (adt/type-variants :LoopOutcome)
           (set (keys bba/outcome->session)))
        (str "LoopOutcome variants and outcome->session have diverged. "
             "A new outcome must be given a session state explicitly — it must "
             "not inherit :session/done by default."))))

(deftest no-unknown-outcome-is-ever-reported-as-success
  (testing "an unmapped variant lands on errored, not done"
    (is (= :session/errored (bba/outcome->session-kw :outcome/invented-tomorrow)))
    (is (= :session/errored (bba/outcome->session-kw nil)))))

(deftest known-mappings-are-unchanged
  (testing "the behaviour callers already depend on is preserved exactly"
    (is (= :session/done     (bba/outcome->session-kw :outcome/completed)))
    (is (= :session/aborted  (bba/outcome->session-kw :outcome/aborted)))
    (is (= :session/errored  (bba/outcome->session-kw :outcome/error)))
    (is (= :session/done     (bba/outcome->session-kw :outcome/max-turns)))
    (is (= :session/done     (bba/outcome->session-kw :outcome/constraint-hit)))
    (is (= :session/done     (bba/outcome->session-kw :outcome/repeat-break)))
    (is (= :session/errored  (bba/outcome->session-kw :outcome/empty-reply)))))

;; =============================================================================
;; classify-response — the turn decision
;; =============================================================================

(deftest classify-response-precedence
  (testing "an error wins over tool calls, which win over text"
    (is (= :turn/error (:adt/variant (bba/classify-response
                                      {:error "boom" :tool_calls [{:id "t"}] :content "hi"}))))
    (is (= :turn/tool-call (:adt/variant (bba/classify-response
                                          {:tool_calls [{:id "t"}] :content "hi"}))))
    (is (= :turn/text (:adt/variant (bba/classify-response {:content "hi"})))))

  (testing "an empty tool_calls vector is not a tool-call turn"
    (is (= :turn/text (:adt/variant (bba/classify-response {:tool_calls [] :content "hi"})))))

  (testing "a response with nothing in it is an empty turn, not a text turn"
    (is (= :turn/empty (:adt/variant (bba/classify-response {}))))
    (is (= :turn/empty (:adt/variant (bba/classify-response {:content "  \n"}))))
    (is (= :turn/empty (:adt/variant (bba/classify-response {:content "" :reasoning "hmm"}))))))

(defspec classify-response-is-total 200
  (prop/for-all [resp (gen/map (gen/elements [:error :tool_calls :content :usage])
                               (gen/one-of [gen/string-alphanumeric
                                            (gen/return nil)
                                            (gen/vector (gen/hash-map :id gen/string-alphanumeric) 0 2)]))]
    (contains? #{:turn/error :turn/tool-call :turn/text :turn/empty :turn/truncated}
               (:adt/variant (bba/classify-response resp)))))

;; =============================================================================
;; Projections
;; =============================================================================

(deftest kernel-opts-projects-only-what-the-kernel-reads
  (testing "config is narrowed to the kernel's accepted keys"
    (is (= {:task "t" :max-turns 5}
           (bba/kernel-opts {:task "t" :max-turns 5 :agent-id "a" :model "m" :secret "s"}))))
  (testing "an empty config projects to an empty map, not nil"
    (is (= {} (bba/kernel-opts {})))))

(deftest enrich-result-fills-the-collect-shape
  (testing "counters default to 0 rather than nil"
    (let [out (bba/enrich-result {:adt/variant :outcome/completed} {})]
      (is (= :outcome/completed (:outcome-variant out)))
      (is (= 0 (:turns out)))
      (is (= 0 (:tool-calls-made out)))))

  (testing "existing counters are preserved"
    (let [out (bba/enrich-result {:adt/variant :outcome/error}
                                 {:turns 7 :tool-calls-made 3 :result "r"})]
      (is (= 7 (:turns out)))
      (is (= 3 (:tool-calls-made out)))
      (is (= "r" (:result out))))))

(defspec enrich-result-always-carries-the-triple 100
  (prop/for-all [variant (gen/elements (vec (adt/type-variants :LoopOutcome)))
                 turns   (gen/one-of [gen/nat (gen/return nil)])]
    (let [out (bba/enrich-result {:adt/variant variant}
                                 (cond-> {} turns (assoc :turns turns)))]
      (and (= variant (:outcome-variant out))
           (int? (:turns out))
           (int? (:tool-calls-made out))))))

;; =============================================================================
;; Rendering — every turn shout goes through here
;; =============================================================================

(defspec render-progress-never-throws-and-names-the-turn 150
  (prop/for-all [turn-no gen/nat
                 resp    (gen/one-of
                          [(gen/return {:error "boom"})
                           (gen/return {:tool_calls [{:id "t1" :function {:name "bash"}}]})
                           (gen/return {:content "plain"})
                           (gen/return {})])]
    (let [s (bba/render-progress (bba/classify-response resp) resp turn-no)]
      (and (string? s)
           (str/includes? s (str "turn " turn-no))))))
