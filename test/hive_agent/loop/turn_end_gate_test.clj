(ns hive-agent.loop.turn-end-gate-test
  "The bb-ling turn-end gate: a ling that would
   end on a question is reminded once, through a stub gate and a stub guard
   seam. No with-redefs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bb-agentic]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.tools.guard-gate :as guard-gate]))

(defn- scripted
  "llm-fn answering `replies` in order (then the last forever), recording the
   notices each call was handed in `seen`."
  [seen replies]
  (let [n (atom 0)]
    (fn [_ctx state]
      (swap! seen conj (:budget/notices state))
      (let [i (min (dec (count replies)) @n)]
        (swap! n inc)
        (nth replies i)))))

(def ask-reply
  {:tool_calls [{:id "t1" :function {:name "swarm"
                                     :arguments "{\"command\":\"hivemind ask\"}"}}]})

(def question {:content "Branch is green.\n\nShould I land it or wait?"})

(defn- question-gate
  "A gate that reminds when the final text ends on `?` and no call was a swarm
   ask; records every turn it was shown."
  [shown]
  (fn [turn]
    (swap! shown conj turn)
    (when (and (str/ends-with? (str (:final-text turn)) "?")
               (not-any? #(re-find #"hivemind ask" (str (get-in % [:input :raw])))
                         (:tool-calls turn)))
      "raise a hivemind ask")))

(deftest a-question-at-turn-end-is-reminded-once
  (let [seen (atom []) shown (atom [])
        out  (bb-ling/run-bb-ling {:task "land feat/x" :llm-fn (scripted seen [question])
                                   :turn-end-gate (question-gate shown)})]
    (is (= :outcome/completed (:adt/variant out)) "the second completion ends the run")
    (is (= 2 (count @seen)) "one extra call, never more")
    (is (= [{:role "user" :content "raise a hivemind ask"}] (second @seen))
        "the reminder reaches the model as a user message")
    (is (= 1 (count @shown)) "the gate is asked once per run")
    (is (= "land feat/x" (:prompt (first @shown))))))

(deftest a-turn-that-raised-an-ask-is-not-reminded
  (let [seen (atom []) shown (atom [])
        out  (bb-ling/run-bb-ling {:task "t" :llm-fn (scripted seen [ask-reply question])
                                   :turn-end-gate (question-gate shown)})]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= 2 (count @seen)))
    (is (= "swarm" (:name (first (:tool-calls (first @shown))))))
    (is (str/includes? (get-in (first @shown) [:tool-calls 0 :input :raw]) "hivemind ask"))))

(deftest no-gate-or-a-silent-or-broken-gate-changes-nothing
  (doseq [gate [nil (constantly nil) (constantly "  ") (fn [_] (throw (ex-info "down" {})))]]
    (let [seen (atom [])
          out  (bb-ling/run-bb-ling (cond-> {:task "t" :llm-fn (scripted seen [question])}
                                      gate (assoc :turn-end-gate gate)))]
      (is (= :outcome/completed (:adt/variant out)))
      (is (= 1 (count @seen)) (pr-str gate)))))

(deftest record-calls-keeps-the-newest
  (let [resp  (fn [i] {:tool_calls [{:function {:name (str "f" i) :arguments {:a i}}}]})
        calls (reduce bb-ling/record-calls [] (map resp (range 100)))]
    (is (= bb-ling/max-recorded-calls (count calls)))
    (is (= {:name "f99" :input {:a 99}} (peek calls))))
  (is (= [] (bb-ling/record-calls [] {:content "text"}))))

;;; --- host wiring: the guard seam at :stop -----------------------------------

(deftest the-seam-gate-hands-the-turn-as-an-mcp-stop
  (let [asked  (atom nil)
        decide (fn [harness raw]
                 (reset! asked [harness raw])
                 {:guard/verdict :warn :guard/reason "raise a hivemind ask"
                  :guard/rule-id :guard/question-at-stop-use-ask})
        gate   (guard-gate/turn-end-gate decide {:agent-id "ling-1" :cwd "/w"})
        turn   {:final-text "Should I?" :tool-calls [] :prompt "do x"}
        text   (gate turn)]
    (is (= [:mcp {:phase :stop :turn turn :agent-id "ling-1" :caller-id "ling-1" :cwd "/w"}] @asked))
    (is (str/includes? text "raise a hivemind ask"))
    (is (str/includes? text ":guard/question-at-stop-use-ask")))
  (testing "an allow, a throwing seam and no seam are no reminder"
    (is (nil? ((guard-gate/turn-end-gate (fn [_ _] {:guard/verdict :allow}) {}) {})))
    (is (nil? ((guard-gate/turn-end-gate (fn [_ _] (throw (Exception. "x"))) {}) {})))
    (is (nil? (guard-gate/turn-end-gate nil {})))))

(deftest a-spawn-config-can-name-or-disable-the-gate
  (let [g (constantly "x")]
    (is (identical? g (bb-agentic/resolve-turn-end-gate {:turn-end-gate g})))
    (is (nil? (bb-agentic/resolve-turn-end-gate {:turn-end-gate nil})))
    (is (contains? (bb-agentic/kernel-opts {:turn-end-gate g}) :turn-end-gate))))
