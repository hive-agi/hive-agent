;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.vitals-test
  "The turn lease is judged by VITALS, not by a number: a run doing distinct
   work is granted more (and its lease grows past the old cap), a run
   repeating itself is denied or put to the hivemind, and hiveminds can pass
   the question between them. Pure, no network, no parking."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.hivemind-judge :as hj]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.loop.vitals :as vitals]))

;; =============================================================================
;; Fixtures: responses as the kernels see them
;; =============================================================================

(defn- response
  "An assistant response making one call to `tool` with `args`, its result
   attached as the llm-fn attaches it. `fail?` makes the result a failure."
  [i tool args fail?]
  (let [id (str "c" i)]
    (rb/with-tool-results
     {:role "assistant" :content ""
      :tool_calls [{:id id :function {:name tool :arguments args}}]}
     [{:role "tool" :tool_call_id id :content (if fail? "Error: boom" "ok")}])))

(defn- log-of [responses]
  (reduce vitals/step vitals/empty-log responses))

(def live-log
  (log-of (for [i (range 10)]
            (response i (if (even? i) "read_file" "write_file") (str "{\"path\":\"f" i "\"}") false))))

(def looping-log
  (log-of (for [i (range 10)] (response i "bash" "{\"command\":\"make\"}" true))))

(defn- exhausted [log budget]
  {:source :exhausted :turns (:initial budget) :reason "kernel: the granted turns are used up"
   :vitals (vitals/read-vitals log (budget/vitals-window budget))})

;; =============================================================================
;; L1: vitals
;; =============================================================================

(deftest records-and-measures
  (let [m (vitals/measure live-log)]
    (is (= 10 (:turns m)))
    (is (= 10 (:calls m)))
    (is (= 10 (:distinct m)))
    (is (= 5 (:writes m)) "write_file reads as a write")
    (is (zero? (:failed m))))
  (let [m (vitals/measure looping-log)]
    (is (= 1 (:distinct m)))
    (is (= 10 (:top-count m)))
    (is (= 1.0 (:failure-rate m)))))

(deftest from-messages-matches-the-fold
  (let [msgs (mapcat (fn [r] (cons (with-meta r nil) (rb/tool-results r)))
                     (for [i (range 6)] (response i "bash" "{}" (odd? i))))]
    (is (= (vitals/measure (log-of (for [i (range 6)] (response i "bash" "{}" (odd? i)))))
           (vitals/measure (vitals/from-messages msgs)))
        "loop.core rebuilds from messages what bb-ling folds over responses")))

(deftest diagnose-states
  (is (= :vitals/live (get-in (vitals/read-vitals live-log 50) [:diagnosis :state])))
  (let [d (:diagnosis (vitals/read-vitals looping-log 50))]
    (is (= :vitals/stuck (:state d)))
    (is (some #(re-find #"bash x10" %) (:reasons d)) "the diagnosis names the loop"))
  (is (= :vitals/unclear (get-in (vitals/read-vitals (take 2 live-log) 50) [:diagnosis :state]))
      "too few turns to read")
  (is (= :vitals/stuck (get-in (vitals/read-vitals (log-of [(dissoc (response 0 "x" "{}" false) :tool_calls)
                                                            {:role "assistant" :content "hm"}
                                                            {:role "assistant" :content "hm"}
                                                            {:role "assistant" :content "hm"}
                                                            {:role "assistant" :content "hm"}])
                                                   50)
                               [:diagnosis :state]))
      "five turns with no tool calls is not progress"))

(deftest log-is-bounded
  (is (= vitals/max-log (count (log-of (for [i (range (+ 10 vitals/max-log))] (response i "t" "{}" false))))))
  (is (= 3 (count (vitals/window live-log 3)))))

;; =============================================================================
;; The :vitals judge
;; =============================================================================

(deftest vitals-is-the-default-judge
  (is (= :vitals (:judge (budget/initial {}))))
  (is (= 1000 (:ceiling (budget/initial {}))) "twenty leases of 50"))

(deftest live-run-is-extended
  (let [b (budget/mark-used (budget/initial {:max-turns 10}) 10)
        v (budget/adjudicate b (exhausted live-log b))]
    (is (= :verdict/granted (:adt/variant v)))
    (is (= 10 (:turns v)))
    (is (= :vitals (:judge v)))
    (is (re-find #"progressing" (:rationale v)))))

(deftest live-run-grows-the-lease-past-the-old-cap
  (testing "hard cap reached: a live run's lease grows, up to the ceiling"
    (let [b (-> (budget/initial {:max-turns 10 :hard-cap 10 :ceiling 25}) (budget/mark-used 10))
          r (exhausted live-log b)
          v (budget/adjudicate b r)
          a (budget/record b r v)]
      (is (= :verdict/granted (:adt/variant v)))
      (is (= 20 (:hard-cap a)) "cap grown to fit the grant")
      (is (= 20 (budget/limit a)))
      (let [r2 (exhausted live-log (budget/mark-used a 20))
            a2 (budget/record a r2 (budget/adjudicate (budget/mark-used a 20) r2))]
        (is (= 25 (budget/limit a2)) "the second growth stops at the ceiling")
        (let [v3 (budget/adjudicate (budget/mark-used a2 25) (exhausted live-log a2))]
          (is (= :verdict/denied (:adt/variant v3)))
          (is (re-find #"ceiling" (:rationale v3)))))))
  (testing "extensions spent: a live run gets one more"
    (let [b (-> (budget/initial {:max-turns 10 :max-extensions 0}) (budget/mark-used 10))
          r (exhausted live-log b)
          a (budget/record b r (budget/adjudicate b r))]
      (is (= 20 (budget/limit a)))
      (is (= 1 (:max-extensions a)))))
  (testing "no ceiling: growth is unbounded"
    (let [b (-> (budget/initial {:max-turns 10 :hard-cap 10 :ceiling nil}) (budget/mark-used 10))
          r (exhausted live-log b)]
      (is (= 20 (budget/limit (budget/record b r (budget/adjudicate b r))))))))

(deftest stuck-run-is-not-extended
  (let [b (budget/mark-used (budget/initial {:max-turns 10}) 10)
        v (budget/adjudicate b (exhausted looping-log b))]
    (is (= :verdict/denied (:adt/variant v)))
    (is (re-find #"not progressing" (:rationale v)))
    (is (re-find #"bash" (:rationale v)) "the rationale names what it was stuck on")))

(deftest stuck-run-escalates-on-a-ladder
  (let [b (budget/mark-used (budget/initial {:max-turns 10 :model "cheap" :escalation-ladder ["cheap" "strong"]}) 10)
        v (budget/adjudicate b (exhausted looping-log b))]
    (is (= :verdict/escalate (:adt/variant v)))
    (is (= "strong" (:model v)))))

(deftest unclear-or-unread-runs-get-the-policy-answer
  (let [b (budget/mark-used (budget/initial {:max-turns 10}) 10)]
    (is (= :verdict/denied (:adt/variant (budget/adjudicate b (exhausted (take 2 live-log) b))))
        "unclear, no hivemind: the policy chain denies an unasked extension")
    (is (= :verdict/granted (:adt/variant (budget/adjudicate b {:source :agent :turns 5 :reason "two files left"}))))
    "a request without vitals (request_turns) is answered as before"))

(deftest stuck-run-goes-to-the-hivemind
  (let [asked (atom [])
        b     (-> (budget/initial {:max-turns 10 :ask-fn (fn [env] (swap! asked conj env))
                                   :ask-timeout-ms 50})
                  (budget/mark-used 10))]
    (budget/adjudicate b (exhausted looping-log b))
    (is (= 1 (count @asked)) "the question went to the swarm")
    (is (re-find #"Vitals: stuck" (:question (first @asked))))
    (is (re-find #"respawn" (:question (first @asked))) "the answer grammar offers respawn")
    (is (= :verdict/denied (:adt/variant (budget/adjudicate b (exhausted looping-log b))))
        "silence is a denial")))

(deftest a-short-run-never-parks-on-the-hivemind
  (let [asked (atom 0)
        b     (-> (budget/initial {:max-turns 2 :ask-fn (fn [_] (swap! asked inc))
                                   :ask-timeout-ms 50})
                  (budget/mark-used 2))
        v     (budget/adjudicate b (exhausted (take 2 live-log) b))]
    (is (zero? @asked) "too few turns to read: no coordinator is asked, no park")
    (is (= :verdict/denied (:adt/variant v)) "the policy answer, as before vitals")))

;; =============================================================================
;; Hivemind verbs and the hivemind chain
;; =============================================================================

(deftest new-verbs-parse
  (is (= :deny (:decision (hj/parse-answer "kill -- it is looping"))))
  (is (= :respawn (:decision (hj/parse-answer "respawn"))))
  (is (= {:decision :defer :to "coordinator:abc"}
         (select-keys (hj/parse-answer "defer coordinator:abc -- they own this lane") [:decision :to])))
  (is (= "coordinator:abc" (:to (hj/parse-answer {:decision "defer" :to "coordinator:abc"})))))

(deftest respawn-is-an-escalation-onto-the-same-model
  (let [b (budget/initial {:max-turns 10 :model "m1"})]
    (let [v (hj/answer->verdict b {:turns 10} {:decision :respawn :rationale "fresh context"})]
      (is (= :verdict/escalate (:adt/variant v)))
      (is (= "m1" (:model v))))
    (is (= :verdict/denied
           (:adt/variant (hj/answer->verdict (budget/initial {}) {:turns 10} {:decision :respawn :rationale ""}))))))

(deftest hiveminds-pass-the-question-along
  (let [b       (budget/initial {:max-turns 10 :judge-to ["coordinator:a" "coordinator:b"]})
        answers {"coordinator:a" nil                                   ; silent
                 "coordinator:b" {:decision :defer :to "coordinator:c"} ; hands it on
                 "coordinator:c" {:decision :grant :turns 7}}
        seen    (atom [])
        ask     (fn [_ req to] (swap! seen conj [to (:deferred-by req)]) (get answers to))
        out     (hj/consult b {:turns 10} ask)]
    (is (= "coordinator:c" (:by out)))
    (is (= 7 (get-in out [:parsed :turns])))
    (is (= [["coordinator:a" nil]
            ["coordinator:b" ["coordinator:a"]]
            ["coordinator:c" ["coordinator:a" "coordinator:b"]]]
           @seen)
        "each peer reads who passed the question to it")))

(deftest a-deferral-loop-ends
  (let [b   (budget/initial {:judge-to ["coordinator:a"]})
        ask (fn [_ _ to] {:decision :defer :to (if (= to "coordinator:a") "coordinator:b" "coordinator:a")})
        out (hj/consult b {} ask)]
    (is (nil? (:parsed out)))
    (is (= ["coordinator:a" "coordinator:b"] (:visited out)) "a bounce back to an asked hivemind is skipped")))

(deftest judges-normalizes-judge-to
  (is (= ["coordinator"] (hj/judges {})))
  (is (= ["x"] (hj/judges {:judge-to "x"})))
  (is (= ["x" "y"] (hj/judges {:judge-to ["x" "y" "x" ""]}))))
