;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.budget-test
  "The turn budget is a LEASE: one value both kernels read, extended by a
   judge on request (the model's request_turns tool, the kernel at
   exhaustion, constrain!), with one wrap-up turn when finally denied so the
   report is never lost. Every claim here is measured on the real kernel with
   a scripted llm-fn; no network."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.budget :as budget]
            [hive-agent.tools.bridge :as bridge]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.budget.hivemind-judge :as hivemind-judge]
            [hive-agent.swarm.hivemind.conversation :as conv]
            [clojure.string :as str]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.test-support.ungated :as ungated]))

;; =============================================================================
;; L1: the value and the policy judge
;; =============================================================================

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(deftest initial-and-arithmetic
  (let [b (budget/initial {:max-turns 10})]
    (is (= 10 (budget/limit b)))
    (is (= 40 (:hard-cap b)) "default hard cap is four leases")
    (is (= 10 (budget/remaining b)))
    (is (not (budget/exhausted? b 9)))
    (is (budget/exhausted? b 10))
    (is (= 30 (budget/headroom b)))
    (is (= 3 (budget/extensions-left b)))
    (is (true? (:wrap-up? b)))
    (is (= 7 (:used (budget/mark-used (budget/mark-used b 7) 3))) "used is monotonic"))
  (is (nil? (:hard-cap (budget/initial {:max-turns 10 :hard-cap nil}))) "explicit nil = unbounded")
  (is (nil? (budget/headroom (budget/initial {:hard-cap nil}))))
  (is (= :llm (:judge (budget/initial {:judge :llm}))))
  (is (= "m" (:judge-model (budget/initial {:judge-model "m"}))) "judge keys ride along"))

(defn- req [& {:as m}]
  (merge {:source :agent :turns 5 :reason "two files left, then verify"} m))

(deftest policy-judge-rules
  (let [b (budget/initial {:max-turns 10 :max-extensions 2})]
    (testing "a reasoned agent request is granted as asked"
      (let [v (budget/adjudicate b (req))]
        (is (= :verdict/granted (:adt/variant v)))
        (is (= 5 (:turns v)))
        (is (= :policy (:judge v)))))
    (testing "an exhausted-source request is denied: policy never extends unasked"
      (is (= :verdict/denied (:adt/variant (budget/adjudicate b (req :source :exhausted))))))
    (testing "a blank reason is denied"
      (is (= :verdict/denied (:adt/variant (budget/adjudicate b (req :reason "  "))))))
    (testing "grants are clamped to the hard cap and say so"
      (let [v (budget/adjudicate b (req :turns 500))]
        (is (= 30 (:turns v)))
        (is (re-find #"clamped" (:rationale v)))))
    (testing "the extension limit denies the request after it"
      (let [once  (budget/record b (req) (budget/adjudicate b (req)))
            twice (budget/record once (req) (budget/adjudicate once (req)))]
        (is (= 20 (budget/limit twice)))
        (is (= 0 (budget/extensions-left twice)))
        (is (= :verdict/denied (:adt/variant (budget/adjudicate twice (req)))))))
    (testing "a budget at its hard cap denies"
      (is (= :verdict/denied (:adt/variant (budget/adjudicate (assoc b :granted 40) (req))))))))

(deftest record-keeps-the-whole-history
  (let [b   (budget/initial {:max-turns 10})
        b1  (budget/record b (req :turn 4) (budget/adjudicate b (req)))
        b2  (budget/record b1 (req :reason "" :turn 9) (budget/adjudicate b1 (req :reason "")))
        ext (:extensions b2)]
    (is (= 15 (budget/limit b2)))
    (is (= 2 (count ext)) "denials are recorded too")
    (is (= [:verdict/granted :verdict/denied] (mapv :verdict ext)))
    (is (= [5 0] (mapv :granted ext)))
    (is (= [4 9] (mapv :turn ext)))
    (is (= {:initial 10 :granted 15 :used 0 :hard-cap 40 :model nil :escalate-to nil}
           (dissoc (budget/summary b2) :extensions))
        "a run that was never escalated carries :escalate-to nil, so its
         presence is the whole signal a spawner needs")))

(deftest a-grant-is-told-by-what-it-gave
  (let [timed (assoc (budget/initial {:max-turns 10}) :time (tb/lease 1000 600000) :clock-fn (constantly 1000))
        told  (fn [b request]
                (let [{:keys [budget verdict]} (budget/request! (atom b) (merge {:source :external :reason "ok"} request))]
                  (budget/render-verdict budget verdict)))]
    (is (str/starts-with? (told timed {:minutes 5})
                          "Wall clock extended by 5 min: ok. You now have 10 turns left of 10")
        "minutes alone name no turns")
    (is (str/starts-with? (told timed {:turns 3 :minutes 5})
                          "Wall clock extended by 5 min. Turn budget extended by 3: ok."))
    (is (str/starts-with? (told timed {:turns 3}) "Turn budget extended by 3: ok."))
    (is (str/starts-with? (told (dissoc timed :time) {:turns 3 :minutes 5}) "Turn budget extended by 3: ok.")
        "a run without a clock got no minutes")
    (testing "the history says what was asked for and what was given"
      (is (= [{:turns 0 :granted 0 :minutes-asked 5 :minutes 5}]
             (map #(select-keys % [:turns :granted :minutes-asked :minutes])
                  (:extensions (:budget (budget/request! (atom timed) {:source :external :turns 0 :minutes 5})))))))))

(deftest an-fn-judge-is-open-for-extension
  (let [grant (fn [_ _] (budget/budget-verdict :verdict/granted
                                               {:turns 7 :rationale "progress visible" :judge :fn}))
        b     (budget/initial {:max-turns 10 :judge grant})]
    (is (= 7 (:turns (budget/adjudicate b {:source :exhausted :turns 10 :reason ""}))))))

(deftest a-broken-or-unknown-judge-never-kills-the-run
  (testing "a judge that throws is answered by policy, and the rationale says so"
    (let [b* (atom (budget/initial {:max-turns 10 :judge (fn [_ _] (throw (ex-info "judge down" {})))}))
          {:keys [verdict budget]} (budget/request! b* {:source :agent :turns 5 :reason "x"})]
      (is (= :verdict/granted (:adt/variant verdict)))
      (is (re-find #"threw" (:rationale verdict)))
      (is (= 15 (budget/limit budget)))
      (is (= 1 (count (:extensions budget))))))
  (testing "a judge that answers garbage is answered by policy"
    (let [b* (atom (budget/initial {:max-turns 10 :judge (fn [_ _] {:nonsense true})}))
          v  (:verdict (budget/request! b* {:source :agent :turns 5 :reason "x"}))]
      (is (= :verdict/granted (:adt/variant v)))
      (is (re-find #"no verdict" (:rationale v)))))
  (testing "an unregistered judge key falls to the default method (policy)"
    (let [b* (atom (budget/initial {:max-turns 10 :judge :not-loaded-here}))]
      (is (= :verdict/granted
             (:adt/variant (:verdict (budget/request! b* {:source :agent :turns 1 :reason "x"}))))))))

(deftest an-external-grant-skips-the-judge-but-not-the-cap
  (let [b* (atom (budget/initial {:max-turns 10 :judge (fn [_ _] (throw (ex-info "never asked" {})))}))
        {:keys [verdict budget]} (budget/request! b* {:source :external :turns 100})]
    (is (= :verdict/granted (:adt/variant verdict)))
    (is (= :external (:judge verdict)))
    (is (= 40 (budget/limit budget)) "clamped to the hard cap")
    (is (= 30 (:granted (first (:extensions budget)))))))

;; =============================================================================
;; The bb kernel reads the lease every iteration
;; =============================================================================

(defn- tool-call [id]
  {:tool_calls [{:id (str "t" id) :function {:name "x" :arguments "{}"}}]})

(defn- forever-tools
  "llm-fn that emits tool calls forever, records what it saw, and on turn
   `ask-at` asks for `ask-turns` more through the ctx budget, exactly as the
   request_turns tool does."
  [seen ask-at ask-turns]
  (fn [ctx state]
    (swap! seen conj (select-keys state [:turn :budget/notices :budget/final?]))
    (when (= ask-at (:turn state))
      (budget/request! (:budget ctx) {:source :agent :turns ask-turns
                                      :reason "halfway through, two files left"}))
    (tool-call (:turn state))))

(deftest kernel-without-a-budget-keeps-the-pre-lease-shape
  (let [seen (atom [])
        out  (bb-ling/run-bb-ling {:task "t" :max-turns 3
                                   :llm-fn (fn [_ s] (swap! seen conj (:turn s)) (tool-call (:turn s)))})]
    (is (= :outcome/max-turns (:adt/variant out)))
    (is (= "[MAX_TURNS]" (:result out)) "no wrap-up, no notice: the old contract")
    (is (= [0 1 2] @seen))))

(deftest an-agent-request-extends-the-run-mid-flight
  (let [b*   (atom (budget/initial {:max-turns 3 :wrap-up? false}))
        seen (atom [])
        out  (bb-ling/run-bb-ling {:task "t" :budget b* :ctx {:budget b*}
                                   :llm-fn (forever-tools seen 1 2)})]
    (is (= :outcome/max-turns (:adt/variant out)))
    (is (= 5 (:turns out)) "3 initial + 2 granted, read from the atom on the next iteration")
    (is (= [0 1 2 3 4] (mapv :turn @seen)))
    (is (= 5 (:used @b*)))
    (testing "the request is on record; the kernel's own exhaustion ask was denied by policy"
      (is (= [:agent :exhausted] (mapv :source (:extensions @b*))))
      (is (= [:verdict/granted :verdict/denied] (mapv :verdict (:extensions @b*)))))))

(deftest exhaustion-consults-the-judge-and-tells-the-model
  (let [grants (atom 1)
        judge  (fn [_ {:keys [source]}]
                 (if (and (= :exhausted source) (pos? @grants))
                   (do (swap! grants dec)
                       (budget/budget-verdict :verdict/granted
                                              {:turns 2 :rationale "progress visible" :judge :fn}))
                   (budget/budget-verdict :verdict/denied {:rationale "enough" :judge :fn})))
        b*     (atom (budget/initial {:max-turns 2 :judge judge :wrap-up? false}))
        seen   (atom [])
        out    (bb-ling/run-bb-ling {:task "t" :budget b* :llm-fn (forever-tools seen nil 0)})]
    (is (= :outcome/max-turns (:adt/variant out)))
    (is (= 4 (:turns out)) "2 + the judge's 2")
    (testing "the call right after the grant carries the notice, the next one does not"
      (let [call (nth @seen 2)]
        (is (= 2 (:turn call)))
        (is (re-find #"extended by 2" (:content (first (:budget/notices call))))))
      (is (nil? (:budget/notices (nth @seen 3)))))
    (is (= [:exhausted :exhausted] (mapv :source (:extensions @b*))))
    (is (= [:verdict/granted :verdict/denied] (mapv :verdict (:extensions @b*))))))

(deftest a-denied-exhaustion-buys-one-wrap-up-turn-and-stays-a-truncation
  (let [b*   (atom (budget/initial {:max-turns 2}))   ; policy denies unasked; wrap-up on
        seen (atom [])
        llm  (fn [_ state]
               (swap! seen conj (select-keys state [:turn :budget/final? :budget/notices]))
               (if (:budget/final? state)
                 ;; the model still emits a tool call on its last turn; only the text counts
                 (assoc (tool-call "late") :content "REPORT: did half; next step is the parser")
                 (tool-call (:turn state))))
        out  (bb-ling/run-bb-ling {:task "t" :budget b* :llm-fn llm})]
    (is (= :outcome/max-turns (:adt/variant out)) "a truncation is never reported as a completion")
    (is (= 3 (:turns out)) "2 granted + the wrap-up call")
    (is (re-find #"REPORT: did half" (:result out)))
    (is (re-find #"\[MAX_TURNS\]" (:result out)))
    (let [final (last @seen)]
      (is (true? (:budget/final? final)))
      (let [text (:content (first (:budget/notices final)))
            why  (:rationale (first (:extensions @b*)))]
        (is (string? why))
        (is (str/includes? text (str "Turn budget NOT extended: " why))
            "the final notice names WHY the lease was not extended")
        (is (str/ends-with? text budget/wrap-up-notice))))
    (is (= 3 (:used @b*)))))

;; =============================================================================
;; The provider adapter: notices join the history, the final call runs no tools
;; =============================================================================

(deftest provider-injects-notices-and-skips-tools-on-the-final-call
  (let [requests (atom [])
        provider (reify proto/ILLMProvider
                   (chat-completion [_ params]
                     (swap! requests conj params)
                     {:content "ok" :tool_calls [{:id "t1" :function {:name "x" :arguments "{}"}}]})
                   (chat-completion-stream [_ _] nil))
        executed (atom 0)
        llm-fn   (bbp/provider->llm-fn provider {:model "m"}
                                       (fn [_calls] (swap! executed inc)
                                         [{:role "tool" :tool_call_id "t1" :content "r"}]))]
    (llm-fn {} {:task "do it" :turn 0})
    (llm-fn {} {:task "do it" :turn 1 :budget/notices [(budget/notice "you have 5 more")]})
    (llm-fn {} {:task "do it" :turn 2 :budget/final? true
                :budget/notices [(budget/notice budget/wrap-up-notice)]})
    (is (= 2 @executed) "tools ran on the first two calls, not on the final one")
    (is (= "you have 5 more" (:content (last (:messages (nth @requests 1))))))
    (let [msgs (:messages (nth @requests 2))]
      (is (= budget/wrap-up-notice (:content (last msgs))))
      (is (some #(= "you have 5 more" (:content %)) msgs) "earlier notices stay in the history"))))

;; =============================================================================
;; The tool, the external grant, the spawn config
;; =============================================================================

(deftest request-turns-is-a-native-tool-over-the-context-budget
  (let [b*  (atom (budget/initial {:max-turns 10}))
        ctx (bridge/make-context {:cwd "/tmp" :agent-id "a" :budget b*})
        res (bridge/execute-tool-call
             ctx {:id "c1" :function {:name "request_turns"
                                     :arguments "{\"turns\": 4, \"reason\": \"two files left\", \"progress\": \"one done\"}"}})]
    (is (= "tool" (:role res)))
    (is (re-find #"extended by 4" (:content res)))
    (is (= 14 (budget/limit @b*)) "the tool and the kernel share the atom"))
  (testing "without a budget on the context the tool says so instead of pretending"
    (let [res (bridge/execute-tool-call
               (bridge/make-context {})
               {:id "c2" :function {:name "request_turns" :arguments "{\"turns\": 4, \"reason\": \"x\"}"}})]
      (is (re-find #"no turn budget" (:content res)))))
  (is (contains? (bridge/available-tools) "request_turns")))

(deftest constrain-is-an-external-grant
  (let [b* (atom (budget/initial {:max-turns 10}))]
    (is (true? (:applied? (bba/apply-constraints! b* {:max-turns 25}))))
    (is (= 25 (budget/limit @b*)))
    (is (= :external (:judge (first (:extensions @b*)))))
    (is (false? (:applied? (bba/apply-constraints! b* {:max-turns 5}))) "lowering is not an extension")
    (is (false? (:applied? (bba/apply-constraints! b* {:max-cost-usd 1.0}))))))

(deftest budget-from-config-reads-the-lease-spec
  (is (= 7 (budget/limit (bba/budget-from-config {:max-turns 7}))))
  (let [b (bba/budget-from-config {:max-turns 7 :turn-budget {:initial 20 :hard-cap 30 :judge :llm :max-extensions 1}})]
    (is (= 20 (budget/limit b)))
    (is (= 30 (:hard-cap b)))
    (is (= :llm (:judge b)))
    (is (= 1 (:max-extensions b)))))

(deftest a-bb-ling-that-runs-out-reports-before-it-stops
  (testing "measured on the real IAgenticLoop over an echo provider: the worker
            spends its lease on tool calls, the policy judge denies the unasked
            extension, the wrap-up turn carries its report, and the result says
            truncated with the lease attached"
    (let [tc      {:tool_calls [{:id "t" :type "function" :function {:name "nope" :arguments "{}"}}]}
          factory (bba/make-bb-loop-factory {:provider (bbp/->echo [tc tc {:content "final report: half done"}])})
          loop    (factory "ling-budget-test" {:task "t" :turn-budget {:initial 2}})]
      (agentic/start! loop {})
      (let [r (agentic/collect-response! loop {:timeout-ms 20000})]
        (is (true? (:max-turns? r)))
        (is (= 3 (:turns r)))
        (is (re-find #"final report: half done" (:result r)))
        (is (= 2 (get-in r [:budget :granted])))
        (is (= 3 (get-in r [:budget :used])))
        (is (= [:exhausted] (mapv :source (get-in r [:budget :extensions]))))
        (is (= :outcome/max-turns (:outcome-variant r)) "variant kept for the swarm")
        (is (contains? (agentic/hooks loop) :cap/constraints))))))

;; =============================================================================
;; L1: the low-water notice
;; =============================================================================

(deftest the-low-water-mark-is-a-fraction-of-the-grant-with-a-floor
  (let [b (budget/initial {:max-turns 50})]
    (is (= 13 (budget/warn-threshold b)) "integer ceiling of 25% of 50")
    (is (false? (budget/should-warn? b 36)) "14 left is not yet low")
    (is (true?  (budget/should-warn? b 37)) "13 left is")
    (is (false? (budget/should-warn? b 50))
        "exhaustion is a different branch with a different message; firing both
         on one turn would offer time left in the same breath as ending the run"))
  (testing "the floor keeps a tiny grant from warning with no room to act"
    (is (= 3 (budget/warn-threshold (budget/initial {:max-turns 4}))))
    (is (= 3 (budget/warn-threshold (budget/initial {:max-turns 2})))))
  (testing ":warn-pct moves the mark"
    (is (= 25 (budget/warn-threshold (budget/initial {:max-turns 50 :warn-pct 50}))))))

(deftest the-notice-fires-once-per-lease-and-an-extension-re-arms-it
  (let [b      (budget/initial {:max-turns 50})
        warned (budget/note-warned b)]
    (is (true? (budget/warned? warned)))
    (is (false? (budget/should-warn? warned 40)) "not twice for one grant")
    (let [extended (update warned :granted + 20)]
      (is (false? (budget/warned? extended)) "a new grant is a new lease")
      (is (= 18 (budget/warn-threshold extended)))
      (is (false? (budget/should-warn? extended 40)) "30 left is not low yet")
      (is (true?  (budget/should-warn? extended 55)) "15 left under the new lease is"))))

(deftest the-notice-says-ask-only-when-asking-could-work
  (testing "with headroom it names the tool and what a request must carry"
    (let [n (budget/warning-notice (budget/initial {:max-turns 50}) 38)]
      (is (re-find #"12 of 50 turns left" n))
      (is (re-find #"request_turns" n))))
  (testing "with the lease closed it does not invite a request no judge can grant"
    (let [closed (budget/initial {:max-turns 10 :hard-cap 10})
          n      (budget/warning-notice closed 8)]
      (is (false? (budget/extension-possible? closed)))
      (is (nil? (re-find #"request_turns" n))
          "a doomed ask costs a turn to be refused, which is worse than silence")
      (is (re-find #"reports nothing" n)))))

(deftest the-kernel-hands-the-model-the-notice-while-it-can-still-act
  (testing "measured on the real kernel: without this the request_turns tool
            cannot fire in the case it exists for, because nothing else ever
            tells the model how many turns it has left"
    (let [seen (atom [])
          llm  (fn [_ctx state]
                 (swap! seen conj (mapv :content (:budget/notices state)))
                 (if (< (:turn state) 9)
                   {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]}
                   {:content "done"}))
          b*   (atom (budget/initial {:max-turns 10 :wrap-up? false}))
          out  (bb-ling/run-bb-ling {:task "t" :llm-fn llm :budget b*})
          noticed (filterv seq @seen)]
      (is (= :outcome/completed (:adt/variant out)))
      (is (= 1 (count noticed)) "once, not every turn")
      (is (re-find #"3 of 10 turns left" (ffirst noticed)))
      (is (empty? (last @seen)) "the notice is consumed, not carried forward"))))

;; =============================================================================
;; L1: escalation to another model
;; =============================================================================

(defn- ladder-budget [& {:as over}]
  (budget/initial (merge {:max-turns 10 :model "cheap-7b"
                          :escalation-ladder ["cheap-7b" "mid-70b" "frontier"]}
                         over)))

(deftest the-ladder-is-inert-until-an-operator-configures-one
  (let [b (budget/initial {:max-turns 10})]
    (is (nil? (budget/next-model b)))
    (is (false? (budget/escalation-available? b)))
    (is (= :verdict/denied
           (:adt/variant (budget/adjudicate b {:source :exhausted :turns 10 :reason "ran out"})))
        "no ladder, so the pre-escalation behaviour stands exactly")))

(deftest running-out-escalates-but-asking-for-more-does-not
  (testing "an agent that calls request_turns has read its own transcript and
            judged the work needs more of the SAME model; that judgement is
            evidence and a grant honours it"
    (let [v (budget/adjudicate (ladder-budget) {:source :agent :turns 5 :reason "12 of 30 files"})]
      (is (= :verdict/granted (:adt/variant v)))))
  (testing "a run the kernel had to interrupt never formed a view at all,
            which is what a model out of its depth looks like from outside"
    (let [v (budget/adjudicate (ladder-budget) {:source :exhausted :turns 10 :reason "ran out"})]
      (is (= :verdict/escalate (:adt/variant v)))
      (is (= "mid-70b" (:model v))))))

(deftest escalation-climbs-the-ladder-and-stops-at-the-top
  (let [b*  (atom (ladder-budget))
        ran (fn [] (:verdict (budget/request! b* {:source :exhausted :turns 10 :reason "out"})))
        v1  (ran) v2 (ran) v3 (ran)]
    (is (= ["mid-70b" "frontier"] [(:model v1) (:model v2)]) "one rung at a time")
    (is (= :verdict/denied (:adt/variant v3)) "no rung left, so the policy chain answers")
    (is (= "frontier" (:escalate-to (budget/summary @b*))))
    (is (= 30 (:granted (budget/summary @b*))) "clamped under the 40-turn hard cap")))

(deftest a-model-off-the-ladder-starts-at-the-bottom
  (is (= "cheap-7b" (budget/next-model (ladder-budget :model "something-else")))
      "an off-ladder spawn still escalates rather than silently opting out"))

(deftest escalation-buys-one-handover-turn-and-then-ends-the-run
  (testing "measured on the real kernel: it cannot swap its own llm-fn, so the
            granted turns belong to the successor and this run spends its last
            tool-less turn writing what the successor should not rediscover"
    (let [seen (atom [])
          llm  (fn [_ctx state]
                 (swap! seen conj (select-keys state [:budget/final? :budget/notices]))
                 (if (:budget/final? state)
                   {:content "HANDOVER: 12 of 30 files; the parser chokes on nested edn"}
                   {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]}))
          b*   (atom (ladder-budget :max-turns 6))
          out  (bb-ling/run-bb-ling {:task "sweep" :llm-fn llm :budget b*})
          final (last @seen)]
      (is (= :outcome/max-turns (:adt/variant out)) "a truncation is never a completion")
      (is (true? (:budget/final? final)) "the handover turn runs no tools")
      (is (re-find #"escalated to mid-70b" (-> final :budget/notices first :content)))
      (is (re-find #"HANDOVER" (:result out)))
      (is (= "mid-70b" (:escalate-to (budget/summary @b*)))
          "the spawner reads this to know which model continues"))))

;; =============================================================================
;; L2: the hivemind judge
;; =============================================================================

(deftest the-hivemind-judge-reads-the-answers-a-responder-actually-sends
  (testing "free text, as a human at the console types it"
    (is (= :grant  (:decision (hivemind-judge/parse-answer "grant 15, clearly progressing"))))
    (is (= 15      (:turns    (hivemind-judge/parse-answer "grant 15, clearly progressing"))))
    (is (= :deny   (:decision (hivemind-judge/parse-answer "deny, it is looping"))))
    (is (= :escalate (:decision (hivemind-judge/parse-answer "escalate to frontier, too hard"))))
    (is (= "frontier" (:model (hivemind-judge/parse-answer "escalate to frontier, too hard")))))
  (testing "word boundaries, so a refusal is never read out of a passing word"
    (is (nil? (hivemind-judge/parse-answer "now I cannot tell"))
        "the bare 'no' inside 'now' and 'cannot' must not read as a denial"))
  (testing "structured, as a programmatic responder sends it"
    (is (= :grant (:decision (hivemind-judge/parse-answer {:grant 7 :rationale "ok"}))))
    (is (= :escalate (:decision (hivemind-judge/parse-answer {:escalate "frontier"}))))
    (is (nil? (hivemind-judge/parse-answer {:timeout true}))))
  (testing "anything unreadable is no verdict at all"
    (is (nil? (hivemind-judge/parse-answer "banana")))
    (is (nil? (hivemind-judge/parse-answer nil)))))

(deftest silence-from-the-swarm-is-a-denial-not-a-grant
  (conv/clear-pending!)
  (let [req {:source :exhausted :turns 10 :reason "ran out"}]
    (testing "no transport configured: nothing is asked and policy answers"
      (let [b (budget/initial {:max-turns 10 :judge :hivemind})]
        (is (nil? (hivemind-judge/ask! b req)))
        (is (= :verdict/denied (:adt/variant (budget/safe-adjudicate b req))))))
    (testing "asked but nobody answered in time"
      (let [b (budget/initial {:max-turns 10 :judge :hivemind
                               :ask-fn (fn [_] nil) :ask-timeout-ms 200})]
        (is (= :verdict/denied (:adt/variant (budget/safe-adjudicate b req)))
            "a swarm that stopped listening cannot spend turns by failing to object")))
    (is (zero? (conv/pending-count)) "no correlation entry is leaked on either path")))

(deftest the-swarm-can-grant-deny-or-escalate-over-the-conversation-protocol
  ;; The responder answers INLINE, not from a future. `ask!` calls
  ;; register-ask! before ask-fn, so an inline deliver-response! lands on the
  ;; promise-chan and await-response! takes it without waiting. These
  ;; assertions are about verdict MAPPING; answering from a future made a
  ;; logical event depend on wall-clock, and under load (five JVMs running the
  ;; suite at once) the future lost the race with its own timeout and the
  ;; grant came back as a policy denial. The parked path gets its own test.
  (conv/clear-pending!)
  (let [answering (fn [ans] (fn [env] (conv/deliver-response! (:ask-id env) ans)))
        budget-with (fn [ask-fn]
                      (budget/initial {:max-turns 20 :judge :hivemind :model "cheap-7b"
                                       :escalation-ladder ["cheap-7b" "frontier"]
                                       :ask-fn ask-fn}))
        req      {:source :agent :turns 10 :reason "halfway" :progress "12 of 30 files"}
        verdict  #(budget/safe-adjudicate (budget-with (answering %)) req)]
    (let [v (verdict "grant 8, real progress")]
      (is (= :verdict/granted (:adt/variant v)))
      (is (= 8 (:turns v)))
      (is (= :hivemind (:judge v)) "the verdict says who decided it"))
    (is (= :verdict/denied (:adt/variant (verdict "deny, it is looping"))))
    (let [v (verdict {:escalate "frontier" :turns 20 :rationale "too hard for a 7b"})]
      (is (= :verdict/escalate (:adt/variant v)))
      (is (= "frontier" (:model v))))
    (testing "an escalation with no rung left keeps the work alive as a grant"
      (let [b (budget/initial {:max-turns 20 :judge :hivemind
                               :ask-fn (answering "escalate, too hard")})]
        (is (= :verdict/granted (:adt/variant (budget/safe-adjudicate b req))))))
    (is (zero? (conv/pending-count)))))

(deftest the-judge-really-parks-until-another-thread-answers
  (testing "the one assertion that IS about concurrency: the run blocks on the
            promise-chan and resumes when a peer answers from another thread.
            Its timeout is generous on purpose, because the only thing a tight
            one can prove under load is that the machine was busy"
    (conv/clear-pending!)
    (let [b (budget/initial {:max-turns 20 :judge :hivemind
                             :ask-timeout-ms 30000
                             :ask-fn (fn [env]
                                       (future (Thread/sleep 50)
                                               (conv/deliver-response!
                                                (:ask-id env) "grant 4, progressing")))})
          v (budget/safe-adjudicate b {:source :agent :turns 4 :reason "halfway"})]
      (is (= :verdict/granted (:adt/variant v)))
      (is (= 4 (:turns v)))
      (is (= :hivemind (:judge v)) "answered by the swarm, not by the policy fallback")
      (is (zero? (conv/pending-count))))))

(deftest the-question-the-swarm-reads-carries-what-a-decision-needs
  (let [q (hivemind-judge/question-text
           (assoc (budget/initial {:max-turns 20 :model "cheap-7b"}) :used 20)
           {:turns 10 :reason "halfway" :progress "12 of 30 files"})]
    (is (re-find #"20 of 20 turns used" q))
    (is (re-find #"cheap-7b" q))
    (is (re-find #"12 of 30 files" q))
    (is (every? #(re-find % q) [#"grant <n>" #"deny" #"escalate <model>"])
        "the answer grammar is spelled out because the parser is narrow, and a
         responder guessing at a format produces the garble that denies the run")))
