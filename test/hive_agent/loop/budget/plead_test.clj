;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.budget.plead-test
  "A running ling's request for more: what the lease gives at once, what
   becomes a plea, and what a supervisor's answer does to the run. The
   supervisor is a function on the ask transport; no host, no sleeps."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.budget.plead :as plead]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.swarm.hivemind.conversation :as conv]
            [hive-agent.tools.bridge :as bridge]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.test-support.ungated :as ungated]))

(use-fixtures :each (fn [t] (conv/clear-pending!) (t) (conv/clear-pending!)))

;; =============================================================================
;; Fixtures: a supervisor that answers when told to
;; =============================================================================

(use-fixtures :once ungated/without-grant-gate)

(defn- supervisor
  "[ask-fn answer! asks*]: ASK-FN records every envelope; ANSWER! waits for the
   first one and answers it."
  []
  (let [asks*     (atom [])
        first-ask (promise)]
    [(fn [env] (swap! asks* conj env) (deliver first-ask env))
     (fn [text]
       (let [env (deref first-ask 5000 nil)]
         (conv/deliver-response! (:ask-id env) text)))
     asks*]))

(defn- at-its-bounds
  "BUDGET with every turn its hard cap allows granted."
  [b]
  (assoc b :granted (:hard-cap b)))

(defn- budget-atom
  "A 20-turn budget at its bounds whose supervisor hears ASK-FN."
  [ask-fn & {:as extra}]
  (atom (merge (at-its-bounds (budget/initial {:max-turns 20})) {:ask-fn ask-fn} extra)))

(defn- settled!
  "Wait for the plea P to be settled; its verdict."
  [p]
  (deref (:plea/settled p) 5000 :unsettled))

(def ^:private why {:reason "two modules left" :progress "3 of 5 verified"})

;; =============================================================================
;; Routing
;; =============================================================================

(deftest the-route-of-a-request
  (let [open  (assoc (budget/initial {:max-turns 20}) :ask-fn identity)
        full  (at-its-bounds open)
        timed (assoc open :time (tb/lease 0 600000))
        mute  (dissoc full :ask-fn)]
    (testing "what fits the lease is asked of its judge at once"
      (is (= {:now 10} (plead/route open (assoc why :turns 10) false))))
    (testing "the rest of it is a plea"
      (is (= {:now 60 :plea {:turns 40 :minutes 0}}
             (plead/route open (assoc why :turns 100) false))))
    (testing "at its bounds everything is a plea, unless the run reads live"
      (is (= {:plea {:turns 10 :minutes 0}} (plead/route full (assoc why :turns 10) false)))
      (is (= {:now 10} (plead/route full (assoc why :turns 10) true))))
    (testing "minutes are always a plea"
      (is (= {:plea {:turns 0 :minutes 30}} (plead/route timed (assoc why :minutes 30) true)))
      (is (= {:now 5 :plea {:turns 0 :minutes 30}}
             (plead/route timed (assoc why :turns 5 :minutes 30) true))))
    (testing "without a supervisor the judge answers the whole of it"
      (is (= {:now 10} (plead/route mute (assoc why :turns 10) false))))
    (testing "refusals say why"
      (is (:refuse (plead/route open (assoc why :turns 0) false)))
      (is (:refuse (plead/route open {:turns 5 :reason " "} false)))
      (is (:refuse (plead/route (budget/close open "enough") (assoc why :turns 5) true)))
      (is (re-find #"no clock" (:refuse (plead/route open (assoc why :minutes 5) false)))))))

;; =============================================================================
;; The answer
;; =============================================================================

(deftest a-plea-does-not-stop-the-run-and-its-answer-lands-on-the-budget
  (let [[ask-fn answer! asks*] (supervisor)
        b*   (budget-atom ask-fn)
        text (plead/ask-for-more! b* (assoc why :turns 40))
        p    (:plea @b*)]
    (is (re-find #"Do not wait: keep working" text))
    (is (plea/open? @b*))
    (is (= 80 (budget/limit @b*)) "nothing granted yet")
    (testing "a second request does not ask the supervisor twice"
      (is (re-find #"already have a plea open" (plead/ask-for-more! b* (assoc why :turns 9)))))
    (answer! "grant 30 -- finish module 4 only")
    (is (= :verdict/granted (:adt/variant (settled! p))))
    (is (= 1 (count @asks*)))
    (is (= 110 (budget/limit @b*)) "past the old hard cap of 80")
    (is (not (plea/open? @b*)))
    (is (= [30] (map (comp :turns :verdict) (plea/drain-answers! b*))))
    (is (= [] (plea/drain-answers! b*)) "read once")
    (is (zero? (conv/pending-count)))))

(deftest an-answer-is-judged-on-the-budget-as-it-is-then
  (let [[ask-fn answer! _] (supervisor)
        b* (budget-atom ask-fn)
        _  (plead/ask-for-more! b* (assoc why :turns 40))
        p  (:plea @b*)]
    (swap! b* assoc :granted 390 :hard-cap 390)
    (answer! "yes")
    (is (= 10 (:turns (settled! p))) "only 10 were left under the ceiling of 400")
    (is (= 400 (budget/limit @b*)))))

(deftest a-supervisors-no-closes-the-lease
  (let [[ask-fn answer! _] (supervisor)
        b* (budget-atom ask-fn)
        _  (plead/ask-for-more! b* (assoc why :turns 40))
        p  (:plea @b*)]
    (answer! "no -- merge what you have")
    (settled! p)
    (is (re-find #"already said no" (plead/ask-for-more! b* (assoc why :turns 5))))
    (testing "the vitals judge cannot overrule it"
      (is (= :verdict/denied (:adt/variant (:verdict (budget/request! b* {:source :exhausted :turns 20}))))))
    (testing "an external grant reopens it"
      (budget/request! b* {:source :external :turns 15 :grow? true :reason "changed my mind"})
      (is (= 95 (budget/limit @b*)))
      (is (nil? (:closed @b*))))))

(deftest silence-and-a-refused-clock-leave-the-lease-open
  (testing "nobody answers"
    (let [[ask-fn _ _] (supervisor)
          b* (budget-atom ask-fn)]
      (plead/ask-for-more! b* (assoc why :turns 40) {:life-ms 20 :run! (fn [f] (f))})
      (is (not (plea/open? @b*)))
      (is (nil? (:closed @b*)))
      (is (re-find #"nobody answered" (-> (plea/drain-answers! b*) first :verdict :rationale)))))
  (testing "no more minutes is no word on turns"
    (let [[ask-fn answer! _] (supervisor)
          b* (budget-atom ask-fn :time (tb/lease 0 600000))
          _  (plead/ask-for-more! b* (assoc why :minutes 30))
          p  (:plea @b*)]
      (answer! "no")
      (settled! p)
      (is (nil? (:closed @b*))))))

(deftest a-deferred-plea-keeps-its-one-life
  (let [asks* (atom [])
        b*    (budget-atom (fn [env]
                             (swap! asks* conj env)
                             (when (= 1 (count @asks*)) (Thread/sleep 30))
                             (conv/deliver-response! (:ask-id env)
                                                     (if (= 1 (count @asks*)) "defer coordinator:2" "grant 7"))))]
    (plead/ask-for-more! b* (assoc why :turns 40) {:life-ms 60000 :run! (fn [f] (f))})
    (is (= ["coordinator:2"] (map :to (rest @asks*))))
    (is (<= (:timeout-ms (second @asks*)) 59970) "the peer gets what is left, not a new life")
    (is (= 87 (budget/limit @b*)))))

(deftest a-withdrawn-plea-is-asked-of-nobody-else
  (let [[ask-fn _ asks*] (supervisor)
        b* (budget-atom ask-fn :judge-to ["coordinator:1" "coordinator:2"])]
    (plead/ask-for-more! b* (assoc why :turns 40))
    (let [p     (:plea @b*)
          until (+ (System/currentTimeMillis) 5000)]
      (while (and (empty? @asks*) (< (System/currentTimeMillis) until))
        (Thread/yield))
      (is (true? (plea/withdraw! b*)))
      (is (zero? (conv/pending-count)) "the question itself is taken off the wire")
      (is (nil? (settled! p)))
      (is (>= 1 (count @asks*)))
      (is (= [] (plea/drain-answers! b*))))))

(deftest a-plea-taken-back-before-it-went-out-is-never-sent
  (let [[ask-fn _ asks*] (supervisor)
        b*   (budget-atom ask-fn)
        work (promise)]
    (plead/ask-for-more! b* (assoc why :turns 40) {:run! (fn [f] (deliver work f))})
    (plea/withdraw! b*)
    (@work)
    (is (= [] @asks*))
    (is (zero? (conv/pending-count)))))

;; =============================================================================
;; The kernel
;; =============================================================================

(def ^:private tool-call
  {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]})

(defn- run
  "Run the kernel on budget B*. ON-TURN (fn [n budget*]) acts as the model's
   tool on its n-th call; the model works until STOP-AT calls, then reports.
   Returns [outcome calls]."
  [b* on-turn stop-at & {:as opts}]
  (let [calls* (atom [])
        llm    (fn [_ state]
                 (let [n (count (swap! calls* conj state))]
                   (on-turn n b*)
                   (if (or (:budget/final? state) (>= n stop-at))
                     {:content "REPORT"}
                     tool-call)))]
    [(bb-ling/run-bb-ling (merge {:task "t" :llm-fn llm :budget b*} opts)) @calls*]))

(defn- told [calls] (str/join "\n" (map :content (mapcat :budget/notices calls))))

(defn- lease-of [turns ask-fn & {:as extra}]
  (atom (merge (budget/initial {:max-turns turns :hard-cap turns}) {:ask-fn ask-fn} extra)))

(deftest a-run-goes-on-past-its-cap-on-a-supervisors-yes
  (let [[ask-fn answer! _] (supervisor)
        [out calls] (run (lease-of 4 ask-fn)
                         (fn [n b*]
                           (when (= 2 n)
                             (plead/ask-for-more! b* (assoc why :turns 6))
                             (let [p (:plea @b*)] (answer! "yes") (settled! p))))
                         9)]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= 9 (count calls)))
    (is (re-find #"The answer to your plea" (told calls)))))

(deftest a-run-out-of-turns-waits-for-its-open-plea
  (let [[ask-fn answer! asks*] (supervisor)
        b* (lease-of 3 ask-fn :judge :hivemind)
        [out calls] (run b*
                         (fn [n b*]
                           (when (= 3 n)
                             (plead/ask-for-more! b* (assoc why :turns 3))
                             (future (answer! "grant 3"))))
                         5)]
    (is (= :outcome/completed (:adt/variant out)))
    (is (= 5 (count calls)))
    (is (= 1 (count @asks*)) "the exhausted run did not ask again")
    (is (= 1 (count (:extensions @b*))) "and the grant is counted once")))

(deftest a-kill-buys-one-report-turn
  (let [[ask-fn answer! _] (supervisor)
        [_ calls] (run (lease-of 10 ask-fn)
                       (fn [n b*]
                         (when (= 2 n)
                           (plead/ask-for-more! b* (assoc why :turns 6))
                           (let [p (:plea @b*)] (answer! "kill -- wrong branch") (settled! p))))
                       30)]
    (is (= 3 (count calls)))
    (is (:budget/final? (last calls)))
    (is (re-find #"wrong branch" (told calls)))))

(deftest granted-minutes-move-the-deadline
  (let [[ask-fn answer! _] (supervisor)
        now* (atom 1000000)
        [out calls] (run (lease-of 50 ask-fn)
                         (fn [n b*]
                           (swap! now* + 60000)
                           (when (= 2 n)
                             (plead/ask-for-more! b* (assoc why :minutes 10))
                             (let [p (:plea @b*)] (answer! "grant 5m") (settled! p))))
                         50 :time-budget-ms 180000 :clock (fn [] @now*))]
    (is (= :outcome/time-budget (:adt/variant out)))
    (is (= 9 (count calls)) "3 minutes and 5 more at one a call, then the wrap-up")
    (is (re-find #"budget of 480000 ms" (:result out)))
    (is (re-find #"Wall clock extended by 5 min" (told calls)))))

(deftest a-run-is-told-once-per-grant-that-its-time-runs-low
  (let [[ask-fn _ _] (supervisor)
        now* (atom 1000000)
        [_ calls] (run (lease-of 50 ask-fn)
                       (fn [_ _] (swap! now* + 60000))
                       50 :time-budget-ms 600000 :clock (fn [] @now*))
        low  (filter #(re-find #"^Wall clock: " (str (:content %))) (mapcat :budget/notices calls))]
    (is (= 1 (count low)))
    (is (re-find #"call request_turns with minutes NOW" (:content (first low))))))

(deftest a-run-out-of-time-waits-for-the-minutes-it-pleaded-for
  (let [[ask-fn answer! _] (supervisor)
        now* (atom 1000000)
        [_ calls] (run (lease-of 50 ask-fn)
                       (fn [n b*]
                         (swap! now* + 60000)
                         (when (= 2 n)
                           (plead/ask-for-more! b* (assoc why :minutes 10))
                           (future (answer! "yes"))))
                       50 :time-budget-ms 120000 :clock (fn [] @now*))]
    (is (= 13 (count calls)) "2 minutes and 10 more, then the wrap-up")))

(deftest a-run-that-waits-for-its-plea-is-not-reported-stuck
  (let [shouts  (atom [])
        blocked #(filter #{:blocked} @shouts)
        held    (fn [b*]
                  (let [gate (promise)
                        ling (bba/make-bb-agentic-loop
                              {:agent-id (str "plea-stall-" (random-uuid)) :task "t" :chat-points? false
                               :stall-ms 100 :budget b*
                               :shout-fn (fn [_ e _] (swap! shouts conj e) nil)
                               :heavy-wait-fn (constantly nil) :wave-wait-fn (constantly nil)
                               :llm-fn (fn [_ _]
                                         (swap! b* assoc :used (:granted @b*))
                                         (deref gate 10000 nil)
                                         {:content "done"})})]
                    (agentic/start! ling {})
                    (Thread/sleep 600)
                    (let [n (count (blocked))]
                      (deliver gate :go)
                      (agentic/collect-response! ling {:timeout-ms 5000})
                      n)))
        [ask-fn _ _] (supervisor)]
    (is (zero? (held (doto (lease-of 3 ask-fn)
                       (plead/ask-for-more! (assoc why :turns 6))))))
    (is (= 1 (held (lease-of 3 ask-fn))) "with no plea open the same wait is a stall")))

;; =============================================================================
;; Borrowing, through the tool
;; =============================================================================

(deftest request-turns-borrows-from-a-relative
  (let [kid   (str "kid-" (random-uuid))
        lead  (str "lead-" (random-uuid))
        leases {kid  (atom (budget/initial {:max-turns 10}))
                lead (atom (budget/initial {:max-turns 40}))}
        ask   (fn [args]
                (:content (bridge/execute-tool-call
                           (bridge/make-context {:cwd "/tmp" :agent-id kid :budget (leases kid)})
                           {:id "c" :function {:name "request_turns" :arguments (json/write-str args)}})))]
    (ledger/register! kid {:budget* (leases kid) :parent-id lead})
    (ledger/register! lead {:budget* (leases lead) :parent-id "coordinator:c"})
    (try
      (testing "parent names the borrower's own parent"
        (is (= (str "Borrowed 8 turns from " lead ", which keeps 32. You have 18 turns left of 18.")
               (ask {:turns 8 :reason "two files left" :borrow_from "parent"}))))
      (testing "a lender keeps its reserve, and the text says less came"
        (is (re-find #"\(you asked for 90\)" (ask {:turns 90 :reason "r" :borrow_from lead}))))
      (testing "a refusal says why and what is left"
        (is (re-find #"Nothing was borrowed from ghost: .*no live turn lease.* You have \d+ turns left"
                     (ask {:turns 5 :reason "r" :borrow_from "ghost"}))))
      (testing "time is not on the lender's lease"
        (is (re-find #"Minutes cannot be borrowed"
                     (ask {:turns 1 :minutes 5 :reason "r" :borrow_from "ghost"}))))
      (testing "a blank borrow_from is an ordinary request"
        (is (re-find #"extended by 2" (ask {:turns 2 :reason "r" :borrow_from " "}))))
      (finally (ledger/deregister! kid) (ledger/deregister! lead)))))

(deftest an-ended-run-takes-its-plea-back
  (let [[ask-fn _ _] (supervisor)
        b* (lease-of 10 ask-fn)]
    (run b* (fn [n b*] (when (= 1 n) (plead/ask-for-more! b* (assoc why :turns 6)))) 2)
    (is (not (plea/open? @b*)))))
