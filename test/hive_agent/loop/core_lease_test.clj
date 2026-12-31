;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.core-lease-test
  "A run of the transparent loop is on the live lease ledger exactly while it
   runs: it lends, borrows, takes a supervisor's grant of turns or minutes, and
   its model is told. Measured on the real loop, with a scripted model and a
   fake clock."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.protocol :as llm-proto]
            [hive-agent.loop.agentic :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.core :as core]
            [hive-agent.loop.strategy :as strategy]
            [hive-agent.sixth-sense.leases :as leases]
            [hive-contracts.agent.ports :as proto]
            [hive-agent.loop.budget.plea :as plea]))

(def ^:private patience-ms 60000)

;; =============================================================================
;; A scripted model and a loop over it
;; =============================================================================

(defn- router
  "A provider answering call N (from 1) with (ANSWER n); every request it gets
   is kept in SEEN."
  [seen answer]
  (reify llm-proto/ILLMProvider
    (chat-completion [_ params] (answer (count (swap! seen conj params))))
    (chat-completion-stream [_ _] (throw (ex-info "not scripted" {})))))

(defn- work
  "A tool call that differs from every other, so no repeat guard trips."
  [n]
  {:role "assistant" :content "" :usage {}
   :tool_calls [{:id (str "c" n) :type "function"
                 :function {:name "absent_tool" :arguments (str "{\"n\":" n "}")}}]})

(defn- text [s] {:role "assistant" :content s :usage {}})

(defn- warm!
  "Pay for the first run of this JVM before a test waits on one: it loads what a
   run resolves late, which took over a minute on a loaded host. It is waited for
   without a limit, so no test mistakes that load for a run that hangs."
  [run-tests]
  (core/run-agent {:task "warm" :tools [] :llm-router (router (atom []) (constantly (text "warm")))})
  (run-tests))

(use-fixtures :once warm!)

(defn- until-done
  "Works for N calls, then says it is done."
  [n]
  (fn [i] (if (<= i n) (work i) (text "done"))))

(defn- gated
  "ANSWER, with call K held: REACHED is delivered when it starts, and it goes on
   once GATE is."
  [k reached gate answer]
  (fn [i]
    (when (= i k)
      (deliver reached true)
      (deref gate patience-ms nil))
    (answer i)))

(defn- start-run!
  "A started transparent loop on ANSWER: {:id :loop :seen}."
  [answer opts]
  (let [id   (or (:agent-id opts) (str "core-lease-" (random-uuid)))
        seen (atom [])
        lp   (agentic/make-transparent-loop
              (merge {:agent-id id :parent-id "lead" :project-id "p" :task "t" :tools []
                      :kg-compress? false :llm-router (router seen answer)}
                     opts))]
    (proto/start! lp {})
    {:id id :loop lp :seen seen}))

(defn- held-run!
  "A run held inside call K: `start-run!`'s map with :gate."
  [k answer opts]
  (let [reached (promise)
        gate    (promise)
        run     (start-run! (gated k reached gate answer) opts)]
    (is (true? (deref reached patience-ms false)) "the run reached its held call")
    (assoc run :gate gate)))

(defn- finish! [{:keys [loop gate]}]
  (when gate (deliver gate :go))
  (proto/collect-response! loop {:timeout-ms patience-ms}))

(defn- join! [{:keys [loop]}]
  (some-> (:run-future loop) deref (deref patience-ms ::hung)))

(defn- told
  "Every user message the model of the run saw in call N."
  [{:keys [seen]} n]
  (->> (:messages (nth @seen (dec n) nil))
       (filter #(= "user" (:role %)))
       (map (comp str :content))))

(defn- told? [run n words] (boolean (some #(str/includes? % words) (told run n))))

(defn- grant! [{:keys [id]} ask]
  (leases/grant! (assoc (leases/default-port) :parents (constantly {}))
                 (merge {:caller "lead" :to id} ask)))

(defn- lease-of [id] (some-> (ledger/lookup id) :budget* deref))

;; =============================================================================
;; On the ledger exactly while it runs
;; =============================================================================

(defmethod strategy/response->event ::explodes [_ _]
  (throw (ex-info "strategy exploded" {})))

(deftest a-run-is-on-the-ledger-while-it-runs
  (doseq [[ending answer opts seen?]
          [["completed" (constantly (text "done")) {} #(= "done" (:result %))]
           ["error"     (constantly {:error true :content "refused"}) {} :error]
           ["thrown"    (constantly (text "x")) {:strategy ::explodes}
            #(str/includes? (:result %) "strategy exploded")]
           ["out of turns" work {:turn-budget {:initial 1 :judge :policy}} :max-turns?]
           ["out of time"  work {:time-budget-ms 1 :clock (let [t (atom 0)] #(swap! t inc))}
            :time-budget?]]]
    (testing ending
      (let [{:keys [id] :as run} (held-run! 1 answer opts)
            entry (ledger/lookup id)
            row   (first (filter #(= id (:agent %)) (leases/leases (leases/default-port) "lead")))]
        (is (= ["lead" "p"] ((juxt :parent-id :project-id) entry)))
        (is (= :child (:relation row)) "`ss leases` shows it to its parent")
        (is (seen? (finish! run)))
        (is (nil? (ledger/lookup id)) "gone by the time its result is delivered")))))

(deftest an-aborted-run-leaves-the-ledger
  (let [{:keys [id loop] :as run} (held-run! 1 work {})]
    (is (some? (ledger/lookup id)))
    (proto/abort! loop)
    (deliver (:gate run) :go)
    (is (:aborted? (join! run)))
    (is (nil? (ledger/lookup id)))))

(deftest a-bare-run-agent-call-is-on-the-ledger-too
  (let [id     (str "core-lease-" (random-uuid))
        inside (atom nil)
        result (core/run-agent {:agent-id id :parent-id "lead" :task "t" :tools []
                                :llm-router (router (atom []) (fn [_] (reset! inside (ledger/lookup id))
                                                                (text "done")))})]
    (is (= "done" (:result result)))
    (is (= "lead" (:parent-id @inside)))
    (is (nil? (ledger/lookup id)))))

;; =============================================================================
;; Turns that come from outside
;; =============================================================================

(deftest granted-turns-count-on-the-next-turn-and-the-model-is-told
  (let [run    (held-run! 1 (until-done 4) {:turn-budget {:initial 2 :judge :policy}})
        answer (grant! run {:turns 3 :message "the last file"})]
    (is (= [true true {:turns 3 :minutes 0.0}] ((juxt :ok :told :added) answer)))
    (let [result (finish! run)]
      (is (= ["done" 5] ((juxt :result :turns) result)) "five turns on a lease of two"))
    (is (told? run 2 "Your supervisor lead extended your lease by 3 turns: the last file"))
    (is (not (told? run 1 "extended your lease")))))

(deftest without-a-grant-the-same-run-stops-at-its-lease
  (let [run (start-run! (until-done 4) {:turn-budget {:initial 2 :judge :policy}})]
    (is (= [true 2] ((juxt :max-turns? :turns) (finish! run))))))

(deftest a-run-started-with-a-bare-max-turns-can-spend-what-it-is-given
  (testing "alone it is a wall"
    (is (= [:max-turns 2] ((juxt :constraint :turns)
                           (finish! (start-run! (until-done 4) {:max-turns 2}))))))
  (testing "a grant moves the wall"
    (let [run (held-run! 1 (until-done 4) {:max-turns 2})]
      (is (:ok (grant! run {:turns 3})))
      (is (= ["done" 5] ((juxt :result :turns) (finish! run))))))
  (testing "a loan moves it by what was borrowed"
    (let [{:keys [id] :as run} (held-run! 1 (until-done 9) {:max-turns 2})
          kid (str id "-kid")]
      (ledger/register! kid {:budget* (atom (budget/initial {:max-turns 40})) :parent-id id})
      (try
        (is (= 2 (:turns (ledger/borrow! {:borrower id :lender kid :turns 2 :reason "r"}))))
        (is (= [:max-turns 4] ((juxt :constraint :turns) (finish! run))))
        (finally (ledger/deregister! kid)))))
  (testing "a limit set later with constrain! is absolute"
    (let [run (held-run! 1 (until-done 9) {:max-turns 2})]
      (is (:ok (grant! run {:turns 5})))
      (proto/constrain! (:loop run) {:max-turns 3})
      (is (= [:max-turns 3] ((juxt :constraint :turns) (finish! run)))))))

;; =============================================================================
;; Lending and borrowing, across both kernels
;; =============================================================================

(defn- held-bb-run!
  "A bb-ling run held inside its first call: {:id :loop :seen :gate}."
  [id parent]
  (let [reached (promise) gate (promise) seen (atom [])
        lp (bba/make-bb-agentic-loop
            {:agent-id id :parent-id parent :project-id "p" :task "t"
             :shout-fn (fn [& _] nil) :chat-points? false :stall-ms 0
             :turn-budget {:initial 60}
             :llm-fn (fn [_ state]
                       (swap! seen conj (mapv :content (:budget/notices state)))
                       (deliver reached true)
                       (deref gate patience-ms nil)
                       (if (= 1 (count @seen)) (work 1) {:content "done"}))})]
    (proto/start! lp {})
    (is (true? (deref reached patience-ms false)))
    {:id id :loop lp :seen seen :gate gate}))

(defn- held-pair!
  "A transparent run and, as its child, a bb-ling run; both held in a call."
  []
  (let [core-run (held-run! 1 (until-done 1) {:turn-budget {:initial 60}})]
    {:core core-run :bb (held-bb-run! (str (:id core-run) "-bb") (:id core-run))}))

(defn- totals [ids]
  (mapv (fn [k] (reduce + (map #(k (lease-of %)) ids))) [:granted :hard-cap :ceiling]))

(deftest each-kernel-lends-to-the-other-and-its-model-is-told
  (let [{:keys [core bb]} (held-pair!)
        ids    [(:id core) (:id bb)]
        before (totals ids)
        up     (ledger/borrow! {:borrower (:id bb) :lender "parent" :turns 7 :reason "one more file"})
        down   (ledger/borrow! {:borrower (:id core) :lender (:id bb) :turns 4 :reason "a last check"})]
    (is (= [true 7 true] ((juxt :ok? :turns :notified?) up)))
    (is (= [true 4 true] ((juxt :ok? :turns :notified?) down)))
    (is (= [57 63] (map (comp :granted lease-of) ids)))
    (is (= before (totals ids)) "no turn was made or lost")
    (is (= "done" (:result (finish! bb))))
    (is (= "done" (:result (finish! core))))
    (is (told? core 2 (str (:id bb) " borrowed 7 turns from you: one more file.")))
    (is (some #(str/includes? (str %) (str (:id core) " borrowed 4 turns from you: a last check."))
              (flatten @(:seen bb))))))

(defspec loans-between-the-kernels-conserve-the-leases 5
  (prop/for-all [asks (gen/vector (gen/tuple gen/boolean (gen/choose 1 80)) 1 30)]
    (let [{:keys [core bb]} (held-pair!)
          ids    [(:id core) (:id bb)]
          before (totals ids)
          kept?  (fn [[up? n]]
                   (let [[lender borrower] (if up? ids (reverse ids))
                         reserve (ledger/reserve (lease-of lender))
                         loan    (ledger/borrow! {:notify! (constantly true)}
                                                 {:borrower borrower :lender lender :turns n :reason "r"})]
                     (and (= before (totals ids))
                          (or (not (:ok? loan))
                              (>= (budget/remaining (lease-of lender)) (min reserve (ledger/reserve (lease-of lender))))))))
          held?  (try (every? kept? asks)
                      (finally (finish! bb) (finish! core)))]
      (and held? (not-any? ledger/lookup ids)))))

;; =============================================================================
;; Minutes
;; =============================================================================

(defn- ticking
  "ANSWER on a clock that one call moves by a minute: [clock answer]."
  [answer]
  (let [now (atom 1000)]
    [#(deref now) (fn [i] (let [r (answer i)] (swap! now + 60000) r))]))

(defn- report-or-work
  "Works while it is offered tools, reports once the wrap-up notice came."
  [seen*]
  (fn [i]
    (if (some #(str/includes? (str (:content %)) "This is your FINAL turn")
              (:messages (last @@seen*)))
      (text "my report")
      (work i))))

(defn- timed-run!
  "A run of MINUTES, one minute a call, held in its first call."
  [minutes]
  (let [seen*          (promise)
        [clock answer] (ticking (report-or-work seen*))
        reached (promise) gate (promise)
        held    (gated 1 reached gate answer)
        run     (start-run! (fn [i] (deref seen* patience-ms nil) (held i))
                            {:clock clock :time-budget-ms (* 60000 minutes) :tools [{:type "function" :function {:name "absent_tool"}}]})]
    (deliver seen* (:seen run))
    (is (true? (deref reached patience-ms false)))
    (assoc run :gate gate)))

(deftest a-run-with-a-clock-reports-and-ends-when-it-runs-out
  (let [run    (timed-run! 2)
        result (finish! run)]
    (is (= [true 3] ((juxt :time-budget? :turns) result)) "two minutes of work and the report")
    (is (= "my report\n\n[TIME_BUDGET] wall-clock budget of 120000 ms exhausted" (:result result)))
    (is (some? (:tools (first @(:seen run)))))
    (is (empty? (:tools (last @(:seen run)))) "the last call offers no tools")
    (is (= 120000 (get-in result [:budget :time :time/granted-ms])))))

(deftest granted-minutes-are-obeyed-and-low-time-is-told
  (let [run  (timed-run! 2)
        left #(:ms-to-hard-stop (proto/cost (:loop run)))
        had  (left)]
    (is (integer? had) "its collector can ask how long it may still go")
    (is (= [true true] ((juxt :ok :told) (grant! run {:minutes 3 :message "go on"}))))
    (is (= 180000 (- (left) had)) "and is told of the extension")
    (let [result (finish! run)]
      (is (= [true 6] ((juxt :time-budget? :turns) result)) "five minutes of work and the report"))
    (is (told? run 2 "extended your lease by 3.0 minutes: go on"))
    (is (not (told? run 4 "Wall clock: ")))
    (is (told? run 5 "Wall clock: 60 s of 5 min left") "told at 80% of the grant")))

(deftest a-run-on-its-last-call-takes-no-grant
  (let [now     (atom 1000)
        reached (promise) gate (promise)
        run     (start-run! (gated 2 reached gate
                                   (fn [i] (swap! now + 60000) (if (= 1 i) (work i) (text "report"))))
                            {:clock #(deref now) :time-budget-ms 60000})]
    (is (true? (deref reached patience-ms false)))
    (let [answer (grant! run {:minutes 5})]
      (is (false? (:ok answer)))
      (is (str/includes? (str (:error answer)) "last call")))
    (is (= [true 2] ((juxt :time-budget? :turns) (finish! (assoc run :gate gate)))))))

;; =============================================================================
;; Reaching the run
;; =============================================================================

(deftest a-message-names-its-sender-and-a-finished-run-takes-none
  (let [run  (held-run! 1 (until-done 1) {})
        send #(proto/send-message! (:loop run) %)]
    (is (:sent? (send "plain words")))
    (is (:sent? (send {:text "from a peer" :origin {:origin/kind :agent :origin/principal "kid"}})))
    (finish! run)
    (is (told? run 2 "plain words"))
    (is (some #{"[message from kid]\nfrom a peer"} (told run 2)))
    (join! run)
    (is (= {:sent? false :reason :not-running} (send "too late")))))

(deftest an-abort-reaches-a-run-that-waits-for-its-plea
  (let [now   (atom 1000)
        run   (held-run! 1 (fn [i] (swap! now + 60000) (work i))
                         {:clock #(deref now) :time-budget-ms 60000})
        lease (:budget* (ledger/lookup (:id run)))
        asked (plea/plea "p1" {:minutes 5 :reason "more"} (System/currentTimeMillis) 600000)]
    (swap! lease plea/open asked)
    (deliver (:gate run) :go)
    (is (= ::waiting (deref @(:run-future (:loop run)) 1500 ::waiting))
        "out of time with its plea open, it stands still")
    (proto/abort! (:loop run))
    (is (:aborted? (join! run)))
    (is (= 1 (count @(:seen run))) "and makes no further call")
    (is (nil? (ledger/lookup (:id run))))))

(deftest one-live-loop-per-agent-id
  (let [{:keys [id] :as run} (held-run! 1 (until-done 0) {})
        lease (:budget* (ledger/lookup id))
        error (try (start-run! (until-done 0) {:agent-id id}) nil
                   (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :loop/already-running (:error/type error)))
    (is (identical? lease (:budget* (ledger/lookup id))) "the live run keeps its lease")
    (is (= "done" (:result (finish! run))))
    (is (= "done" (:result (finish! (start-run! (until-done 0) {:agent-id id}))))
        "the id is free once the run ended")))
