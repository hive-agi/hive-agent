;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.lease-races-test
  "A supervisor's answer against the end of a run's clock: a yes is never taken
   and lost, a run is not cut while its request is open, and minutes granted
   late are minutes to work in. Every clock is a fake."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-ling :as bb-ling]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.hivemind-judge :as judge]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.budget.plead :as plead]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.leases :as leases]
            [hive-agent.swarm.hivemind.conversation :as conv]
            [hive-contracts.agent.ports :as agentic]))

(def ^:private minute 60000)
(def ^:private hour (* 60 minute))

(def ^:private tool-call
  {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]})

(def ^:private grant-port
  {:entries ledger/entries :parents (constantly {}) :request! budget/request!
   :notify! nil :now-ms (constantly 0)})

;; =============================================================================
;; A grant while the last call runs
;; =============================================================================

(defn- grant-in-last-call
  "Run a ling out of what OPTS bounds, grant ASKED while its last call is in
   flight, and return the grant's answer."
  [opts asked]
  (let [id       (str "lr-last-" (random-uuid))
        now*     (atom 0)
        in-final (promise)
        gate     (promise)
        run      (bba/make-bb-agentic-loop
                  (merge {:agent-id id :task "t" :chat-points? false :stall-ms 0 :max-turns 50
                          :parent-id "coordinator:lr" :clock (fn [] @now*) :shout-fn (constantly nil)
                          :heavy-wait-fn (constantly nil) :tree-fn (constantly nil)
                          :llm-fn (fn [_ state]
                                    (if (:budget/final? state)
                                      (do (deliver in-final true) (deref gate 5000 nil) {:content "REPORT"})
                                      (do (swap! now* + 2000) tool-call)))}
                         opts))]
    (agentic/start! run {})
    (try
      (is (deref in-final 60000 false) "the last call started")
      (let [answer (leases/grant! grant-port (merge {:caller "coordinator:lr" :to id} asked))]
        (deliver gate :go)
        (assoc answer
               ::run-id (:ling-run-id (agentic/collect-response! run {:timeout-ms 5000}))))
      (finally (deliver gate :go)))))

(deftest a-grant-to-a-run-on-its-last-call-is-refused-and-names-the-run
  (doseq [[why opts asked] [["out of time" {:time-budget-ms 1000} {:minutes 60}]
                            ["out of time, granted turns" {:time-budget-ms 1000} {:turns 10}]
                            ["out of turns" {:max-turns 2 :turn-budget {:initial 2 :hard-cap 2 :judge :policy :wrap-up? true}}
                             {:turns 10}]]]
    (testing why
      (let [{:keys [ok error] :as answer} (grant-in-last-call opts asked)
            ran (::run-id answer)]
        (is (false? ok))
        (is (string? ran))
        (is (= ran (:run-id answer)) "the run to resume")
        (is (str/includes? (str error) "last call"))
        (is (str/includes? (str error) (str ran)))))))

;; =============================================================================
;; The end of the clock while a request is open
;; =============================================================================

(defn- run-with-plea
  "A run with a 3 h lease that asks for an hour at 2:58 and is past its lease
   one call later. Nothing sleeps: a wait for the plea moves the fake clock on,
   and the supervisor says yes once ANSWER-AT (epoch ms, or nil for never) has
   passed. -> {:outcome :last-call-at}."
  [{:keys [answer-at ceiling-ms start asks] :or {asks {:turns 0 :minutes 60}}}]
  (let [start  (or start 0)
        now*   (atom start)
        last*  (atom nil)
        plea*  (atom nil)
        calls* (atom 0)
        b*     (atom (budget/initial {:max-turns 100}))
        yes!   (fn []
                 (when (and answer-at (>= @now* answer-at) (plea/open? @b*))
                   (let [p (:plea @b*)]
                     (swap! b* plead/settled-budget (:plea/id p)
                            (assoc (:plea/request p) :now @now*)
                            {:parsed {:decision :grant :rationale "yes"}})
                     (deliver (:plea/settled p) {:adt/variant :verdict/granted}))))]
    (with-redefs [tb/system-clock (fn [] @now*)
                  plea/await!     (fn [_ ms] (swap! now* + (max 1 ms)) (yes!) nil)]
      (let [out (bb-ling/run-bb-ling
                 {:task "t" :budget b* :clock (fn [] @now*)
                  :time-budget-ms (* 3 hour) :time-ceiling-ms ceiling-ms
                  :llm-fn (fn [_ state]
                            (if (:budget/final? state)
                              (do (reset! last* @now*) {:content "CUT SHORT"})
                              (case (long (swap! calls* inc))
                                1 (do (reset! now* (+ start (* 178 minute)))
                                      (reset! plea* (plead/open-plea! b* (assoc asks :reason "tests left")
                                                                      {:life-ms (* 15 minute) :run! (fn [_] nil)}))
                                      tool-call)
                                2 (do (reset! now* (+ start (* 181 minute))) tool-call)
                                3 tool-call
                                {:content "ALL DONE"})))})]
        {:outcome (:adt/variant out) :last-call-at @last* :plea-open? (plea/open? @b*)}))))

(deftest a-run-is-not-cut-while-its-request-is-open
  (testing "a yes 10 minutes after the deadline still saves the work"
    (is (= {:outcome :outcome/completed :last-call-at nil :plea-open? false}
           (run-with-plea {:answer-at (* 190 minute)}))))
  (testing "nobody answers: it wraps up when the request's life is over"
    (let [{:keys [outcome last-call-at plea-open?]} (run-with-plea {})]
      (is (= :outcome/time-budget outcome))
      (is (= 193 (quot last-call-at minute)) "asked at 178, open for 15 minutes")
      (is (false? plea-open?) "and takes the request back"))))

(deftest at-the-ceiling-the-wait-leaves-the-wrap-up-its-own-time
  (let [ceiling (+ (* 3 hour) tb/hard-grace-ms)
        {:keys [outcome last-call-at]} (run-with-plea {:ceiling-ms ceiling})]
    (is (= :outcome/time-budget outcome))
    (is (<= (* 5 minute) (- ceiling last-call-at)) "five minutes before anybody may stop it")
    (is (< (* 185 minute) last-call-at) "but the wait was not given up at once")))

;; =============================================================================
;; A grant that lands after the deadline
;; =============================================================================

(defn- late-grant
  "Run a ling with a 3 h lease; at 3:04, inside a call, GRANT! (fn [budget*])
   gives it 5 minutes and the call ends at 3:06. Every later call takes a
   minute. -> the working calls it made after the grant."
  [before! grant!]
  (let [now*   (atom 0)
        calls* (atom 0)
        b*     (atom (budget/initial {:max-turns 100}))]
    (with-redefs [tb/system-clock (fn [] @now*)]
      (bb-ling/run-bb-ling
       {:task "t" :budget b* :clock (fn [] @now*) :time-budget-ms (* 3 hour) :time-ceiling-ms (* 24 hour)
        :llm-fn (fn [_ state]
                  (if (:budget/final? state)
                    {:content "REPORT"}
                    (do (case (long (swap! calls* inc))
                          1 (do (reset! now* (* 178 minute)) (before! b*))
                          2 (do (reset! now* (* 184 minute)) (grant! b*) (reset! now* (* 186 minute)))
                          (swap! now* + minute))
                        tool-call)))}))
    (- @calls* 2)))

(deftest minutes-that-land-after-the-deadline-count-from-then
  (testing "granted by the supervisor of its own accord"
    (is (= 3 (late-grant (constantly nil)
                         #(budget/request! % {:source :external :turns 0 :minutes 5 :reason "go on"})))))
  (testing "granted in answer to a plea, through the ask it opened"
    (let [asked* (promise)]
      (is (= 3 (late-grant
                (fn [b*]
                  (swap! b* assoc :judge :vitals :ask-fn (fn [e] (deliver asked* e) nil))
                  (plead/open-plea! b* {:turns 0 :minutes 5 :reason "tests left"} {:life-ms (* 15 minute)}))
                (fn [b*]
                  (let [settled (get-in @b* [:plea :plea/settled])]
                    (conv/deliver-response! (:ask-id (deref asked* 5000 nil)) "grant 5m")
                    (deref settled 5000 nil)))))))))

(deftest a-grant-cut-at-the-ceiling-says-what-it-really-gave
  (let [lease #(atom (assoc (budget/initial {:max-turns 20}) :clock-fn (constantly 0)
                            :time (tb/lease 0 (* 5 minute) (+ (* 15 minute) tb/hard-grace-ms))))]
    (testing "granted by the supervisor of its own accord"
      (let [{:keys [verdict budget]} (budget/request! (lease) {:source :external :turns 0 :minutes 60 :reason "r"})]
        (is (= 10 (:minutes verdict)))
        (is (= 10 (:minutes (peek (:extensions budget)))))))
    (testing "granted in answer to a plea: the ling reads the real size"
      (let [b* (lease)
            p  (:opened (plead/open-plea! b* {:turns 0 :minutes 60 :reason "r"} {:run! (fn [_] nil)}))]
        (swap! b* plead/settled-budget (:plea/id p) (assoc (:plea/request p) :now 0)
               {:parsed {:decision :grant :rationale "yes"}})
        (let [text (:content (first (plea/answer-notices! b*)))]
          (is (str/includes? text "Wall clock extended by 10 min"))
          (is (str/includes? text "10 of 60 minutes")))))))

(defn- out-of-turns
  "A run of three turns, with hours left, whose request for turns is open when
   they are spent. ANSWER! (fn [agent-id ask-id] -> any) acts while it waits.
   -> {:outcome :calls :answer}."
  [answer!]
  (let [id     (str "lr-turns-" (random-uuid))
        asked* (promise)
        n*     (atom 0)
        b*     (atom (assoc (budget/initial {:max-turns 3 :wrap-up? true}) :judge :hivemind :plea-life-ms 1500
                            :ask-fn (fn [e] (deliver asked* e) nil)))
        run    (bba/make-bb-agentic-loop
                {:agent-id id :task "t" :chat-points? false :stall-ms 0 :parent-id "coordinator:lr" :budget b*
                 :clock (constantly 0) :time-budget-ms (* 3 hour) :shout-fn (constantly nil) :repeat-break 0
                 :tree-fn (constantly nil) :heavy-wait-fn (constantly nil)
                 :llm-fn (fn [_ state]
                           (cond (:budget/final? state) {:content "CUT SHORT"}
                                 (= 3 (swap! n* inc))
                                 (do (plead/open-plea! b* {:turns 20 :minutes 0 :reason "tests left"})
                                     (deref asked* 5000 nil)
                                     tool-call)
                                 (< @n* 7) tool-call
                                 :else     {:content "ALL DONE"}))})
        acted  (future (let [e (deref asked* 10000 nil)] (Thread/sleep 300) (answer! id (:ask-id e))))]
    (agentic/start! run {})
    (let [result (agentic/collect-response! run {:timeout-ms 20000})]
      {:outcome (:outcome-variant result) :calls @n* :answer (deref acted 5000 nil)})))

(deftest turns-granted-while-a-run-out-of-turns-waits-are-used
  (testing "granted beside the open request, not in answer to it"
    (let [{:keys [outcome calls answer]}
          (out-of-turns (fn [id _] (leases/grant! grant-port {:caller "coordinator:lr" :to id :turns 20})))]
      (is (true? (:ok answer)))
      (is (= :outcome/completed outcome))
      (is (= 7 calls))))
  (testing "nobody answers: it ends"
    (is (= {:outcome :outcome/max-turns :calls 3 :answer nil} (out-of-turns (constantly nil)))))
  (testing "a no ends it, whatever turns came before the no"
    (is (= :outcome/max-turns
           (:outcome (out-of-turns (fn [id ask-id]
                                     (leases/grant! grant-port {:caller "coordinator:lr" :to id :turns 20})
                                     (conv/deliver-response! ask-id "deny, stop here"))))))))

(deftest a-late-yes-to-an-expired-request-is-refused-on-the-last-call
  (let [now* (atom 0) in-final (promise) gate (promise)
        run  (bba/make-bb-agentic-loop
              {:agent-id (str "lr-expired-" (random-uuid)) :task "t" :chat-points? false :stall-ms 0 :max-turns 50
               :clock (fn [] @now*) :time-budget-ms 1000 :shout-fn (constantly nil)
               :tree-fn (constantly nil) :heavy-wait-fn (constantly nil)
               :llm-fn (fn [_ state]
                         (if (:budget/final? state)
                           (do (deliver in-final true) (deref gate 60000 nil) {:content "REPORT"})
                           (do (swap! now* + 2000) tool-call)))})]
    (agentic/start! run {})
    (try
      (is (deref in-final 60000 false))
      (let [answer (api/expired-ask-reply {:run-state (constantly {:live? true})
                                           :grant!    (fn [_ n] (api/grant-to-loop! run n))}
                                          "ask-1" "grant 20" {:agent-id "a"})]
        (deliver gate :go)
        (let [ran (:ling-run-id (agentic/collect-response! run {:timeout-ms 5000}))]
          (is (false? (:ok answer)))
          (is (= ran (:run-id answer)))
          (is (str/includes? (:error answer) "last-call"))
          (is (str/includes? (:error answer) ran))))
      (finally (deliver gate :go)))))

(deftest a-constraint-that-moves-nothing-is-not-applied
  (is (= {:applied? false :reason :at-its-hard-cap :max-turns 5}
         (bba/apply-constraints! (atom (budget/initial {:max-turns 5 :hard-cap 5})) {:max-turns 9})))
  (is (= {:applied? false :reason :run-is-on-its-last-call :max-turns 5}
         (bba/apply-constraints! (atom (budget/end (budget/initial {:max-turns 5}) 0)) {:max-turns 9})))
  (is (= [true 9] ((juxt :applied? :max-turns)
                   (bba/apply-constraints! (atom (budget/initial {:max-turns 5})) {:max-turns 9}))))
  (testing "minutes alone are something: turns at the hard cap, the clock run out"
    (let [b* (atom (assoc (budget/initial {:max-turns 5 :hard-cap 5})
                          :clock-fn (constantly (+ hour minute)) :time (tb/lease 0 hour)))]
      (is (= {:applied? true :max-turns 5 :minutes 15}
             (dissoc (bba/apply-constraints! b* {:max-turns 15}) :budget)))
      (is (= (* 15 minute) (tb/time-left (:time @b*) (+ hour minute)))))))

(deftest a-late-grant-says-what-it-really-gave
  (let [reply (fn [given]
                (api/expired-ask-reply {:run-state (constantly {:live? true}) :grant! (fn [_ _] given)}
                                       "ask-1" "grant 20" {:agent-id "a"}))]
    (testing "minutes and no turns"
      (let [answer (reply {:ok true :max-turns 5 :turns 0 :minutes 15})]
        (is (= [true 0 15] ((juxt :ok :granted :minutes) answer)))
        (is (str/includes? (:note answer) "0 of 20 turns"))
        (is (str/includes? (:note answer) "15 min"))))
    (testing "all of the turns"
      (let [answer (reply {:ok true :max-turns 25 :turns 20})]
        (is (= 20 (:granted answer)))
        (is (str/includes? (:note answer) "the grant of 20 turns was applied"))))))

(deftest a-yes-to-turns-past-the-deadline-brings-minutes-to-use-them
  (let [lease   (fn [now & [ceiling]]
                  (assoc (budget/initial {:max-turns 20}) :clock-fn (constantly now) :time (tb/lease 0 hour ceiling)))
        plead   (fn [budget now message]
                  (let [b* (atom budget)
                        p  (:opened (plead/open-plea! b* {:turns 20 :minutes 0 :reason "r"} {:run! (fn [_] nil)}))
                        r  (assoc (:plea/request p) :now now)]
                    (swap! b* plead/settled-budget (:plea/id p) r {:parsed (judge/parse-answer message)})
                    {:left (tb/time-left (:time @b*) now) :told (:content (first (plea/answer-notices! b*)))}))
        granted (fn [budget asked]
                  (let [entry {:budget* (atom budget) :parent-id "coordinator:lr" :run-id "r"}]
                    [(leases/grant! (assoc grant-port :entries (constantly {"kid" entry}))
                                    (merge {:caller "coordinator:lr" :to "kid"} asked))
                     (tb/time-left (:time @(:budget* entry)) (budget/now-ms budget))]))]
    (testing "answered with a yes to the request"
      (let [{:keys [left told]} (plead (lease (+ hour minute)) (+ hour minute) "yes")]
        (is (= (* 15 minute) left))
        (is (str/includes? told "15 min"))
        (is (str/includes? told "your clock had run out"))))
    (testing "at the very deadline too"
      (is (= (* 15 minute) (:left (plead (lease hour) hour "grant 20")))))
    (testing "in time a yes to turns gives turns only"
      (is (= minute (:left (plead (lease (- hour minute)) (- hour minute) "yes")))))
    (testing "named minutes stand"
      (is (= (* 5 minute) (:left (plead (lease (+ hour minute)) (+ hour minute) "grant 20 5m")))))
    (testing "a no gives nothing"
      (is (= 0 (:left (plead (lease (+ hour minute)) (+ hour minute) "deny")))))
    (testing "never past the ceiling"
      (is (= (* 4 minute) (:left (plead (lease (+ hour minute) (+ hour (* 5 minute) tb/hard-grace-ms))
                                        (+ hour minute) "yes")))))
    (testing "granted without a request: the supervisor reads it in the answer"
      (let [[answer left] (granted (lease (+ hour minute)) {:turns 20})]
        (is (= {:turns 20 :minutes 15.0} (:added answer)))
        (is (str/includes? (:note answer) "15.0 minutes"))
        (is (= (* 15 minute) left)))
      (is (nil? (:note (first (granted (lease 0) {:turns 20}))))))))

(deftest a-yes-to-turns-alone-saves-a-run-at-its-deadline
  (is (= {:outcome :outcome/completed :last-call-at nil :plea-open? false}
         (run-with-plea {:answer-at (* 190 minute) :asks {:turns 20 :minutes 0}}))))
