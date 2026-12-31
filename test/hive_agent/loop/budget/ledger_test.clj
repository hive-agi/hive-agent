(ns hive-agent.loop.budget.ledger-test
  "The live lease ledger: a loan is conserved, a lender keeps its reserve,
   concurrent borrowers never overdraw, only relatives lend, and a run is on
   the ledger exactly while it is live."
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-contracts.agent.ports :as agentic]))

(defn- lease
  ([granted used] (lease granted used {}))
  ([granted used opts]
   (budget/mark-used (budget/initial (merge {:max-turns granted} opts)) used)))

(defn- family
  "A registry of lings under coordinator:c: `lead` with children `kid-a` and
   `kid-b`, its sibling `peer`, and `stranger` of another coordinator."
  [budgets]
  (atom (into {} (map (fn [[id parent]]
                        [id {:budget*   (atom (get budgets id (lease 100 0)))
                             :parent-id parent :project-id "p"}]))
              {"lead" "coordinator:c" "peer" "coordinator:c" "kid-a" "lead" "kid-b" "lead"
               "stranger" "coordinator:other" "orphan" nil})))

(defn- lease-of [registry id] @(:budget* (get @registry id)))

(defn- quiet [registry] {:registry registry :notify! (constantly true)})

(def ^:private bounds [:granted :hard-cap :ceiling])

(defn- totals
  "The sum of each bound over the leases of `ids`; nil when none has it."
  [registry ids]
  (mapv (fn [k] (some->> (keep #(k (lease-of registry %)) ids) seq (reduce +))) bounds))

;; =============================================================================
;; Pure layer
;; =============================================================================

(deftest a-lender-keeps-its-reserve
  (testing "the reserve is the low-water threshold, at least five turns"
    (is (= 25 (ledger/reserve (lease 100 0))))
    (is (= 5 (ledger/reserve (lease 8 0)))))
  (testing "spare is what is left above it, never negative"
    (is (= 75 (ledger/spare (lease 100 0))))
    (is (= 15 (ledger/spare (lease 100 60))))
    (is (= 0 (ledger/spare (lease 100 90))))))

(deftest a-loan-moves-every-bound-and-spends-no-extension
  (let [b    (lease 40 10)
        loan {:from "a" :to "b" :reason "r"}
        out  (ledger/debit b 7 loan)
        in   (ledger/credit b 7 loan)]
    (is (= [33 153 793] (map out bounds)))
    (is (= [47 167 807] (map in bounds)))
    (is (= [{:from "a" :to "b" :reason "r" :turn 10 :turns 7}] (:loans out) (:loans in)))
    (is (= [] (:extensions out) (:extensions in)))
    (is (= (budget/extensions-left b) (budget/extensions-left in))))
  (testing "an absent bound stays absent"
    (let [b (lease 40 0 {:hard-cap nil :ceiling nil})]
      (is (= [33 nil nil] (map (ledger/debit b 7 {}) bounds)))
      (is (= [47 nil nil] (map (ledger/credit b 7 {}) bounds))))))

(deftest a-row-shows-the-clock-and-the-plea
  (let [now 1000000
        b   (assoc (lease 40 10)
                   :time {:time/deadline (+ now 90000)}
                   :plea {:plea/ask-id "ask-1" :plea/expires-at (+ now 30000)
                          :plea/request {:turns 20 :reason "more files" :progress "half"}})
        row #(ledger/lease-row "x" {:budget* (atom %) :parent-id "lead" :project-id "p"} now)]
    (is (= {:agent "x" :parent "lead" :project "p" :used 10 :granted 40 :remaining 30
            :hard-cap 160 :spare 20 :minutes-left 1.5
            :plea {:ask-id "ask-1" :turns 20 :reason "more files" :seconds-left 30}}
           (row b)))
    (is (not-any? #{:minutes-left :plea} (keys (row (lease 40 10)))))
    (is (= 0.0 (:minutes-left (row (assoc-in b [:time :time/deadline] (dec now))))))))

;; =============================================================================
;; Borrowing
;; =============================================================================

(deftest a-sibling-lends-and-is-told
  (let [registry (family {"kid-a" (lease 10 8)})
        told     (atom [])
        r        (ledger/borrow! {:registry registry
                                  :notify!  (fn [m] (swap! told conj m) true)}
                                 {:borrower "kid-a" :lender "kid-b" :turns 20 :reason "two files left"})]
    (is (= {:ok? true :turns 20 :lender "kid-b" :lender-left 80 :notified? true}
           (dissoc r :budget)))
    (is (= 22 (budget/remaining (:budget r)) (budget/remaining (lease-of registry "kid-a"))))
    (is (= [{:to "kid-b" :from "kid-a"
             :text "kid-a borrowed 20 turns from you: two files left. You have 80 left."}]
           @told))))

(deftest parent-names-the-borrowers-parent
  (let [registry (family {})
        r        (ledger/borrow! (quiet registry) {:borrower "kid-a" :lender "parent" :turns 5 :reason "r"})]
    (is (= ["lead" 5] ((juxt :lender :turns) r)))))

(deftest the-live-run-of-a-resumed-parent-lends
  (let [registry (family {})]
    (swap! registry #(-> % (assoc "lead-wg1" (get % "lead")) (dissoc "lead")))
    (is (= ["lead-wg1" 5]
           ((juxt :lender :turns)
            (ledger/borrow! (quiet registry)
                            {:borrower "kid-a" :lender "parent" :turns 5 :reason "r"}))))))

(deftest a-closed-lease-takes-no-loan
  (let [registry (family {})]
    (swap! (:budget* (get @registry "kid-a")) budget/close "stop here")
    (let [r (ledger/borrow! (quiet registry) {:borrower "kid-a" :lender "lead" :turns 5 :reason "r"})]
      (is (false? (:ok? r)))
      (is (str/includes? (:reason r) "closed this lease")))
    (is (= 100 (:granted (lease-of registry "lead"))))))

(deftest a-loan-is-cut-to-what-the-lender-can-spare
  (let [registry (family {"lead" (lease 100 60)})]
    (is (= 15 (:turns (ledger/borrow! (quiet registry)
                                      {:borrower "kid-a" :lender "lead" :turns 1000 :reason "r"}))))
    (is (= 25 (budget/remaining (lease-of registry "lead"))) "the reserve stays")))

(deftest refusals-say-why-and-move-nothing
  (let [registry (family {"kid-b" (lease 20 18)})
        before   (update-vals @registry (comp deref :budget*))
        refused  (fn [req] (ledger/borrow! (quiet registry) (merge {:borrower "kid-a" :turns 5 :reason "r"} req)))]
    (are [req words] (let [r (refused req)]
                       (and (false? (:ok? r)) (str/includes? (:reason r) words)))
      {:lender "coordinator:c"}              "Plead instead"
      {:borrower "lead" :lender "parent"}    "Plead instead"
      {:lender "peer"}                       "only relatives"
      {:lender "kid-a"}                      "only relatives"
      {:lender "ghost"}                      "no live turn lease"
      {:lender nil}                          "no lender"
      {:borrower "orphan" :lender "parent"}  "no lender"
      {:borrower "ghost" :lender "lead"}     "no live turn lease to credit"
      {:lender "kid-b"}                      "nothing to spare"
      {:lender "lead" :turns 0}              "at least 1"
      {:lender "lead" :turns -3}             "at least 1"
      {:lender "lead" :turns nil}            "at least 1")
    (is (= before (update-vals @registry (comp deref :budget*))))))

(deftest a-notice-that-fails-costs-the-notice-not-the-loan
  (let [registry (family {})
        r        (ledger/borrow! {:registry registry :notify! (fn [_] (throw (ex-info "down" {})))}
                                 {:borrower "kid-a" :lender "lead" :turns 5 :reason "r"})]
    (is (= [true 5 false] ((juxt :ok? :turns :notified?) r)))
    (is (= 105 (:granted (lease-of registry "kid-a"))))))

(def ^:private gen-lease
  (gen/let [granted (gen/choose 1 200)
            used    (gen/choose 0 200)
            cap     (gen/one-of [(gen/return nil) (gen/choose 0 400)])
            ceiling (gen/one-of [(gen/return nil) (gen/choose 0 800)])]
    (lease granted (min used granted)
           {:hard-cap (some-> cap (+ granted)) :ceiling (some-> ceiling (+ granted))})))

(defspec a-loan-conserves-the-leases 200
  (prop/for-all [from gen-lease, to gen-lease, asked (gen/choose 1 400)]
    (let [n    (ledger/loan-size from asked)
          loan {:from "a" :to "b" :reason "r"}
          out  (ledger/debit from n loan)
          in   (ledger/credit to n loan)]
      (and (<= 0 n asked)
           (every? (fn [k] (= (+ (or (k from) 0) (or (k to) 0))
                              (+ (or (k out) 0) (or (k in) 0)
                                 ;; a bound only one lease has moves on that lease alone
                                 (if (and (k from) (nil? (k to))) n 0)
                                 (if (and (k to) (nil? (k from))) (- n) 0))))
                   bounds)
           (every? #(or (nil? %) (nat-int? %)) (map out bounds))
           (or (zero? n) (>= (budget/remaining out) (ledger/reserve from)))))))

(defspec concurrent-borrowers-never-overdraw 60
  (prop/for-all [granted (gen/choose 10 200)
                 used    (gen/choose 0 100)
                 asks    (gen/vector (gen/choose 1 60) 2 10)]
    (let [registry (family {"lead" (lease granted (min used granted))})
          before   (totals registry ["lead" "kid-a" "kid-b"])
          start    (lease-of registry "lead")
          gate     (promise)
          loans    (mapv (fn [n who]
                           (future @gate
                                   (ledger/borrow! (quiet registry)
                                                   {:borrower who :lender "lead" :turns n :reason "r"})))
                         asks (cycle ["kid-a" "kid-b"]))
          _        (deliver gate :go)
          moved    (reduce + (keep :turns (mapv deref loans)))
          after    (lease-of registry "lead")]
      (and (= before (totals registry ["lead" "kid-a" "kid-b"]))
           (= moved (- (:granted start) (:granted after)))
           (or (zero? moved) (>= (budget/remaining after) (ledger/reserve after)))))))

;; =============================================================================
;; The registry, and the runs that enter and leave it
;; =============================================================================

(deftest a-late-exit-never-drops-the-next-runs-lease
  (let [registry (atom {}) old (atom (lease 5 0)) new (atom (lease 5 0))]
    (ledger/register! registry "x" {:budget* old})
    (ledger/register! registry "x" {:budget* new})
    (ledger/deregister! registry "x" old)
    (is (identical? new (:budget* (ledger/lookup registry "x"))))
    (ledger/deregister! registry "x" new)
    (is (nil? (ledger/lookup registry "x")))
    (ledger/register! registry nil {:budget* new})
    (ledger/register! registry "y" {})
    (is (= {} (ledger/entries registry)))))

(defn- start-run!
  "A started bb loop over `llm-fn` under a fresh agent id: [id loop]."
  [llm-fn]
  (let [id (str "ledger-run-" (random-uuid))
        lp (bba/make-bb-agentic-loop
            {:agent-id id :parent-id "lead" :project-id "p" :task "t" :llm-fn llm-fn
             :shout-fn (fn [& _] nil) :chat-points? false :stall-ms 0
             :turn-budget {:initial 7}})]
    (agentic/start! lp {})
    [id lp]))

(defn- held-then
  "An llm-fn that waits for `gate`, then calls `answer`."
  [gate answer]
  (fn [_ _] (deref gate 10000 nil) (answer)))

(deftest a-run-is-on-the-ledger-while-it-lives
  (doseq [[ending answer] {:outcome/completed (fn [] {:content "done"})
                           :outcome/error     (fn [] (throw (ex-info "provider exploded" {})))}]
    (testing ending
      (let [gate    (promise)
            [id lp] (start-run! (held-then gate answer))
            entry   (ledger/lookup id)]
        (is (= ["lead" "p" 7] [(:parent-id entry) (:project-id entry) (:granted @(:budget* entry))]))
        (deliver gate :go)
        (is (= ending (:outcome-variant (agentic/collect-response! lp {:timeout-ms 5000}))))
        (is (nil? (ledger/lookup id)))))))

(deftest an-aborted-run-leaves-the-ledger
  (let [gate    (promise)
        [id lp] (start-run! (held-then gate (fn [] {:content "late"})))]
    (is (some? (ledger/lookup id)))
    (agentic/abort! lp)
    (is (nil? (ledger/lookup id)))
    (deliver gate :go)))

(deftest a-run-that-ended-during-start-is-not-left-behind
  (let [id (str "ledger-run-" (random-uuid)) b (atom (lease 5 0))]
    (ledger/track-run! {:agent-id id :budget* b :finished? (atom true)} {:parent-id "lead"})
    (is (nil? (ledger/lookup id)))))

(deftest the-kernel-spends-borrowed-turns
  (let [gate    (promise)
        calls   (atom 0)
        [id lp] (start-run! (fn [_ _]
                              (deref gate 10000 nil)
                              (if (< (swap! calls inc) 9)
                                {:tool_calls [{:id "t" :function {:name "noop" :arguments (str "{\"n\":" @calls "}")}}]}
                                {:content "done"})))
        lender  (str id "-kid")]
    (ledger/register! lender {:budget* (atom (lease 40 0)) :parent-id id})
    (try
      (is (= 4 (:turns (ledger/borrow! {:notify! (constantly true)}
                                       {:borrower id :lender lender :turns 4 :reason "r"}))))
      (deliver gate :go)
      (let [r (agentic/collect-response! lp {:timeout-ms 5000})]
        (is (= [:outcome/completed 9] ((juxt :outcome-variant :turns) r))
            "nine turns on a lease of seven"))
      (finally (ledger/deregister! lender)))))

(deftest a-running-lender-is-told-in-its-own-conversation
  (let [gate    (promise)
        seen    (atom [])
        [id lp] (start-run! (fn [_ state]
                              (swap! seen conj (mapv :content (:budget/notices state)))
                              (deref gate 10000 nil)
                              (if (= 1 (count @seen))
                                {:tool_calls [{:id "t" :function {:name "noop" :arguments "{}"}}]}
                                {:content "done"})))
        kid     (str id "-kid")]
    (ledger/register! kid {:budget* (atom (lease 5 4)) :parent-id id})
    (try
      (let [r (ledger/borrow! {:borrower kid :lender "parent" :turns 1 :reason "one more"})]
        (is (= [true 1 true] ((juxt :ok? :turns :notified?) r))))
      (deliver gate :go)
      (agentic/collect-response! lp {:timeout-ms 5000})
      (is (some #(str/includes? (str %) (str kid " borrowed 1 turns from you: one more."))
                (flatten @seen)))
      (finally (ledger/deregister! kid)))))
