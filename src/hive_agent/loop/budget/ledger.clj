;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget.ledger
  "The process-wide registry of LIVE turn leases, and the conserved transfer
   of turns between relatives.

   A run registers the budget atom its kernel reads when it starts and leaves
   when it ends (hive-agent.loop.bb-agentic, hive-agent.loop.core), so every
   entry here is a lease someone is spending:

     agent-id -> {:budget* atom :parent-id str? :project-id str?}

   A LOAN creates no turns. The lender's :granted, :hard-cap and :ceiling go
   down by n and the borrower's go up by the same n, so a borrower can never
   use a loan to climb past what the two leases allowed together. The lender
   keeps a reserve. A loan is recorded under :loans on both leases and never
   under :extensions, so it spends no extension request.

   The amount is computed INSIDE the swap! on the lender, and the borrower is
   credited with what that swap! took, so concurrent borrowers cannot
   overdraw a lender.

   Only relatives lend: a parent, a child or a sibling, by the rules of
   hive-agent.swarm.kinship. A coordinator holds no lease, so there is nothing
   to borrow from it: a ling pleads instead (request_turns without
   borrow_from). A lease a supervisor closed takes no loan either.

   Stratification:
     L1  reserve .. lease-row, parent-links           pure
     L2  register!, deregister!, lookup, leases, borrow!
   Every L2 fn takes the registry as an optional first argument (borrow!: a
   ports map), so tests run on their own."
  (:require [clojure.string :as str]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.time-budget :as tb]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-agent.swarm.kinship :as kinship]))

;; =============================================================================
;; L1: one lease
;; =============================================================================

(def min-reserve
  "Turns a lender always keeps, however small its lease."
  5)

(defn reserve
  "Turns the lease `budget` never lends: its low-water threshold, at least
   `min-reserve`. Pure."
  [budget]
  (max (long min-reserve) (long (budget/warn-threshold budget))))

(defn spare
  "Turns `budget` could lend now: what is left minus the reserve, never
   negative. Pure."
  [budget]
  (max 0 (- (budget/remaining budget) (reserve budget))))

(defn loan-size
  "Turns a request for `asked` really takes from `budget`: at most `spare`,
   and never more than its hard cap or ceiling hold, so no bound of the lease
   goes negative. Pure."
  [budget asked]
  (->> [asked (spare budget) (:hard-cap budget) (:ceiling budget)]
       (remove nil?)
       (apply min)
       (max 0)
       long))

(defn- move
  "`budget` with `delta` turns added to its grant, hard cap and ceiling (an
   absent bound stays absent), and `loan` recorded at the lease's own turn."
  [budget delta loan]
  (-> budget
      (update :granted + delta)
      (update :hard-cap #(some-> % (+ delta)))
      (update :ceiling #(some-> % (+ delta)))
      (update :loans (fnil conj [])
              (merge {:turn (long (:used budget 0))}
                     loan
                     {:turns (abs (long delta))}))))

(defn debit
  "`budget` after lending `n` turns as `loan` {:from :to :reason}. Pure."
  [budget n loan]
  (move budget (- (long n)) loan))

(defn credit
  "`budget` after receiving `n` turns as `loan` {:from :to :reason}. Pure."
  [budget n loan]
  (move budget (long n) loan))

(defn- minutes [ms] (/ (Math/round (/ ms 6000.0)) 10.0))

(defn minutes-left
  "Minutes until the lease's clock runs out, one decimal, never negative; nil
   when the run has no clock. Read on the lease's own clock, else at `now`."
  [budget now]
  (some-> (tb/time-left (:time budget) (budget/now-ms budget now)) minutes))

(defn- plea-row
  [{:plea/keys [ask-id expires-at request]} now]
  (cond-> (merge {:ask-id ask-id} (select-keys request [:turns :minutes :reason]))
    expires-at (assoc :seconds-left (max 0 (quot (- (long expires-at) (long now)) 1000)))))

(defn- context-used-pct
  "Presentation only: the percentage of the measured share, or unknown."
  [{:keys [share]}]
  (if share (long (Math/floor (* 100.0 (double share)))) "unknown"))

(m/=> context-used-pct [:=> [:cat [:maybe :map]] [:or :int [:= "unknown"]]])

(defn lease-row
  "The registry entry of `agent-id` as a row a supervisor reads at `now`:
   {:agent :parent :project :used :granted :remaining :hard-cap :spare}, plus
   :minutes-left when the run has a clock, :minutes-uncharged once waiting was
   kept off it, :context-used-pct when the loop reports context, and :plea\n   when one is open. Reads the entry's budget atom once."
  [agent-id {:keys [budget* parent-id project-id context]} now]
  (let [b    @budget*
        left (minutes-left b now)
        free (if-let [t (:time b)] (tb/uncharged-ms t (budget/now-ms b now)) 0)]
    (cond-> {:agent     agent-id
             :parent    parent-id
             :project   project-id
             :used      (long (:used b 0))
             :granted   (budget/limit b)
             :remaining (budget/remaining b)
             :hard-cap  (:hard-cap b)
             :spare     (spare b)}
      context     (assoc :context-used-pct (context-used-pct (context)))
      left        (assoc :minutes-left left)
      (pos? free) (assoc :minutes-uncharged (minutes free))
      (:plea b)   (assoc :plea (plea-row (:plea b) now)))))

;; =============================================================================
;; L1: relatives
;; =============================================================================

(defn parent-links
  "{child parent} of the registry `entries`. Pure."
  [entries]
  (into {} (keep (fn [[id {:keys [parent-id]}]] (when parent-id [id parent-id])))
        entries))

(defn coordinator?
  "True when `id` names a coordinator (`coordinator` or `coordinator:<x>`),
   which holds no lease. Pure."
  [id]
  (let [s (str id)]
    (or (= "coordinator" s) (str/starts-with? s "coordinator:"))))

;; =============================================================================
;; L2: the registry
;; =============================================================================

(defonce ^:private live-leases
  ;; agent-id -> {:budget* atom :parent-id str? :project-id str? :run-id str?}
  (atom {}))

(defn register!
  "Record the lease `entry` {:budget* atom :parent-id :project-id} of
   `agent-id`'s starting run. A later run under the same id replaces it. A nil
   id or an entry without a budget atom is not recorded. Returns nil."
  ([agent-id entry] (register! live-leases agent-id entry))
  ([registry agent-id entry]
   (when (and agent-id (:budget* entry))
     (swap! registry assoc agent-id
            (select-keys entry [:budget* :parent-id :project-id :run-id :context])))
   nil))

(defn deregister!
  "Forget `agent-id`'s lease. With `budget*`, only when that is the atom
   registered: a run that ends late never drops its successor's lease.
   Returns nil."
  ([agent-id]
   (swap! live-leases dissoc agent-id)
   nil)
  ([agent-id budget*] (deregister! live-leases agent-id budget*))
  ([registry agent-id budget*]
   (swap! registry (fn [m]
                     (if (identical? budget* (:budget* (get m agent-id)))
                       (dissoc m agent-id)
                       m)))
   nil))

(defn track-run!
  "Register the lease of a starting run: `run` is its record {:agent-id
   :budget* :finished? atom :context fn?}, `config` its merged config
   {:parent-id :project-id}. :context, when the loop has one, answers how full
   the run is (hive-agent.loop.run-context/fullness). The run's end deregisters
   it; a run that already ended (an abort during start) has passed that point,
   so it is taken off again here. Returns nil."
  [{:keys [agent-id budget* finished? scope context]} {:keys [parent-id project-id]}]
  (register! agent-id (cond-> {:budget*    budget*
                               :run-id     (:run-id scope)
                               :parent-id  (some-> parent-id str)
                               :project-id (some-> project-id str)}
                        context (assoc :context context)))
  (when @finished?
    (deregister! agent-id budget*)))

(defn entries
  "Every live entry, {agent-id entry}."
  ([] (entries live-leases))
  ([registry] @registry))

(defn lookup
  "`agent-id`'s live entry, or nil."
  ([agent-id] (lookup live-leases agent-id))
  ([registry agent-id] (get @registry agent-id)))

(defn leases
  "One `lease-row` per live lease, by agent id."
  ([] (leases live-leases))
  ([registry] (leases registry (System/currentTimeMillis)))
  ([registry now]
   (mapv (fn [[id entry]] (lease-row id entry now)) (sort-by key @registry))))

;; =============================================================================
;; L2: the loan
;; =============================================================================

(def max-notice-reason
  "Longest reason the lender's notice quotes."
  500)

(defn loan-notice
  "What the lender's ling is told about a loan. Pure."
  [{:keys [borrower turns reason lender-left]}]
  (let [reason (str reason)]
    (str borrower " borrowed " turns " turns from you: "
         (subs reason 0 (min (count reason) (long max-notice-reason)))
         ". You have " lender-left " left.")))

(defn say-notify!
  "The default :notify! port: queue `text` for the running ling `to`, from the
   agent `from`, through hive-agent.flow/say! (resolved late: the flow is not
   a load-time dependency of the loop). True when it was queued."
  [{:keys [to from text]}]
  (boolean
   (when-let [say! (requiring-resolve 'hive-agent.flow/say!)]
     (:sent? (say! {:agent-id to :text text :origin (inbox/agent-origin from)})))))

(defn- notified?
  "Tell the lender; a port that throws costs the notice, never the loan."
  [notify! message]
  (try (boolean (notify! message))
       (catch Throwable t
         (log/warn t "[ledger] lender not told of a loan" (select-keys message [:to :from]))
         false)))

(defn- asked-turns
  "`turns` as a positive long, or nil when it asks for none."
  [turns]
  (when (and (number? turns) (>= turns 1))
    (long (min turns 100000))))

(defn- resolve-lender
  "The agent id `lender` names for `borrower`: \"parent\" is its parent, or the
   live run that continues a parent whose own run ended."
  [entries borrower lender]
  (let [lender (some-> lender str str/trim not-empty)
        parent (:parent-id (get entries borrower))]
    (cond
      (not= "parent" lender) lender
      (get entries parent)   parent
      :else                  (or (->> (kinship/lineage (parent-links entries) borrower)
                                      first
                                      (filter entries)
                                      last)
                                 parent))))

(defn- refusal
  "Why `borrower` cannot borrow `asked` turns from `lender` (already
   resolved), or nil when it may try. A lender without a lease is reported
   before kinship: the ledger forgets whose child an ended run was."
  [entries borrower lender asked]
  (cond
    (nil? (get entries borrower))
    (str (or borrower "the borrower") " has no live turn lease to credit")

    (:closed @(:budget* (get entries borrower)))
    "your supervisor closed this lease, so no loan can extend it: finish and report"

    (nil? asked)
    "say how many turns to borrow: a whole number, at least 1"

    (nil? lender)
    "no lender: name a relative with a live lease, or \"parent\" when you have one"

    (coordinator? lender)
    (str lender " is a coordinator and holds no turn lease to lend. Plead instead: call "
         "request_turns without borrow_from")

    (nil? (get entries lender))
    (str lender " has no live turn lease (its run ended, has not started, or no such ling)")

    (not (contains? (kinship/lenders (parent-links entries) borrower [lender])
                    (kinship/canonical-id lender)))
    (str lender " is not your parent, child or sibling; only relatives lend turns")))

(defn- take-turns!
  "Debit the lender's atom by what it can spare of `asked`, decided inside the
   swap!. {:taken n :budget lender-after}."
  [budget* asked loan]
  (let [[before after] (swap-vals! budget* (fn [b]
                                             (let [n (loan-size b asked)]
                                               (if (pos? n) (debit b n loan) b))))]
    {:taken (- (budget/limit before) (budget/limit after)) :budget after}))

(defn- transfer!
  "Move up to `asked` turns between two live leases and tell the lender."
  [notify! entries {:keys [borrower lender asked reason]}]
  (let [loan   {:from lender :to borrower :reason reason}
        {taken :taken lent :budget} (take-turns! (:budget* (get entries lender)) asked loan)
        left   (budget/remaining lent)]
    (if-not (pos? taken)
      {:ok? false
       :reason (str lender " has nothing to spare: " left " turns left, and it keeps "
                    (reserve lent) " in reserve")}
      (let [credited (swap! (:budget* (get entries borrower)) credit taken loan)
            text     (loan-notice {:borrower borrower :turns taken :reason reason
                                   :lender-left left})]
        {:ok?         true
         :turns       taken
         :lender      lender
         :lender-left left
         :budget      credited
         :notified?   (notified? notify! {:to lender :from borrower :text text})}))))

(defn borrow!
  "Move turns from the lease of `lender` to the lease of `borrower`.

     {:borrower agent-id :lender agent-id-or-\"parent\" :turns n :reason str}
       -> {:ok? true :turns n :lender id :lender-left m :budget borrower-after
           :notified? bool}
        | {:ok? false :reason str}

   :turns in the answer is what really moved: the turns asked for, or what
   the lender could spare when that is less. Never throws. `ports` is
   {:registry atom :notify! (fn [{:to :from :text}] -> queued?)}, each
   optional."
  ([request] (borrow! {} request))
  ([{:keys [registry notify!] :or {registry live-leases notify! say-notify!}}
    {:keys [borrower lender turns reason]}]
   (try
     (let [entries  @registry
           borrower (some-> borrower str)
           lender   (resolve-lender entries borrower lender)
           asked    (asked-turns turns)]
       (if-let [why (refusal entries borrower lender asked)]
         {:ok? false :reason why}
         (transfer! notify! entries
                    {:borrower borrower :lender lender :asked asked
                     :reason   (or (not-empty (str/trim (str reason))) "no reason given")})))
     (catch Throwable t
       (log/warn t "[ledger] borrow! failed" {:borrower borrower :lender lender})
       {:ok? false :reason (str "the loan failed: " (ex-message t))}))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Loan
  [:map [:from {:optional true} [:maybe :string]] [:to {:optional true} [:maybe :string]]
   [:reason {:optional true} [:maybe :string]] [:turn {:optional true} :int]])

(def Entries
  "Registry entries as the pure relation fns read them."
  [:map-of :string [:map [:parent-id {:optional true} [:maybe :string]]]])

(def Turns [:int {:min 0}])

(m/=> reserve [:=> [:cat budget/TurnBudget] [:int {:min 5}]])
(m/=> spare [:=> [:cat budget/TurnBudget] Turns])
(m/=> loan-size [:=> [:cat budget/TurnBudget Turns] Turns])
(m/=> debit [:=> [:cat :map Turns Loan] :map])
(m/=> credit [:=> [:cat :map Turns Loan] :map])
(m/=> parent-links [:=> [:cat Entries] [:map-of :string :string]])
(m/=> borrow! [:function
               [:=> [:cat :map] [:map [:ok? :boolean]]]
               [:=> [:cat :map :map] [:map [:ok? :boolean]]]])
