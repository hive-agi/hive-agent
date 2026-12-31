;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget
  "A ling's turn budget is a LEASE, not a cap.

   Before this namespace a run had one scalar, :max-turns, and a run that
   exhausted it stopped mid-task with its findings unposted. Raising the
   scalar hides the truncation for cheap models and creates a cost problem
   for expensive ones, so the budget is
   now a VALUE that can be extended, and every extension is a decision with a
   rationale on record.

   Single source: one TurnBudget value, held in one atom, read by both loop
   kernels (bb-ling and loop.core) on every iteration. The `request_turns`
   tool, the kernel's own exhaustion check and IAgenticLoop/constrain! all
   go through `request!` on that same atom. There is no second counter.

   Cardinality (design canon): the VERDICT set is closed, so it is an ADT;
   the JUDGE set is open (a policy, another agent, the swarm, a human later),
   so it is a multimethod keyed by the budget's :judge. :policy ships here and
   is the default; :llm lives in hive-agent.loop.budget.llm-judge and
   :hivemind in hive-agent.loop.budget.hivemind-judge (both JVM only).

   A lease nobody can see is not a lease. The kernels hand the model a
   low-water notice once per grant (`should-warn?` / `warning-notice`) while
   it still has turns to spend on the answer, because `request_turns` asks
   the model to notice it is running short and nothing else tells it what is
   left.

   More turns is not always the right grant. When a run burns a whole lease
   without ever asking, the evidence points at the model rather than at the
   budget, so a configured :escalation-ladder lets a judge answer
   :verdict/escalate: turns for a SUCCESSOR on a stronger model, plus one
   handover turn for the incumbent. Absent a ladder nothing escalates and
   behaviour is exactly as before.

   The DEFAULT judge is :vitals, because a fixed number is the wrong
   question. At exhaustion the kernel hands the judge the run's vitals
   (hive-agent.loop.vitals: novelty, failure rate, the most repeated call)
   over the last lease. A LIVE run is granted another lease, and when the
   lease's own bounds are all that stop it, the bounds grow, up to :ceiling.
   A STUCK run, or one the vitals cannot read, goes up to the :hivemind
   judge when one is wired: a coordinator decides there to grant, kill,
   respawn, escalate, or defer to a peer hivemind. Without one, a stuck run
   escalates on the ladder or is denied with the diagnosis as its
   rationale, and an unreadable one gets the :policy answer.

   Past its own bounds a run may still PLEAD: its request goes to the
   supervisor (hive-agent.loop.budget.plead) while it keeps working. A
   supervisor's yes grows the bounds up to :ceiling, its no closes the lease
   (`close`). The run's clock, when it has one, is the :time lease
   (hive-agent.loop.time-budget) on this same value.

   bb-runtime clean: hive-dsl.adt only, no malli, no host."
  (:require [hive-dsl.adt :as adt :refer [defadt adt-case]]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.vitals :as vitals]
            [clojure.string :as str]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; L0: data
;; =============================================================================

(defadt BudgetVerdict
  "What a judge answered to a turn-extension request.

   Variants:
     :verdict/granted  : :turns more turns, possibly fewer than asked (clamped
                         to the hard cap); :rationale says why. Optional
                         :minutes extends the run's clock (:time) as well;
                         :verdict/split? asks the run to hand its work out
     :verdict/denied   : no more turns; :rationale says why
     :verdict/escalate : :turns more turns AND the run should continue on
                         :model instead of the one that ran out. More turns
                         for the same model is the wrong answer when the
                         evidence is that the model cannot do the task."
  [:verdict/granted  {:turns int? :rationale string? :judge keyword?}]
  [:verdict/denied   {:rationale string? :judge keyword?}]
  [:verdict/escalate {:turns int? :model string? :rationale string? :judge keyword?}])

(def default-initial-turns
  "The first grant of a run whose spawn names no size. Chosen from the recorded
   runs: 4% of those that ended by themselves needed more, against 17% at 50."
  80)

(def default-turn-ceiling
  "The :ceiling of a run whose spawn names no size. It does not follow the first
   grant: past about this many turns the answer is another strategy (split the
   work, respawn), not a longer lease."
  1000)

(def default-max-extensions 3)

(def default-warn-pct
  "Percent of the current grant that, once it is all that remains, arms the
   low-water notice. Integer percent keeps the arithmetic bb- and cljs-clean."
  25)

(def min-warn-turns
  "The notice never fires with fewer turns left than this, however small the
   grant: below it there is no time left to act on the warning."
  3)

(def default-escalate-after
  "How many extension entries must already stand before the escalation rule
   fires. Zero means the first exhaustion escalates, which is what an
   operator who configured a ladder at all is asking for."
  0)

(defn default-hard-cap
  "Four leases of the initial grant: the cap no judge may exceed unless the
   caller sets :hard-cap explicitly, or the :vitals judge grows it for a
   run that is still making progress."
  [initial]
  (* 4 initial))

(defn default-ceiling
  "How far the :vitals judge may grow the hard cap for a live run: twenty leases
   of the first grant `max-turns` a spawn names, `default-turn-ceiling` when it
   names none (nil). A nil :ceiling on the lease = no limit on growth."
  [max-turns]
  (if max-turns (* 20 max-turns) default-turn-ceiling))

(defn initial
  "Build a TurnBudget from spawn-time options. Every key optional.

     :max-turns          initial grant (default 80)
     :hard-cap           cap on the grant, nil = unbounded (default 4x initial)
     :ceiling            how far :vitals may grow the hard cap for a live
                         run, nil = no limit (default 20x :max-turns, and
                         `default-turn-ceiling` without one)
     :max-extensions     how many grants may be recorded (default 3)
     :judge              judge key or fn (default :vitals)
     :vitals-thresholds  overrides of hive-agent.loop.vitals/default-thresholds
     :wrap-up?           run one wrap-up turn when finally exhausted (default true)
     :warn-pct           percent of the grant left that arms the low-water
                         notice (default 25)
     :model              the model this run is on, the ladder's cursor
     :escalation-ladder  models cheapest-first; absent, nothing escalates
     :escalate-after     extension entries required before escalating (default 0)

   Judge-specific keys (:judge-model, :judge-provider, :context-fn, and the
   hivemind judge's :ask-fn / :judge-to / :judge-from / :ask-timeout-ms) ride
   along untouched for the judge that reads them."
  [{:keys [max-turns hard-cap max-extensions judge wrap-up? warn-pct
           model escalation-ladder escalate-after] :as opts}]
  (let [initial (long (or max-turns default-initial-turns))]
    (merge (select-keys opts [:judge-model :judge-provider :context-fn :vitals-thresholds
                              :ask-fn :judge-to :judge-from :ask-timeout-ms])
           {:granted           initial
            :initial           initial
            :used              0
            :hard-cap          (if (contains? opts :hard-cap) hard-cap (default-hard-cap initial))
            :ceiling           (if (contains? opts :ceiling) (:ceiling opts) (default-ceiling max-turns))
            :max-extensions    (long (or max-extensions default-max-extensions))
            :judge             (or judge :vitals)
            :wrap-up?          (if (contains? opts :wrap-up?) (boolean wrap-up?) true)
            :warn-pct          (long (or warn-pct default-warn-pct))
            :warned-at         #{}
            :model             model
            :escalation-ladder (vec escalation-ladder)
            :escalate-after    (long (or escalate-after default-escalate-after))
            :escalate-to       nil
            :extensions        []})))

;; =============================================================================
;; L1: pure calculations
;; =============================================================================

(defn limit
  "Turns this budget currently allows."
  [budget]
  (long (:granted budget 0)))

(defn remaining
  "Turns left under the current grant, never negative."
  [budget]
  (max 0 (- (limit budget) (long (:used budget 0)))))

(defn exhausted?
  "True once `used` turns have consumed the grant."
  ([budget] (exhausted? budget (:used budget 0)))
  ([budget used] (>= (long used) (limit budget))))

(defn headroom
  "Turns a judge may still add before the hard cap, nil when unbounded."
  [budget]
  (when-let [cap (:hard-cap budget)]
    (max 0 (- (long cap) (limit budget)))))

(defn extensions-left
  [budget]
  (max 0 (- (long (:max-extensions budget 0)) (count (:extensions budget)))))

(defn extension-possible?
  "True when a further request could still add turns: a request left AND
   headroom under the hard cap. False means the grant in hand is the whole
   remaining run, and the notice says so instead of inviting a doomed ask."
  [budget]
  (and (pos? (extensions-left budget))
       (let [h (headroom budget)]
         (or (nil? h) (pos? h)))))

(defn warn-threshold
  "Turns-remaining at or below which the low-water notice fires, for the
   grant currently in force. Integer ceiling of :warn-pct percent of the
   grant, floored at `min-warn-turns`."
  [budget]
  (let [pct (long (:warn-pct budget default-warn-pct))
        g   (limit budget)]
    (max (long min-warn-turns)
         (quot (+ (* g pct) 99) 100))))

(defn warned?
  "Whether the notice has already fired for the grant currently in force.
   Keyed on the grant level, so an extension re-arms it: the model is warned
   once per lease, not once per run and not once per turn."
  [budget]
  (contains? (set (:warned-at budget)) (limit budget)))

(defn should-warn?
  "Whether the kernel should hand the model a low-water notice now.

   Requires turns to actually remain: exhaustion is a different branch with
   a different message, and firing both on the same turn would tell the model
   it has time left in the same breath as telling it the run is over."
  ([budget] (should-warn? budget (:used budget 0)))
  ([budget used]
   (let [left (max 0 (- (limit budget) (long used)))]
     (and (pos? left)
          (<= left (warn-threshold budget))
          (not (warned? budget))))))

(defn note-warned
  "Record that the notice fired for the grant in force. Pure."
  [budget]
  (update budget :warned-at (fnil conj #{}) (limit budget)))

(defn next-model
  "The next model up this budget's :escalation-ladder, nil when there is no
   ladder or the current model is already its top. A model absent from the
   ladder starts at the bottom, so a run spawned off-ladder still escalates
   rather than silently opting out.

   Written with keep-indexed rather than .indexOf to stay bb- and cljs-clean."
  [budget]
  (let [ladder (vec (:escalation-ladder budget))
        idx    (first (keep-indexed (fn [i m] (when (= m (:model budget)) i)) ladder))]
    (cond
      (empty? ladder) nil
      (nil? idx)      (first ladder)
      :else           (get ladder (inc idx)))))

(defn escalation-available?
  "Whether an escalation verdict is answerable right now: a next model to
   escalate TO, room under the lease to grant turns with it, and enough
   extension history to have earned the conclusion."
  [budget]
  (and (some? (next-model budget))
       (extension-possible? budget)
       (>= (count (:extensions budget))
           (long (:escalate-after budget default-escalate-after)))))

(defn ran-out-without-asking?
  "Whether this request is the kernel reporting exhaustion rather than the
   model asking for more.

   This is the distinction the escalation rule turns on. An agent that calls
   request_turns has read its own transcript and judged that the work needs
   more of the SAME model; that judgement is evidence and a grant honours it.
   A run the kernel had to interrupt never formed a view at all, which is
   what a model out of its depth looks like from outside."
  [request]
  (= :exhausted (:source request)))

(defn mark-used
  "Record that `used` turns have been consumed (monotonic)."
  [budget used]
  (update budget :used #(max (long (or % 0)) (long used))))

(defn continue-from
  "The lease a CONTINUED run starts with: `budget` shifted so that `used`
   turns are already spent and its whole grant, hard cap included, lies
   ahead of them. Pure.

   A lease bounds one sitting, not the conversation. A run that exhausted
   its lease is resumable from its last chat point (hive-agent.loop.
   chat-point), and the continuation gets a fresh lease of its own, so no
   number anywhere is a ceiling on how long a task may take: only on how
   long it may go before someone decides it should go on."
  [budget used]
  (let [u (long used)]
    (-> budget
        (update :granted + u)
        (update :hard-cap #(some-> % (+ u)))
        (update :ceiling #(some-> % (+ u)))
        (assoc :used u))))

(defn clamp-grant
  "The turns a grant of `turns` actually adds under the hard cap."
  [budget turns]
  (let [t (max 0 (long turns))]
    (if-let [h (headroom budget)] (min h t) t)))

(defn vitals-window
  "How many recent turns the :vitals judge reads: one initial lease, never
   fewer than five."
  [budget]
  (max 5 (long (:initial budget default-initial-turns))))

(defn lease-growth
  "The lease bounds a LIVE run needs to receive `turns` more when the bounds
   alone stop it, as {:lease/hard-cap n :lease/max-extensions n}; nil when
   nothing needs to grow or :ceiling forbids any growth. Pure.

   The hard cap grows to fit the grant, never past :ceiling (nil = no
   ceiling). A spent extension count grows by one. Growth is recorded on the
   verdict, not done here, so `record` is the one place the lease changes."
  [budget turns]
  (let [cap      (:hard-cap budget)
        ceiling  (:ceiling budget)
        want     (+ (limit budget) (max 0 (long turns)))
        new-cap  (when (and cap (< (long cap) want))
                   (if ceiling (min (long ceiling) want) want))
        cap-grew (and new-cap (> (long new-cap) (long cap)))
        ext-grew (zero? (extensions-left budget))
        growth   (cond-> {}
                   cap-grew (assoc :lease/hard-cap new-cap)
                   ext-grew (assoc :lease/max-extensions (inc (long (:max-extensions budget 0)))))]
    (when (and (seq growth)
               (or cap-grew (nil? cap) (< (limit budget) (long cap))))
      growth)))

(defn grow-lease
  "`budget` with the lease growth a verdict carries applied. Pure."
  [budget verdict]
  (cond-> budget
    (:lease/hard-cap verdict)       (assoc :hard-cap (:lease/hard-cap verdict))
    (:lease/max-extensions verdict) (assoc :max-extensions (:lease/max-extensions verdict))))

(defn now-ms
  "The time on the clock the lease of `budget` counts in (:clock-fn, put there
   by the kernel), else `fallback`, else that of `tb/steady-clock`."
  ([budget] (now-ms budget nil))
  ([budget fallback]
   (long (if-let [clock (:clock-fn budget)] (clock) (or fallback (tb/steady-clock))))))

(defn grantable-minutes
  "How many of `minutes` more the clock of `budget` takes at `now` before the
   run's ceiling, in whole minutes; nil when none, or without a clock. Pure."
  [budget minutes now]
  (when-let [t (:time budget)]
    (let [n (quot (tb/grantable-ms t (* 60000 (long (or minutes 0))) now) 60000)]
      (when (pos? n) n))))

(def late-yes-minutes
  "Minutes that come with a yes to turns once the clock has run out."
  15)

(defn late-minutes
  "The minutes a yes that names none adds when it lands at `now`, at or after the
   deadline of `budget`: without them its turns could not be used. Bounded by the
   ceiling; nil in time, and without a clock. Pure."
  [budget now]
  (when (tb/lapsed? (:time budget) now)
    (grantable-minutes budget late-yes-minutes now)))

(defn grant-minutes
  "`budget` with `minutes` more on its clock, granted at `now`. Unchanged
   without a clock (a run with no :time lease has nothing to extend) or
   without minutes. Pure."
  [budget minutes now]
  (if (and (:time budget) (pos? (long (or minutes 0))))
    (update budget :time tb/extend-lease (* 60000 (long minutes)) now)
    budget))

(defn supervisor-grant
  "What a supervisor's yes to `turns` more gives: {:turns n} plus the lease
   growth it needs, up to :ceiling. A supervisor is not bound by the hard cap
   a judge may not exceed; the ceiling stays, so past it the answer has to be
   another move (split, respawn). Pure."
  [budget turns]
  (let [growth (lease-growth budget turns)]
    (assoc growth :turns (clamp-grant (grow-lease budget growth) turns))))

(defn record
  "Fold a verdict for `request` into the budget: a grant raises :granted by
   the clamped amount; both outcomes append to :extensions so the history is
   complete. Minutes count from the request's :now when the clock had run out
   by then. Pure.

   An escalation grants turns like a grant AND advances :model, so the ladder
   position moves with it and a second escalation climbs one further rung
   instead of re-offering the one that was already taken. :escalate-to is the
   flag a spawner reads to know the continuation belongs on another model."
  [budget request verdict]
  (let [entry (merge (select-keys request [:turns :reason :progress :source :turn])
                     (when-let [m (:minutes request)] {:minutes-asked m})
                     {:verdict   (adt/adt-variant verdict)
                      :judge     (:judge verdict)
                      :rationale (:rationale verdict)})]
    (adt-case BudgetVerdict verdict
      :verdict/granted
      (let [budget  (grow-lease budget verdict)
            added   (clamp-grant budget (:turns verdict))
            minutes (when (:time budget) (:minutes verdict))]
        (-> budget
            (update :granted + added)
            (grant-minutes minutes (:now request 0))
            (update :extensions conj (cond-> (assoc entry :granted added)
                                       minutes (assoc :minutes minutes)))))

      :verdict/denied
      (update budget :extensions conj (assoc entry :granted 0))

      :verdict/escalate
      (let [added (clamp-grant budget (:turns verdict))
            to    (:model verdict)]
        (-> budget
            (update :granted + added)
            (assoc :model to :escalate-to to)
            (update :extensions conj (assoc entry :granted added :model to)))))))

(defn summary
  "The budget as a result-map projection: what a consumer reads.

   :escalate-to is nil on every run that was never escalated, so a consumer
   can treat its presence as the whole signal: this task outgrew the model it
   was given, and the continuation belongs on the named one.

   :time (granted and initial milliseconds, the deadline) is there only for a
   run with a clock, :loans only for one that borrowed or lent turns."
  [budget]
  (cond-> {:initial     (:initial budget)
           :granted     (limit budget)
           :used        (long (:used budget 0))
           :hard-cap    (:hard-cap budget)
           :model       (:model budget)
           :escalate-to (:escalate-to budget)
           :extensions  (mapv #(select-keys % [:turn :source :turns :minutes :granted :verdict :judge :rationale :model])
                              (:extensions budget))}
    (:time budget)        (assoc :time (dissoc (:time budget) :time/warned-at))
    (seq (:loans budget)) (assoc :loans (vec (:loans budget)))))

;; =============================================================================
;; L1: the judges (open set: multimethod on the judge key)
;; =============================================================================

(defn judge-key
  "The dispatch key for a budget's judge: a keyword as-is, an fn as :fn,
   anything else :policy."
  [budget]
  (let [j (:judge budget)]
    (cond (keyword? j) j
          (fn? j)      :fn
          :else        :policy)))

(defmulti adjudicate
  "Answer a turn-extension `request` against `budget` with a BudgetVerdict.

     request {:turns int :reason str :progress str? :source :agent|:exhausted|:external
              :turn int? :transcript-tail [msg...]?}

   Dispatches on the budget's judge key. A judge that throws is caught by
   `request!` and answered by :policy, so a broken judge never kills a run."
  (fn [budget _request] (judge-key budget)))

(def policy-rules
  "The :policy judge as an ordered rule chain (OCP: add a rule, do not edit
   the cond). Each rule is (fn [budget request] -> verdict | nil); the first
   non-nil verdict wins, and the final rule always answers."
  [(fn escalate-when-stuck [budget {:keys [turns reason] :as request}]
     ;; First, and ahead of the exhausted-source denial, because a run that
     ;; burned a whole lease without ever asking is the evidence the ladder
     ;; exists for: the model is not short of turns, it is short of
     ;; capability. Inert unless an operator configured :escalation-ladder,
     ;; so no existing run changes behaviour.
     (when (and (ran-out-without-asking? request)
                (escalation-available? budget))
       (let [asked (max 1 (long (or turns (:initial budget default-initial-turns))))
             added (clamp-grant budget asked)
             to    (next-model budget)]
         (adt/make-variant :BudgetVerdict :verdict/escalate
                           {:judge :policy
                            :turns added
                            :model to
                            :rationale (str "the lease ran out on " (or (:model budget) "this model")
                                            (when (not (str/blank? (str reason)))
                                              (str " (" reason ")"))
                                            "; continuing on " to " with " added " turns")}))))
   (fn exhausted-source [_ {:keys [source]}]
     (when (= :exhausted source)
       (adt/make-variant :BudgetVerdict :verdict/denied
                         {:judge :policy
                          :rationale (str "the policy judge does not extend a run that did not ask; "
                                          "configure :judge :llm for an evidence-based decision")})))
   (fn blank-reason [_ {:keys [reason]}]
     (when (str/blank? (str reason))
       (adt/make-variant :BudgetVerdict :verdict/denied
                         {:judge :policy :rationale "a request must say why more turns are needed"})))
   (fn no-extensions-left [budget _]
     (when (zero? (extensions-left budget))
       (adt/make-variant :BudgetVerdict :verdict/denied
                         {:judge :policy
                          :rationale (str "extension limit reached (" (:max-extensions budget) ")")})))
   (fn hard-cap-reached [budget _]
     (when (some-> (headroom budget) zero?)
       (adt/make-variant :BudgetVerdict :verdict/denied
                         {:judge :policy
                          :rationale (str "hard cap reached (" (:hard-cap budget) " turns)")})))
   (fn grant [budget {:keys [turns]}]
     (let [asked (max 1 (long (or turns (:initial budget default-initial-turns))))
           added (clamp-grant budget asked)]
       (adt/make-variant :BudgetVerdict :verdict/granted
                         {:judge :policy
                          :turns added
                          :rationale (if (< added asked)
                                       (str "granted " added " of " asked " (clamped to hard cap "
                                            (:hard-cap budget) ")")
                                       (str "granted " added " turns"))})))])

(defn run-rules
  "First verdict a rule chain produces. Pure."
  [rules budget request]
  (some (fn [rule] (rule budget request)) rules))

(defmethod adjudicate :policy [budget request]
  (run-rules policy-rules budget request))

(defmethod adjudicate :fn [budget request]
  ((:judge budget) budget request))

(defmethod adjudicate :default [budget request]
  ;; An unregistered judge key (e.g. :llm on a runtime without the JVM judge
  ;; loaded) answers as policy rather than failing the run.
  (run-rules policy-rules budget request))

;; -----------------------------------------------------------------------------
;; The :vitals judge (the default)
;; -----------------------------------------------------------------------------

(defn hivemind-available?
  "Whether a stuck or unclear run can be put to the swarm: an :ask-fn to
   carry the question and the :hivemind judge loaded to park on it (JVM)."
  [budget]
  (boolean (and (:ask-fn budget)
                (contains? (methods adjudicate) :hivemind))))

(defn plea-possible?
  "Whether this run may put its case to its supervisor: a hivemind it can ask,
   and a judge that lets the swarm decide. A lease spawned with the :policy or
   :llm judge keeps its bounds."
  [budget]
  (and (hivemind-available? budget)
       (contains? #{:vitals :hivemind} (judge-key budget))))

(defn- ask-hivemind
  "The :hivemind judge's verdict on `request`, or nil when none is wired or
   nobody answered. The question carries the vitals."
  [budget request]
  (when (hivemind-available? budget)
    ((get-method adjudicate :hivemind) budget request)))

(defn- vitals-verdict [variant fields]
  (adt/make-variant :BudgetVerdict variant (assoc fields :judge :vitals)))

(defn- grant-live
  "A LIVE run's grant: the turns it asked for (one lease by default), the
   lease grown when only its own bounds stand in the way. Nil when even
   growth cannot add a turn (the :ceiling is reached)."
  [budget {:keys [turns vitals]}]
  (let [asked   (max 1 (long (or turns (:initial budget default-initial-turns))))
        growth  (when-not (extension-possible? budget) (lease-growth budget asked))
        grown   (grow-lease budget growth)
        added   (if (extension-possible? grown) (clamp-grant grown asked) 0)]
    (when (pos? added)
      (vitals-verdict :verdict/granted
                      (merge growth
                             {:turns     added
                              :rationale (str "progressing (" (vitals/summarize vitals) "); granted "
                                              added " turns"
                                              (when-let [c (:lease/hard-cap growth)]
                                                (str ", lease grown to a cap of " c)))})))))

(defn- deny-stuck [budget {:keys [vitals]}]
  (if (escalation-available? budget)
    (let [to    (next-model budget)
          added (clamp-grant budget (:initial budget default-initial-turns))]
      (vitals-verdict :verdict/escalate
                      {:turns added :model to
                       :rationale (str "not progressing (" (vitals/summarize vitals)
                                       "); continuing on " to)}))
    (vitals-verdict :verdict/denied
                    {:rationale (str "not progressing (" (vitals/summarize vitals) ")")})))

(defmethod adjudicate :vitals [budget request]
  ;; A request without vitals (the model's own request_turns, an old kernel)
  ;; has nothing to read: the policy chain answers it as before.
  (if-let [v (:vitals request)]
    (case (get-in v [:diagnosis :state])
      :vitals/live
      (or (grant-live budget request)
          (ask-hivemind budget request)
          (vitals-verdict :verdict/denied
                          {:rationale (str "progressing, but the lease ceiling ("
                                           (:ceiling budget) " turns) is reached")}))

      :vitals/stuck
      (or (ask-hivemind budget request)
          (deny-stuck budget request))

      ;; Unclear. Too few turns to read is not worth a coordinator's
      ;; attention (and an ask parks the run for :ask-timeout-ms): the
      ;; policy chain answers, as it did before vitals.
      (or (when-not (get-in v [:diagnosis :too-few?])
            (ask-hivemind budget request))
          (run-rules policy-rules budget request)))
    (run-rules policy-rules budget request)))

(defn valid-verdict?
  [v]
  (and (map? v) (= :BudgetVerdict (:adt/type v))
       (contains? (:variants BudgetVerdict) (:adt/variant v))))

(defn safe-adjudicate
  "adjudicate, with a judge that throws or answers garbage folded into a
   :policy verdict whose rationale names the failure."
  [budget request]
  (let [v (try (adjudicate budget request)
               (catch #?(:clj Throwable :cljs :default) t
                 {::threw (str t)}))]
    (cond
      (valid-verdict? v) v
      (::threw v) (let [fallback (run-rules policy-rules budget request)]
                    (assoc fallback :rationale (str "judge " (judge-key budget) " threw ("
                                                    (::threw v) "); policy says: "
                                                    (:rationale fallback))))
      :else (let [fallback (run-rules policy-rules budget request)]
              (assoc fallback :rationale (str "judge " (judge-key budget)
                                              " answered no verdict; policy says: "
                                              (:rationale fallback)))))))

;; =============================================================================
;; L2: the one mutation on the shared atom
;; =============================================================================

(defn- external-verdict
  "The verdict of an external `request` on `budget`: what it says, no judge."
  [budget {:keys [turns minutes reason grow? now]}]
  (let [asked   (max 0 (long (or turns 0)))
        minutes (or (grantable-minutes budget minutes now)
                    (when (pos? asked) (late-minutes budget now)))]
    (adt/make-variant :BudgetVerdict :verdict/granted
                      (merge {:judge     :external
                              :turns     asked
                              :rationale (or (not-empty (str reason)) "external grant")}
                             (when grow? (supervisor-grant budget asked))
                             (when minutes {:minutes minutes})))))

(defn- closed-verdict
  "The denial every further request gets once a supervisor said no."
  [budget]
  (adt/make-variant :BudgetVerdict :verdict/denied
                    {:judge     :hivemind
                     :rationale (str "your supervisor already said no (" (:closed budget) ")")}))

(defn end
  "`budget` closed for good at `now`: its run was given its last call, so no
   grant reaches it any more. Pure."
  [budget now]
  (cond-> (assoc budget :ending? true)
    (:time budget) (update :time tb/wrap-up now)))

(def ending-text
  "Why a grant to a run on its last call adds nothing."
  "is on its last call, with which the run ends")

(defn- grant-external
  "`budget` with the external `verdict` recorded, reopened when a supervisor
   had closed it; unchanged once its run is ending. Pure."
  [budget request verdict]
  (if (:ending? budget) budget (record (dissoc budget :closed) request verdict)))

(defn request!
  "Ask the judge for more turns and record the answer on `budget*` (an atom).
   Returns {:verdict BudgetVerdict :budget TurnBudget-after}. The request is
   stamped with the budget's current :used as :turn when it carries none.

   `:source :external` (constrain!, a coordinator) skips the judge: the
   caller IS the authority. The grant is clamped to the hard cap, or, with
   :grow? true (a supervisor's own grant), grows it up to the ceiling; its
   :minutes extend a run's clock. It reopens a lease a supervisor closed, but
   not that of a run on its last call (`end`): that one is denied.

   A supervisor's no (`close`) answers every later request, so the vitals
   judge cannot overrule it. A verdict that settled an open plea
   (:verdict/settled?) is on the budget already and is not recorded twice."
  [budget* request]
  (let [before  @budget*
        request (-> request
                    (update :turn #(or % (:used before 0)))
                    (assoc :now (now-ms before)))
        verdict (cond
                  (= :external (:source request)) (external-verdict before request)
                  (:closed before)                (closed-verdict before)
                  :else                           (safe-adjudicate before request))
        after   (cond
                  (:verdict/settled? verdict)     @budget*
                  (= :external (:source request)) (swap! budget* grant-external request verdict)
                  :else                           (swap! budget* #(record % (assoc request :now (now-ms %)) verdict)))]
    {:verdict (if (and (= :external (:source request)) (:ending? after))
                (adt/make-variant :BudgetVerdict :verdict/denied {:judge :external :rationale ending-text})
                verdict)
     :budget  after}))

(defn close
  "`budget` closed by a supervisor's no, with its reason. Pure."
  [budget reason]
  (assoc budget :closed (or (not-empty (str reason)) "no reason given")))

(def split-advice
  "What a run is told when its work is larger than its lease."
  (str "Split the work: write one kanban card per part that stands alone (a plan memory plus "
       "`kanban plan-to-kanban` makes them in one step). If you can spawn, give each card to a "
       "helper ling and collect their results; if you cannot, report the card ids so your "
       "supervisor spawns them."))

(defn- granted-text
  "What a grant gave: minutes, turns or both, each named only when given."
  [budget {:keys [turns minutes rationale]}]
  (let [minutes (when (:time budget) minutes)
        turns   (or turns 0)]
    (str (when minutes (str "Wall clock extended by " minutes " min"))
         (when (and minutes (pos? turns)) ". ")
         (when (or (nil? minutes) (pos? turns)) (str "Turn budget extended by " turns))
         ": " rationale)))

(defn render-verdict
  "The tool-result / notice text an agent reads for a verdict on `budget`."
  [budget verdict]
  (adt-case BudgetVerdict verdict
    :verdict/granted
    (str (granted-text budget verdict)
         ". You now have " (remaining budget) " turns left of " (limit budget)
         (when-let [h (headroom budget)]
           (str " (" h " more may still be granted, " (extensions-left budget) " requests left)"))
         "."
         (when (:verdict/split? verdict) (str " " split-advice)))

    :verdict/denied
    (str "Turn budget NOT extended: " (:rationale verdict)
         ". You have " (remaining budget) " turns left of " (limit budget)
         ". Finish the most valuable part now and report what remains, one card per part, "
         "so it can go on without you.")

    :verdict/escalate
    (str "Turn budget extended by " (:turns verdict) ", and this task is being escalated to "
         (:model verdict) ": " (:rationale verdict)
         ". You now have " (remaining budget) " turns left of " (limit budget)
         ". Write your handover into your next message: what you established, with the"
         " evidence you actually saw, what you tried that did not work, and the exact next"
         " step. A successor that has to rediscover your dead ends spends the new budget on"
         " the work you already did.")))

(def wrap-up-notice
  "The message a ling receives on its last, tool-less turn."
  (str "Your turn budget is exhausted and no extension was granted. This is your FINAL turn "
       "and tool calls will not run. Reply now with your report: what you finished, what "
       "you verified (with the evidence you saw), what is unfinished, and the exact next "
       "step. Never claim a success you did not observe."))

(defn warning-notice
  "The low-water text a ling reads while it still has turns to act on it.

   Two shapes, because the honest advice differs: with an extension still
   possible the model is told to ask NOW and what a request must carry; with
   the lease closed it is told to stop planning and start reporting. Inviting
   a request that no judge can grant is worse than silence, since it spends a
   turn to be refused."
  [budget used]
  (let [left (max 0 (- (limit budget) (long used)))]
    (str "Turn budget: " left " of " (limit budget) " turns left"
         (when-let [h (headroom budget)]
           (str ", " h " more could still be granted"))
         ". "
         (cond
           (extension-possible? budget)
           (str "If the work left needs more than " left " turns, call request_turns NOW: "
                "how many, why that many, and what you have already finished and verified. "
                "Asking later is asking after the run is over. If " left
                " is enough, say nothing and keep working.")

           (and (plea-possible? budget) (not (:closed budget)))
           (str "The lease has no room left of its own, so only your supervisor can extend it. If the "
                "work left needs more than " left " turns, plead NOW with request_turns: how many, "
                "why, and what you have finished and verified. You keep working while they decide. "
                "If the work left is more than one step, split it into cards instead.")

           :else
           (str "No further extension is available, so these are the last turns this run has. "
                "Spend them finishing the most valuable part and reporting it. "
                "A run that stops mid-task reports nothing.")))))

(defn notice
  "A kernel-injected message the model sees on its next call."
  [text]
  {:role "user" :content text})

;; =============================================================================
;; Contracts (JVM only: the bb runtime loads this ns without malli)
;; =============================================================================

#?(:bb nil
   :clj
   (do
     (def Turns [:int {:min 0 :max 100000}])

     (def TurnBudget
       "The lease `initial` builds and every pure fn here reads and returns."
       [:map
        [:granted Turns] [:initial Turns] [:used Turns]
        [:hard-cap [:maybe Turns]]
        [:ceiling {:optional true} [:maybe Turns]]
        [:max-extensions Turns]
        [:judge {:optional true} :any]
        [:wrap-up? {:optional true} :boolean]
        [:warn-pct {:optional true} [:int {:min 0 :max 100}]]
        [:warned-at {:optional true} [:set :int]]
        [:model {:optional true} [:maybe :string]]
        [:escalation-ladder {:optional true} [:vector :string]]
        [:escalate-after {:optional true} Turns]
        [:escalate-to {:optional true} [:maybe :string]]
        [:time {:optional true} tb/MaybeLease]
        [:loans {:optional true} [:vector :map]]
        [:closed {:optional true} [:maybe :string]]
        [:ending? {:optional true} :boolean]
        [:extensions [:vector :map]]])

     (def Request
       [:map [:turns {:optional true} [:maybe :int]]
        [:minutes {:optional true} [:maybe [:int {:min 0 :max 100000}]]]
        [:grow? {:optional true} [:maybe :boolean]]
        [:reason {:optional true} [:maybe :string]]
        [:progress {:optional true} [:maybe :string]]
        [:source {:optional true} [:enum :agent :exhausted :external]]
        [:now {:optional true} tb/Epoch]
        [:turn {:optional true} [:maybe :int]]])

     (def Verdict [:fn {:gen/elements [(adt/make-variant :BudgetVerdict :verdict/granted
                                                         {:turns 5 :rationale "ok" :judge :policy})
                                       (adt/make-variant :BudgetVerdict :verdict/denied
                                                         {:rationale "no" :judge :policy})
                                       (adt/make-variant :BudgetVerdict :verdict/escalate
                                                         {:turns 5 :model "opus" :rationale "up" :judge :policy})]}
                   valid-verdict?])

     (def InitialOpts
       [:map [:max-turns {:optional true} [:maybe [:int {:min 1 :max 1000}]]]
        [:hard-cap {:optional true} [:maybe [:int {:min 1 :max 4000}]]]
        [:max-extensions {:optional true} [:maybe [:int {:min 0 :max 10}]]]
        [:warn-pct {:optional true} [:maybe [:int {:min 0 :max 100}]]]
        [:model {:optional true} [:maybe :string]]
        [:escalation-ladder {:optional true} [:maybe [:vector :string]]]])

     (m/=> default-hard-cap [:=> [:cat Turns] Turns])
     (m/=> default-ceiling [:=> [:cat [:maybe [:int {:min 0 :max 5000}]]] Turns])
     (m/=> vitals-window [:=> [:cat TurnBudget] [:int {:min 5}]])
     (m/=> lease-growth [:=> [:cat TurnBudget :int]
                         [:maybe [:map {:closed true}
                                  [:lease/hard-cap {:optional true} Turns]
                                  [:lease/max-extensions {:optional true} Turns]]]])
     (m/=> grow-lease [:=> [:cat TurnBudget [:map [:lease/hard-cap {:optional true} [:maybe Turns]]
                                             [:lease/max-extensions {:optional true} [:maybe Turns]]]]
                       TurnBudget])
     (m/=> hivemind-available? [:=> [:cat TurnBudget] :boolean])
     (m/=> plea-possible? [:=> [:cat TurnBudget] :boolean])
     (m/=> grant-minutes [:=> [:cat TurnBudget [:maybe [:int {:min 0 :max 100000}]] tb/Epoch] TurnBudget])
     (m/=> grantable-minutes [:=> [:cat TurnBudget [:maybe [:int {:min 0 :max 100000}]] tb/Epoch] [:maybe pos-int?]])
     (m/=> late-minutes [:=> [:cat TurnBudget tb/Epoch] [:maybe pos-int?]])
     (m/=> now-ms [:function [:=> [:cat TurnBudget] tb/Epoch] [:=> [:cat TurnBudget [:maybe tb/Epoch]] tb/Epoch]])
     (m/=> end [:=> [:cat TurnBudget tb/Epoch] TurnBudget])
     (m/=> supervisor-grant [:=> [:cat TurnBudget :int]
                             [:map {:closed true} [:turns Turns]
                              [:lease/hard-cap {:optional true} Turns]
                              [:lease/max-extensions {:optional true} Turns]]])
     (m/=> close [:=> [:cat TurnBudget [:maybe :string]] TurnBudget])
     (m/=> initial [:=> [:cat InitialOpts] TurnBudget])
     (m/=> limit [:=> [:cat [:map [:granted {:optional true} :int]]] :int])
     (m/=> remaining [:=> [:cat TurnBudget] Turns])
     (m/=> exhausted? [:function [:=> [:cat TurnBudget] :boolean] [:=> [:cat TurnBudget :int] :boolean]])
     (m/=> headroom [:=> [:cat TurnBudget] [:maybe Turns]])
     (m/=> extensions-left [:=> [:cat TurnBudget] Turns])
     (m/=> extension-possible? [:=> [:cat TurnBudget] :boolean])
     (m/=> warn-threshold [:=> [:cat TurnBudget] [:int {:min 3}]])
     (m/=> warned? [:=> [:cat TurnBudget] :boolean])
     (m/=> should-warn? [:function [:=> [:cat TurnBudget] :boolean] [:=> [:cat TurnBudget :int] :boolean]])
     (m/=> note-warned [:=> [:cat TurnBudget] TurnBudget])
     (m/=> next-model [:=> [:cat TurnBudget] [:maybe :string]])
     (m/=> escalation-available? [:=> [:cat TurnBudget] :boolean])
     (m/=> ran-out-without-asking? [:=> [:cat Request] :boolean])
     (m/=> mark-used [:=> [:cat TurnBudget Turns] TurnBudget])
     (m/=> continue-from [:=> [:cat TurnBudget Turns] TurnBudget])
     (m/=> clamp-grant [:=> [:cat TurnBudget :int] Turns])
     (m/=> record [:=> [:cat TurnBudget Request Verdict] TurnBudget])
     (m/=> summary
       [:=> [:cat TurnBudget]
        [:map {:closed true} [:initial Turns] [:granted Turns] [:used Turns] [:hard-cap [:maybe Turns]]
         [:model [:maybe :string]] [:escalate-to [:maybe :string]] [:extensions [:vector :map]]
         [:time {:optional true} :map] [:loans {:optional true} [:vector :map]]]])
     (m/=> judge-key [:=> [:cat [:map [:judge {:optional true} :any]]] :keyword])
     (m/=> run-rules [:=> [:cat [:sequential {:gen/elements [policy-rules]} fn?] TurnBudget Request]
                      [:maybe Verdict]])
     (m/=> valid-verdict? [:=> [:cat :any] :boolean])
     (m/=> safe-adjudicate [:=> [:cat TurnBudget Request] Verdict])
     (m/=> request! [:=> [:cat [:fn {:gen/schema TurnBudget :gen/fmap atom} #(instance? clojure.lang.IAtom %)] Request]
                     [:map [:verdict Verdict] [:budget TurnBudget]]])
     (m/=> render-verdict [:=> [:cat TurnBudget Verdict] [:string {:min 1}]])
     (m/=> warning-notice [:=> [:cat TurnBudget :int] [:string {:min 1}]])
     (m/=> notice [:=> [:cat :string] [:map {:closed true} [:role [:= "user"]] [:content :string]]])))
