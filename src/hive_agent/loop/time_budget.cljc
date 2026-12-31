(ns hive-agent.loop.time-budget
  "Wall-clock budget for a ling run: an optional limit, in milliseconds, on
   how long one run may take, counted from the moment the kernel starts.

   Absent (nil, zero or negative) means no limit, the run is unchanged. With
   one, the bb-ling kernel reads its clock at every turn boundary. Once the
   deadline has passed it makes ONE more call, tool-less, carrying
   `wrap-up-notice`, and its text is the run's result. The run then ends as
   :outcome/time-budget, announced :truncated {:termination :time-budget}:
   a limit stopped it, so it is never reported as a completion.

   The clock is a port: a 0-arity fn answering milliseconds, `steady-clock`
   unless the caller injects one (tests drive a fake one). A turn already in flight is never
   cut: the budget is checked between turns, so a run can overrun its
   deadline by at most one turn plus the wrap-up call, and by the life of a
   plea it made in time and still waits for (`plea-wait-ms`).

   The clock is a LEASE beside the turn lease (hive-agent.loop.budget), kept
   on the same budget value under :time. No judge extends it by itself: a
   supervisor's answer to a plea does, or an external grant, so a harness that
   sets a clock as a controlled variable keeps it. The model is told once at
   each of `warn-levels` that its time is running low (`warning-notice`).

   Only time the run could use is charged. A wait it cannot shorten (a place in
   the heavy-run queue, a provider's rate limit) is held off the clock with
   `hold` and `release`, or taken off with `credit`; waits that overlap count
   once. An optional CEILING bounds the whole run, waits and grants included.

   Nobody ends a run from outside before `hard-stop-at`.

   Stratification: L0 vocabulary, L1 calculations. No I/O. bb-clean."
  (:require [clojure.string]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; L0: Vocabulary
;; =============================================================================

(def termination
  "The termination a run ended by its wall-clock budget names."
  :time-budget)

(def marker
  "Appended to the result of a run its wall-clock budget ended."
  "[TIME_BUDGET]")

(def wrap-up-notice
  "The message a ling receives on its last, tool-less turn after its
   wall-clock budget ran out."
  (str "Your wall-clock time budget is exhausted. This is your FINAL turn and tool "
       "calls will not run. Reply now with your report: what you finished, what you "
       "verified (with the evidence you saw), what is unfinished, and the exact next "
       "step. Never claim a success you did not observe."))

(defn system-clock
  "Epoch milliseconds."
  []
  #?(:clj (System/currentTimeMillis)
     :cljs (.now js/Date)))

(defonce ^:private steady-offset
  #?(:clj  (- (System/currentTimeMillis) (quot (System/nanoTime) 1000000))
     :cljs 0))

(defn steady-clock
  "The clock a lease counts in: milliseconds that read like epoch ones but only
   pass while the host runs, so a suspend or a corrected wall clock charges
   nobody. Only its differences mean anything."
  []
  #?(:clj  (+ (long steady-offset) (quot (System/nanoTime) 1000000))
     :cljs (.now js/Date)))

;; =============================================================================
;; L1: Calculations
;; =============================================================================

(defn budget-ms
  "`ms` as a wall-clock budget: a positive integer, else nil (no limit). Pure."
  [ms]
  (when (and (integer? ms) (pos? ms)) (long ms)))

(defn deadline
  "The epoch millisecond a run started at `started-at` with budget `ms` must
   wrap up by, or nil when `ms` sets no limit. Pure."
  [started-at ms]
  (when-let [b (budget-ms ms)]
    (+ (long started-at) b)))

(defn expired?
  "True when `deadline` is set and `now` has reached it. Pure."
  [deadline now]
  (boolean (and deadline (>= (long now) (long deadline)))))

(def warn-levels
  "Percent of the granted time that, once used, arms a low-time notice, lowest
   first. Each level is announced once per grant."
  [80 95])

(def wrap-up-ms
  "The part of `hard-grace-ms` no wait for a plea may use: the wrap-up call's."
  300000)

(def hard-grace-ms
  "How long past its lease a run may still go before it is stopped from
   outside: the turn in flight, the wait for a plea and the wrap-up call."
  900000)

(defn lease
  "The time lease of a run started at `started-at` with budget `ms`, nil when
   `ms` sets no limit. With `ceiling-ms` nothing keeps the run alive longer
   than that, the hard grace included; a budget longer than its ceiling still
   gets its whole length. Pure."
  ([started-at ms] (lease started-at ms nil))
  ([started-at ms ceiling-ms]
   (when-let [b (budget-ms ms)]
     (cond-> {:time/started-at   (long started-at)
              :time/initial-ms   b
              :time/granted-ms   b
              :time/deadline     (deadline started-at b)
              :time/uncharged-ms 0
              :time/holds        #{}
              :time/warned-at    #{}}
       (budget-ms ceiling-ms)
       (assoc :time/ceiling-at (+ (long started-at)
                                  (max (long b) (- (long ceiling-ms) (long hard-grace-ms)))))))))

(defn- under-ceiling
  "The moment `at`, or the ceiling of `lease` when that comes first."
  [lease at]
  (if-let [c (:time/ceiling-at lease)] (min (long c) (long at)) at))

(defn deadline-at
  "The epoch millisecond `lease` lapses at as things stand at `now`: a held
   clock pushes it on, never past the ceiling. Nil without a lease. Pure."
  [lease now]
  (when-let [d (:time/deadline lease)]
    (let [since (:time/held-since lease)]
      (long (under-ceiling lease (cond-> (long d)
                                   since (+ (max 0 (- (long now) (long since))))))))))

(defn- grant-base
  "The deadline a grant that lands at `now` adds to: the lease's own, moved on
   to `now` when it has passed already."
  [lease now]
  (let [d (long (:time/deadline lease 0))]
    (+ d (max 0 (- (long now) (long (or (deadline-at lease now) d)))))))

(defn grantable-ms
  "How many of `ms` more `lease` can take at `now` before its ceiling; none
   once the run is on its wrap-up call (`wrap-up`). Pure."
  [lease ms now]
  (if (:time/wrap-up-at lease)
    0
    (let [from (grant-base lease now)]
      (max 0 (- (long (under-ceiling lease (+ from (max 0 (long (or ms 0)))))) from)))))

(defn extend-lease
  "`lease` with `ms` more granted at `now`, cut at its ceiling; the low-time
   notices are armed again. A grant that lands after the deadline counts from
   `now`, so its minutes are never spent already. Nil stays nil: a run without
   a clock has nothing to extend. Pure."
  [lease ms now]
  (let [n (if lease (grantable-ms lease ms now) 0)]
    (if (pos? n)
      (-> lease
          (update :time/granted-ms + n)
          (assoc :time/deadline (+ (grant-base lease now) n)
                 :time/warned-at #{}))
      lease)))

(defn wrap-up
  "`lease` closed at `now`, when its run was given its last call: nothing
   extends it any more. Nil stays nil. Pure."
  [lease now]
  (some-> lease (assoc :time/wrap-up-at (long now))))

(defn credit
  "`lease` with `ms` of waiting taken off its clock. Nil stays nil. Pure."
  [lease ms]
  (let [n (max 0 (long (or ms 0)))]
    (some-> lease
            (update :time/uncharged-ms (fnil + 0) n)
            (update :time/deadline #(under-ceiling lease (+ (long %) n))))))

(defn hold
  "`lease` with its clock stopped since `now` for the wait `why` (a keyword).
   Held for several waits at once it stays stopped until the last one ends, so
   overlapping waits count once. Nil stays nil. Pure."
  [lease why now]
  (when lease
    (cond-> (update lease :time/holds (fnil conj #{}) why)
      (empty? (:time/holds lease)) (assoc :time/held-since (long now)))))

(defn held?
  "Whether the clock of `lease` is stopped for the wait `why`. Pure."
  [lease why]
  (contains? (set (:time/holds lease)) why))

(defn release
  "`lease` with the wait `why` over at `now`. The clock runs again, credited
   with the wait, once no other wait holds it. Unchanged when `why` does not
   hold it. Pure."
  [lease why now]
  (if-not (held? lease why)
    lease
    (let [left  (disj (:time/holds lease) why)
          lease (assoc lease :time/holds left)]
      (if (seq left)
        lease
        (-> lease
            (credit (- (long now) (long (:time/held-since lease now))))
            (dissoc :time/held-since))))))

(defn uncharged-ms
  "Milliseconds of waiting kept off the clock of `lease` so far, the wait it is
   in at `now` included. Pure."
  [lease now]
  (let [since (:time/held-since lease)]
    (+ (long (:time/uncharged-ms lease 0))
       (if since (max 0 (- (long now) (long since))) 0))))

(defn lapsed?
  "True when `lease` is used up at `now`; never without a lease. Pure."
  [lease now]
  (expired? (deadline-at lease now) now))

(defn ended-call?
  "True when `response` is a model call that gave no answer and was not tried
   again because the run's clock had run out
   (hive-agent.llm.turn-deadline/after-silence). It ends the call, not the run:
   the wrap-up call is still to come. Pure."
  [response]
  (let [e (:error response)]
    (and (map? e) (= :run-clock (:ended-by e)))))

(defn time-left
  "Milliseconds until `lease` lapses at `now`, never negative; nil without a
   lease. Pure."
  [lease now]
  (when-let [d (deadline-at lease now)]
    (max 0 (- (long d) (long now)))))

(defn hard-stop-at
  "The epoch millisecond before which nobody may stop the run of `lease` from
   outside: `hard-grace-ms` past its lease, its open plea (`plea-until`, nil
   without one) and the start of its wrap-up call, or past its ceiling when
   that comes first. Nil without a lease. Pure."
  [lease plea-until now]
  (when-let [d (deadline-at lease now)]
    (+ (long (under-ceiling lease (max (long d) (long (or plea-until 0))
                                       (long (:time/wrap-up-at lease 0)))))
       (long hard-grace-ms))))

(defn plea-wait-ms
  "How long a run may stand still at `now` for the answer to a plea that is
   open for `life-ms` more: the plea's whole life, but always ending
   `wrap-up-ms` before the run could be stopped from outside, so that the
   wrap-up call keeps its own time at the ceiling too. Pure."
  [lease life-ms now]
  (let [life (max 0 (long life-ms))
        stop (hard-stop-at lease (+ (long now) life) now)]
    (if stop
      (max 0 (min life (- (long stop) (long wrap-up-ms) (long now))))
      life)))

(defn warn-level
  "The level of `warn-levels` the model should be told about now: the highest
   one reached, unless it or a higher one was announced for this grant. Nil
   when there is nothing to say, or no time left to act on it. Pure."
  [lease now]
  (when-let [left (time-left lease now)]
    (let [granted (long (:time/granted-ms lease 0))
          reached (last (filter #(<= (* 100 (long left)) (* (- 100 (long %)) granted)) warn-levels))]
      (when (and reached (pos? (long left))
                 (not-any? #(<= (long reached) (long %)) (:time/warned-at lease)))
        reached))))

(defn note-warned
  "`lease` with the low-time notice of `level` recorded. Pure."
  [lease level]
  (some-> lease (update :time/warned-at (fnil conj #{}) level)))

(defn duration-text
  "`ms` in the words a notice uses: whole minutes, or seconds under two
   minutes. Pure."
  [ms]
  (let [s (quot (max 0 (long ms)) 1000)]
    (if (< s 120) (str s " s") (str (quot s 60) " min"))))

(defn warning-notice
  "The low-time text a run reads while it still has time to act on it.
   `can-ask?` says whether a plea can reach a supervisor. Pure."
  [lease now can-ask?]
  (str "Wall clock: " (duration-text (or (time-left lease now) 0)) " of "
       (duration-text (:time/granted-ms lease 0)) " left. "
       "Commit, push and save your report now, then go on. "
       (if can-ask?
         (str "If the work left needs longer, call request_turns with minutes NOW: how many, why, "
              "and what you have finished and verified. Only your supervisor can extend the clock, "
              "so ask while there is time for an answer; you keep working meanwhile.")
         "It cannot be extended. Finish the most valuable part and report it.")))

(defn result-text
  "The result of a run its wall-clock budget ended: the wrap-up's text, when
   the model gave one, followed by the marker and the budget. Pure."
  [last-content ms]
  (let [tag (str marker " wall-clock budget of " ms " ms exhausted")]
    (if (seq last-content)
      (str last-content "\n\n" tag)
      tag)))

;; =============================================================================
;; Contracts
;; =============================================================================

#?(:bb nil
   :clj
   (do
     (def Epoch [:int {:min 0}])
     (m/=> system-clock [:=> [:cat] Epoch])
     (m/=> steady-clock [:=> [:cat] Epoch])
     (m/=> budget-ms [:=> [:cat :any] [:maybe pos-int?]])
     (m/=> deadline [:=> [:cat Epoch :any] [:maybe Epoch]])
     (m/=> expired? [:=> [:cat [:maybe Epoch] Epoch] :boolean])
     (def TimeLease
       [:map
        [:time/started-at Epoch] [:time/initial-ms pos-int?] [:time/granted-ms pos-int?]
        [:time/deadline Epoch]
        [:time/ceiling-at {:optional true} Epoch]
        [:time/uncharged-ms {:optional true} Epoch]
        [:time/holds {:optional true} [:set :keyword]]
        [:time/held-since {:optional true} Epoch]
        [:time/wrap-up-at {:optional true} Epoch]
        [:time/warned-at {:optional true} [:set :int]]])
     (def MaybeLease [:maybe TimeLease])
     (def Span [:maybe [:int {:min -1000 :max 100000000000}]])
     (m/=> lease [:function
                  [:=> [:cat Epoch :any] MaybeLease]
                  [:=> [:cat Epoch :any [:maybe :int]] MaybeLease]])
     (m/=> grantable-ms [:=> [:cat TimeLease Span Epoch] Epoch])
     (m/=> extend-lease [:=> [:cat MaybeLease Span Epoch] MaybeLease])
     (m/=> wrap-up [:=> [:cat MaybeLease Epoch] MaybeLease])
     (m/=> uncharged-ms [:=> [:cat MaybeLease Epoch] Epoch])
     (m/=> plea-wait-ms [:=> [:cat MaybeLease Span Epoch] Epoch])
     (m/=> credit [:=> [:cat MaybeLease Span] MaybeLease])
     (m/=> hold [:=> [:cat MaybeLease :keyword Epoch] MaybeLease])
     (m/=> held? [:=> [:cat MaybeLease :keyword] :boolean])
     (m/=> release [:=> [:cat MaybeLease :keyword Epoch] MaybeLease])
     (m/=> deadline-at [:=> [:cat MaybeLease Epoch] [:maybe Epoch]])
     (m/=> lapsed? [:=> [:cat MaybeLease Epoch] :boolean])
     (m/=> ended-call? [:=> [:cat :any] :boolean])
     (m/=> time-left [:=> [:cat MaybeLease Epoch] [:maybe Epoch]])
     (m/=> hard-stop-at [:=> [:cat MaybeLease [:maybe Epoch] Epoch] [:maybe Epoch]])
     (m/=> warn-level [:=> [:cat MaybeLease Epoch] [:maybe (into [:enum] warn-levels)]])
     (m/=> note-warned [:=> [:cat MaybeLease :int] MaybeLease])
     (m/=> duration-text [:=> [:cat :int] [:string {:min 1}]])
     (m/=> warning-notice [:=> [:cat [:maybe TimeLease] Epoch :any] [:string {:min 1}]])
     (m/=> result-text
       [:=> [:cat [:maybe :string] :any]
        [:and {:gen/schema :string :gen/fmap #(str % marker)} :string
         [:fn #(clojure.string/includes? % marker)]]])))
