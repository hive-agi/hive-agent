;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.llm.turn-deadline
  "How long one LLM call may stay silent, how often it is then tried again,
   and what it ends as. Pure.

   A call runs in windows. A window ends when the call gave no sign of life for
   its length, every HTTP retry inside it included; the call is then tried
   again in a longer one until its retries, the limit all its windows share or
   the run's own clock ends it (after-silence, ended-detail).

   BRIDGE-HANG: lings that reported \"no turn
   completed in ~320s\" were mostly waiting on an LLM call that never
   returned. A Venice/kimi non-streaming request was accepted and answered
   with nothing. Each HTTP attempt waited out its read timeout, the HTTP layer
   retried it, and the recovery railway re-ran the whole call on its
   :overloaded rail, so one turn could sit for half an hour with no outcome.
   Because a turn's tool results reach the transcript only with the next
   request, the last tool got the blame.

   The policy here decides how long the call may take
   (resolve-deadline-ms) and what a call that ran out of time ends as
   (expired-detail): an Err detail that names the LLM call (:phase :llm,
   provider, model, attempts, elapsed) on a rail the run's exit already
   handles. A call whose last failure before the deadline was a rate limit
   stays a rate limit, so hive-agent.loop.rate-limit-park can park the run.
   Anything else is a :timeout on the :overloaded rail, marked exhausted
   because its retries were spent inside the deadline.

   The effect (a worker thread awaited with this deadline, cancelled on
   expiry) lives at the boundary, hive-agent.loop.bb-provider/chat-with-retry!."
  (:require [malli.core :as m]))

(def default-deadline-ms
  "How long the first window of one LLM call, HTTP retries and backoff
   included, waits without a sign of life before the call is tried again or the
   run is told it failed. Below the bb-ling stall watch (AGENT_STALL_MS,
   300000), so the ling hears of the silence before the coordinator reads it as
   blocked. A call that answers inside it, or whose stream still delivers, is
   not cut. One HTTP attempt slower than this (the read timeout,
   hive-agent.llm.openrouter/default-timeouts, is 300 s) is reported as a
   timeout here first. A socket read is not interruptible: the abandoned worker
   stays parked until its read timeout and then starts no further attempt."
  270000)

(defn resolve-deadline-ms
  "The deadline one call runs under: the call's own `requested` ms, else the
   host's `configured` ms, else default-deadline-ms. A non-positive or
   non-numeric value means no deadline (nil), so the unbounded behaviour stays
   reachable but has to be asked for."
  [requested configured]
  (let [v (cond (some? requested)  requested
                (some? configured) configured
                :else              default-deadline-ms)]
    (when (and (number? v) (pos? v))
      (long v))))

(def default-call-limit-ms
  "How long one LLM call may take in all, every window that timed out and was
   tried again included."
  900000)

(defn next-window-ms
  "The window the next try of a call gets after `windows` of them expired with
   no answer, or nil when `limit-ms` leaves no room for one. The first window
   was `window-ms`; each next one is twice as long, because a reply too long
   for one window is too long for the same window again. Pure."
  [{:keys [window-ms windows elapsed-ms limit-ms]}]
  (let [window (long window-ms)
        left   (- (max window (long limit-ms)) (long elapsed-ms))]
    (when (>= left window)
      (min left (* window (bit-shift-left 1 (min 20 (long windows))))))))

(def default-retries
  "How often a call without an answer is tried again when nobody named a
   number (the spawn schema's default of llm_retries). An explicit 0 is a
   number: the call then gets its one window."
  3)

(defn after-silence
  "What follows a window that ended without an answer: {:next-ms n}, the window
   of the next try, or {:ended-by k}, what ended the call:
     :run-clock   the run it belongs to is out of time (`run-lapsed?`). Named
                  before any other bound: the run then goes on to its wrap-up
                  call (hive-agent.loop.time-budget/ended-call?)
     :retries     its `retries` are used up (`retried` so far)
     :call-limit  `limit-ms`, shared by all windows of one call, leaves no room
   `over-limit?` marks a window that ended on that limit itself. Pure."
  [{:keys [retried retries run-lapsed? over-limit? window-ms elapsed-ms limit-ms]}]
  (cond
    run-lapsed?          {:ended-by :run-clock}
    over-limit?          {:ended-by :call-limit}
    (>= retried retries) {:ended-by :retries}
    :else
    (if-let [n (next-window-ms {:window-ms window-ms :windows (inc retried)
                                :elapsed-ms elapsed-ms :limit-ms limit-ms})]
      {:next-ms n}
      {:ended-by :call-limit})))

(m/=> next-window-ms
      [:=> [:cat [:map [:window-ms pos-int?] [:windows nat-int?] [:elapsed-ms nat-int?] [:limit-ms nat-int?]]]
       [:maybe pos-int?]])

(defn- rate-limited-err?
  "True when the last failure before the deadline was a rate limit."
  [err]
  (and (map? err)
       (or (= :rate-limited (:recovery/rail err))
           (= :rate-limited (:recovery/class err))
           (= :rate-limited (:error/type err))
           (= 429 (or (:status err) (get-in err [:evidence :status]))))))

(defn recorder-blamed?
  "True when at least half of the call's `elapsed-ms` went to the chat-point
   recorder (`recorder-ms`: time in append-messages!, i.e. waiting on the
   store lock or a slow transact), so the model is not what held the turn.
   Pure."
  [{:keys [recorder-ms elapsed-ms]}]
  (boolean (and (number? recorder-ms) (pos? recorder-ms)
                (number? elapsed-ms) (pos? elapsed-ms)
                (>= (* 2 (long recorder-ms)) (long elapsed-ms)))))

(defn expired-message
  "The human line of an expired call. It names the model call as the thing
   that hung, so nobody reads the hang as the last tool's, unless the time
   went to the chat-point recorder (`recorder-blamed?`): then it names the
   recorder and the store lock instead. Pure."
  [{:keys [provider model attempts elapsed-ms deadline-ms recorder-ms] :as facts}]
  (if (recorder-blamed? facts)
    (str "LLM call " (or (some-> provider name) "?") "/" (or model "?")
         " did not finish within " deadline-ms " ms (" elapsed-ms " ms elapsed): "
         recorder-ms " ms of it went to the chat-point recorder waiting on the"
         " store lock or a slow transact (append-messages!), not to the model")
    (str "LLM call " (or (some-> provider name) "?") "/" (or model "?")
         " gave no answer within " deadline-ms " ms (" elapsed-ms " ms elapsed, "
         (or attempts 0) " attempt(s)): the turn was waiting on the model,"
         " not on a tool")))

(defn expired-detail
  "The Err detail of a call that ran out of its deadline. `facts`:
     :provider :model  the request's
     :attempts         provider attempts started (0 = the first never returned)
     :elapsed-ms       wall time spent
     :deadline-ms      the deadline it ran under
     :last-error       the Err detail of the last failed attempt, or nil
   A rate limit before the deadline keeps its rail and evidence (status,
   Retry-After, reset, claim), so the run parks instead of failing. Anything
   else is :error/type :timeout on the :overloaded rail. Either way
   :recovery/exhausted is true: the retries were spent inside the deadline,
   and asking again in the same turn cannot help. Pure."
  [{:keys [provider model attempts elapsed-ms deadline-ms last-error] :as facts}]
  (let [rate? (rate-limited-err? last-error)
        rail  (if rate? :rate-limited :overloaded)]
    (cond-> (merge (when rate?
                     (select-keys last-error [:status :retry-after-ms :reset :claim :evidence :rate-limit/account]))
                   {:reason             :llm/turn-deadline
                    :message            (expired-message facts)
                    :phase              :llm
                    :error/type         (if rate? :rate-limited :timeout)
                    :error-class        rail
                    :recovery/rail      rail
                    :recovery/class     rail
                    :recovery/exhausted true
                    :recovery/attempts  (or attempts 0)
                    :attempts           (or attempts 0)
                    :elapsed-ms         elapsed-ms
                    :deadline-ms        deadline-ms})
      (some? provider)   (assoc :provider provider)
      (some? model)      (assoc :model model)
      (map? last-error)  (assoc :last-error
                                (select-keys last-error [:message :status :error/type
                                                         :recovery/class :recovery/rail])))))

(defn- end-words
  "Which bound ended a call that never answered, in words. Pure."
  [{:keys [ended-by retried retries limit-ms]}]
  (let [used (str retried " of " retries " retries used")]
    (case ended-by
      :retries    (if (zero? retries)
                    "ended by its retries: none were allowed (llm_retries 0)"
                    (str "ended by its retries: " used))
      :run-clock  (str "ended by the run's time budget, which ran out (" used ")")
      :call-limit (str "ended by the limit of one call, " limit-ms " ms (" used ")"))))

(defn ended-detail
  "`detail` (expired-detail, of the last window) as the Err the whole call ends
   with. `facts`: :attempts and :elapsed-ms over all windows, :retried,
   :retries, :limit-ms, :ended-by (after-silence) and :recorder-ms. The message
   names the attempts, the time and the bound that ended it. Pure."
  [detail {:keys [attempts elapsed-ms ended-by] :as facts}]
  (let [blamed (when (recorder-blamed? facts)
                 (expired-message (merge detail facts)))]
    (assoc detail
           :attempts          attempts
           :recovery/attempts attempts
           :elapsed-ms        elapsed-ms
           :ended-by          ended-by
           :message
           (str (or blamed
                    (str "LLM call " (or (some-> (:provider detail) name) "?") "/" (or (:model detail) "?")
                         " gave no answer: " attempts " attempt(s) in " elapsed-ms
                         " ms; the turn was waiting on the model, not on a tool"))
                "; " (end-words facts)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ExpiredFacts
  [:map
   [:provider {:optional true} :any]
   [:model {:optional true} [:maybe :string]]
   [:attempts {:optional true} [:maybe :int]]
   [:elapsed-ms :int]
   [:deadline-ms :int]
   [:last-error {:optional true} [:maybe :map]]])

(def EndedBy
  "The bounds that can end a call that never answered."
  [:enum :retries :run-clock :call-limit])

(m/=> after-silence
      [:=> [:cat [:map
                  [:retried nat-int?]
                  [:retries int?]
                  [:run-lapsed? {:optional true} :boolean]
                  [:over-limit? {:optional true} :boolean]
                  [:window-ms pos-int?]
                  [:elapsed-ms nat-int?]
                  [:limit-ms nat-int?]]]
       [:or
        [:map {:closed true} [:next-ms pos-int?]]
        [:map {:closed true} [:ended-by EndedBy]]]])

(m/=> ended-detail
      [:=> [:cat :map [:map
                       [:attempts nat-int?]
                       [:elapsed-ms nat-int?]
                       [:retried nat-int?]
                       [:retries int?]
                       [:limit-ms nat-int?]
                       [:ended-by EndedBy]]]
       [:map [:ended-by EndedBy] [:message :string]]])

(m/=> resolve-deadline-ms
      [:=> [:cat :any :any] [:maybe pos-int?]])

(m/=> expired-detail
      [:=> [:cat ExpiredFacts]
       [:map
        [:reason [:= :llm/turn-deadline]]
        [:phase [:= :llm]]
        [:error/type keyword?]
        [:recovery/rail [:enum :rate-limited :overloaded]]
        [:recovery/exhausted [:= true]]
        [:message :string]]])
