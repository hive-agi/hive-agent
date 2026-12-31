;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget.plead
  "What a running ling's request for more goes through: the lease's own judge
   while its bounds have room, its supervisor past them.

   `ask-for-more!` is the request_turns tool. The turns the lease can still
   give come at once. A run at its bounds whose vitals read live grows its
   lease as it would at exhaustion. What is left of the request, and every
   request for minutes, becomes a plea: the question goes to the supervisor on
   a thread of its own and the ling works on (hive-agent.loop.budget.plea).
   The answer is judged against the budget as it is when it COMES, so turns
   granted or spent in between are neither lost nor counted twice. With
   borrow_from the same tool takes turns from a relative (`borrow-from!`).

   JVM only (the hivemind judge parks a thread).

   Stratification: L1 route, L2 settle and open, L3 ask-for-more!."
  (:require [clojure.string :as str]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.hivemind-judge :as judge]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.vitals :as vitals]
            [hive-agent.swarm.hivemind.conversation :as conv]
            [hive-dsl.adt :as adt]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; L1: pure
;; =============================================================================

(defn- amount [n] (max 0 (long (or n 0))))

(defn- refusal
  "Why the request adds nothing whoever is asked, or nil."
  [budget turns minutes reason]
  (cond
    (= 0 turns minutes)
    "say how many turns, or how many minutes, you need"

    (str/blank? (str reason))
    "a request must say why more is needed"

    (:closed budget)
    (str "your supervisor already said no (" (:closed budget) ")")

    (and (zero? turns) (nil? (:time budget)))
    "this run has no clock, so there is nothing to extend: keep working"))

(defn- room
  "How many of `turns` the lease's own judge may still give."
  [budget turns live?]
  (long (cond
          (budget/extension-possible? budget)               (budget/clamp-grant budget turns)
          (and live? (= :vitals (budget/judge-key budget))) (:turns (budget/supervisor-grant budget turns))
          :else                                             0)))

(defn- shares
  "The part of a sound request each side answers: the judge now, the supervisor
   by a plea. Without a supervisor the judge answers for all the turns, and
   nobody can extend the clock."
  [budget turns minutes live?]
  (let [now  (min turns (room budget turns live?))
        left (- turns now)]
    (if (budget/plea-possible? budget)
      (cond-> {}
        (pos? now)              (assoc :now now)
        (pos? (+ left minutes)) (assoc :plea {:turns left :minutes minutes}))
      (cond-> {}
        (pos? turns)   (assoc :now turns)
        (pos? minutes) (assoc :refuse-minutes true)))))

(defn route
  "How a model's request is answered on `budget`, as
   {:now turns-to-ask-the-judge-for :plea {:turns n :minutes m} :refuse text}.
   Each key is absent when it does not apply. Pure.

   `live?` says the run's vitals read live: a live run at its bounds is the
   judge's to extend (it grows the lease), so it does not trouble the
   supervisor before the ceiling is reached."
  [budget {:keys [turns minutes reason]} live?]
  (let [turns   (amount turns)
        minutes (amount minutes)]
    (if-let [why (refusal budget turns minutes reason)]
      {:refuse why}
      (shares budget turns (if (:time budget) minutes 0) live?))))

(def ^:private silence
  (adt/make-variant :BudgetVerdict :verdict/denied
                    {:judge     :hivemind
                     :rationale "nobody answered your plea in time"}))

(defn settled-budget
  "`budget` with the plea `id`, made for `request`, answered by `consulted`
   (what the judge's `consult` returned; nobody answering is a denial): the
   verdict recorded, the lease closed when the supervisor said no to turns, the
   answer queued for the run. Unchanged when that plea is not open any more.
   Pure."
  [budget id request consulted]
  (if (or (:ending? budget) (not (plea/open? budget id)))
    budget
    (let [answer  (judge/consulted-verdict budget request consulted)
          verdict (or answer silence)
          no?     (and answer
                       (= :verdict/denied (:adt/variant answer))
                       (= :deny (get-in consulted [:parsed :decision]))
                       (pos? (amount (:turns request))))]
      (cond-> (-> budget
                  (budget/record request verdict)
                  (plea/settle id verdict))
        no? (budget/close (:rationale verdict))))))

;; =============================================================================
;; L2: effects
;; =============================================================================

(defn- live-vitals
  "The run's vitals when its kernel publishes them (:vitals-fn), else nil."
  [budget]
  (when-let [f (:vitals-fn budget)]
    (try (f) (catch Throwable t (log/debug t "[plead] vitals unreadable") nil))))

(defn- consult!
  "Walk the supervisor chain for the open plea `id` until somebody answers,
   its life ends or it is taken back."
  [budget* id request life-ms]
  (let [budget  @budget*
        hop-ms  (quot (long life-ms) (max 1 (count (judge/judges budget))))
        ask-fn  (:ask-fn budget)
        noting  (fn [envelope]
                  (let [ask-id (:ask-id envelope)
                        after  (swap! budget* (fn [b] (cond-> b
                                                        (plea/open? b id) (assoc-in [:plea :plea/ask-id] ask-id))))]
                    ;; taken back before the question went out: do not send it
                    (if (plea/open? after id)
                      (ask-fn envelope)
                      (conv/deliver-response! ask-id {:timeout true}))))
        asker   (assoc budget :ask-fn noting)]
    (judge/consult asker request
                   (fn [b r to]
                     (let [now  @budget*
                           ;; a peer it was deferred to gets what is left of its life
                           left (plea/life-left now (tb/system-clock))]
                       (when (and (plea/open? now id) (pos? left))
                         (judge/parse-answer
                          (judge/ask! (assoc b :judge-to to :ask-timeout-ms (min hop-ms left)) r))))))))

(defn- answer!
  "Get the plea `id` for `request` answered within `life-ms`, fold the answer
   into `budget*` and deliver its verdict to `settled`."
  [budget* {:keys [id request life-ms settled]}]
  (let [consulted (try (consult! budget* id request life-ms)
                       (catch Throwable t
                         (log/warn t "[plead] the plea could not be put to anybody")
                         nil))
        ;; minutes count from now, when the answer lands, not from the question
        after     (swap! budget* #(settled-budget % id (assoc request :now (budget/now-ms %)) consulted))]
    (deliver settled (some (fn [{:keys [verdict plea]}]
                             (when (= id (:plea/id plea)) verdict))
                           (:plea-answers after)))))

(defn- take-back!
  "End the question of a plea taken off the budget: its park is answered with
   a timeout, so the host drops the ask and nobody else is asked."
  [{:plea/keys [ask-id]}]
  (when ask-id (conv/deliver-response! ask-id {:timeout true})))

(defn open-plea!
  "Open a plea for `request` on `budget*` and put it to the supervisor on a
   thread of its own. Returns {:opened plea}, or {:already plea} when one is
   open. opts: :life-ms (default the budget's :plea-life-ms, else
   plea/default-life-ms), :run! (fn [thunk]) runs the asking (default a
   future)."
  ([budget* request] (open-plea! budget* request {}))
  ([budget* request {:keys [life-ms run!]}]
   (let [budget  @budget*
         life-ms (long (or life-ms (:plea-life-ms budget) plea/default-life-ms))
         id      (str (random-uuid))
         request (-> request
                     (assoc :plea/id id :source :agent)
                     (update :turn #(or % (:used budget 0))))
         p       (-> (plea/plea id request (tb/system-clock) life-ms)
                     (assoc :plea/withdraw! take-back!))
         after   (swap! budget* plea/open p)]
     (if-not (plea/open? after id)
       {:already (:plea after)}
       (do ((or run! (fn [thunk] (future (thunk))))
            #(answer! budget* {:id id :request request :life-ms life-ms :settled (:plea/settled p)}))
           {:opened p})))))

;; =============================================================================
;; L3: the request_turns tool
;; =============================================================================

(defn- asked-words [{:keys [turns minutes]}]
  (str/join " and " (cond-> []
                      (pos? (amount turns))   (conj (str turns " turns"))
                      (pos? (amount minutes)) (conj (str minutes " min")))))

(defn- plea-text [budget {:keys [opened already]} wanted]
  (let [left (tb/duration-text (plea/life-left {:plea (or opened already)} (tb/system-clock)))]
    (if opened
      (str "Your supervisor has been asked for " (asked-words wanted) " more (open for " left
           "). Do not wait: keep working on the " (budget/remaining budget)
           " turns you have, most valuable part first. The answer arrives as a message.")
      (str "You already have a plea open for " (asked-words (:plea/request already))
           " (" left " left to answer it). Keep working; do not ask again."))))

(defn ask-for-more!
  "Answer a running model's request {:turns :minutes :reason :progress} on
   `budget*` and return the text it reads. opts go to `open-plea!`."
  ([budget* request] (ask-for-more! budget* request {}))
  ([budget* request opts]
   (let [budget  @budget*
         v       (live-vitals budget)
         live?   (= :vitals/live (get-in v [:diagnosis :state]))
         request (assoc request :source :agent)
         {:keys [now plea refuse refuse-minutes]} (route budget request live?)
         judged  (when now
                   (budget/request! budget* (cond-> (assoc request :turns now)
                                              true (dissoc :minutes)
                                              ;; only a run at its bounds needs the vitals
                                              ;; judge; within them the policy chain answers
                                              (and live? (not (budget/extension-possible? budget)))
                                              (assoc :vitals v))))
         opened  (when plea
                   (open-plea! budget* (cond-> (merge request plea) v (assoc :vitals v)) opts))]
     (if refuse
       (str "Nothing was extended: " refuse ". You have " (budget/remaining budget)
            " turns left of " (budget/limit budget) ".")
       (str/join " " (remove nil?
                             [(when judged (budget/render-verdict (:budget judged) (:verdict judged)))
                              (when opened (plea-text @budget* opened plea))
                              (when refuse-minutes
                                "The clock was NOT extended: only a supervisor can, and this run cannot reach one.")]))))))

(defn borrow-from!
  "Answer a running model's request to take :turns from the lease of its
   relative :lender instead of asking for new ones, and return the text it
   reads. `ports` go to `ledger/borrow!`."
  ([budget* request] (borrow-from! budget* request {}))
  ([budget* {:keys [turns minutes lender] :as request} ports]
   (let [{:keys [ok? reason lender-left] :as loan}
         (ledger/borrow! ports (select-keys request [:borrower :lender :turns :reason]))
         budget @budget*]
     (str (if ok?
            (str "Borrowed " (:turns loan) " turns from " (:lender loan)
                 (when (< (:turns loan) (amount turns)) (str " (you asked for " turns ")"))
                 ", which keeps " lender-left ".")
            (str "Nothing was borrowed from " lender ": " reason "."))
          " You have " (budget/remaining budget) " turns left of " (budget/limit budget) "."
          (when (pos? (amount minutes))
            " Minutes cannot be borrowed: ask for them without borrow_from.")))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Asked
  "What the request_turns tool hands over."
  [:map
   [:turns {:optional true} [:maybe [:int {:min 0 :max 100000}]]]
   [:minutes {:optional true} [:maybe [:int {:min 0 :max 100000}]]]
   [:reason {:optional true} [:maybe :string]]
   [:progress {:optional true} [:maybe :string]]])

(m/=> route [:=> [:cat budget/TurnBudget Asked :boolean]
             [:map {:closed true}
              [:now {:optional true} pos-int?]
              [:plea {:optional true} [:map [:turns nat-int?] [:minutes nat-int?]]]
              [:refuse {:optional true} [:string {:min 1}]]
              [:refuse-minutes {:optional true} [:= true]]]])
(m/=> settled-budget [:=> [:cat budget/TurnBudget [:maybe :string] budget/Request [:maybe :map]] budget/TurnBudget])
