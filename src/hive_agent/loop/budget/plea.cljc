;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget.plea
  "A plea: a running ling's open question to its supervisor, kept on the
   budget value while the ling goes on working.

   An exhaustion ask parks the run until somebody answers. A plea does not: it
   is opened with turns still in hand, stays open for a life of its own, and
   its answer is folded into the budget when it comes. The run reads the
   answer at its next turn boundary (`drain-answers!`). Only a run that has
   nothing left to spend waits for it (`await!`), and a run that ends takes
   its open plea back (`withdraw!`), so no supervisor answers a dead ling.

   One plea is open at a time. The value under :plea on the budget:
     {:plea/id :plea/ask-id :plea/opened-at :plea/expires-at :plea/request
      :plea/settled <promise, delivered the verdict> :plea/withdraw! <fn of the plea>}
   Answers wait under :plea-answers as {:verdict BudgetVerdict :plea plea}.

   Who asks, and over what transport, is hive-agent.loop.budget.plead (JVM).

   Stratification: L1 pure functions of the budget, L2 effects on its atom.
   bb-clean."
  (:require [hive-agent.loop.budget :as budget]
            [hive-agent.loop.time-budget :as tb]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; L1: pure
;; =============================================================================

(def default-life-ms
  "How long a plea stays open. The ling works on meanwhile, so it can outlast a
   supervisor's long tool call."
  900000)

(defn plea
  "A new plea for `request`, opened at `now` for `life-ms`. Pure but for the
   promise it carries."
  [id request now life-ms]
  {:plea/id         (str id)
   :plea/opened-at  (long now)
   :plea/expires-at (+ (long now) (long life-ms))
   :plea/request    (select-keys request [:turns :minutes :reason :progress])
   :plea/settled    (promise)})

(defn open?
  "Whether a plea is open on `budget`; with `id`, whether it is that one."
  ([budget] (some? (:plea budget)))
  ([budget id] (and (some? id) (= id (:plea/id (:plea budget))))))

(defn open
  "`budget` with `p` open, unchanged when one is open already. Pure."
  [budget p]
  (if (open? budget) budget (assoc budget :plea p)))

(defn settle
  "`budget` with the plea `id` closed and `verdict` waiting for the run to
   read; unchanged when that plea is no longer the open one. Pure."
  [budget id verdict]
  (if (open? budget id)
    (-> budget
        (update :plea-answers (fnil conj []) {:verdict verdict :plea (:plea budget)})
        (dissoc :plea))
    budget))

(defn life-left
  "Milliseconds the open plea of `budget` still has at `now`, 0 without one."
  [budget now]
  (max 0 (- (long (get-in budget [:plea :plea/expires-at] 0)) (long now))))

(defn ends-run?
  "Whether `verdict`, read mid-run, ends the run after one report turn: an
   escalation (the work goes on elsewhere) or a kill."
  [verdict]
  (boolean (or (= :verdict/escalate (:adt/variant verdict))
               (:verdict/kill? verdict))))

(defn ended?
  "Whether an answer waiting on `budget` ends the run (`ends-run?`)."
  [budget]
  (boolean (some (comp ends-run? :verdict) (:plea-answers budget))))

(defn parks-run?
  "Whether a run on `budget` can only wait for its plea at `now`, on the lease's
   clock: one is open and the granted turns or the time are spent. Such a run is
   not stuck. Pure."
  [budget now]
  (boolean (and (open? budget)
                (or (budget/exhausted? budget (:used budget 0))
                    (tb/lapsed? (:time budget) now)))))

;; =============================================================================
;; L2: effects on the budget atom
;; =============================================================================

(defn drain-answers!
  "Take the answers waiting on `budget*`, oldest first; [] when none."
  [budget*]
  (if (seq (:plea-answers @budget*))
    (let [[before _] (swap-vals! budget* dissoc :plea-answers)]
      (vec (:plea-answers before)))
    []))

(defn answer-notices!
  "One notice per answer waiting on `budget*`, taken off it: what a kernel
   hands the model at its next call. A kill carries the wrap-up notice."
  [budget*]
  (mapv (fn [{:keys [verdict]}]
          (budget/notice (str "The answer to your plea. "
                              (budget/render-verdict @budget* verdict)
                              (when (:verdict/kill? verdict)
                                (str "\n\n" budget/wrap-up-notice)))))
        (drain-answers! budget*)))

(defn run-out!
  "The grant of `budget*` is used up: a decision, not a wall. Asks its judge,
   which waits for the answer of an open plea first. `spent` is {:turn
   :last-content :vitals}. Returns {:notices [...] :final? bool :ended? bool}:
   what the model is told at its next call, whether that call is its last, a
   report or the handover to a successor, and whether the answer itself ended
   the run (`ends-run?`). nil when the run ends without one."
  [budget* spent]
  (let [{:keys [verdict budget]}
        (budget/request! budget* (merge {:source :exhausted
                                         :turns  (:initial @budget*)
                                         :reason "kernel: the granted turns are used up"}
                                        spent))
        ;; A plea this ask settled is answered by VERDICT itself; an answer
        ;; that came earlier is still news to the model.
        earlier (if (:verdict/settled? verdict)
                  (do (drain-answers! budget*) [])
                  (answer-notices! budget*))
        text    (budget/render-verdict budget verdict)
        tell    (fn [text final?]
                  {:notices (conj earlier (budget/notice text)) :final? final?
                   :ended?  (ends-run? verdict)})]
    (case (:adt/variant verdict)
      :verdict/granted  (tell text false)
      :verdict/escalate (tell text true)
      (when (:wrap-up? budget)
        (tell (str text "\n\n" budget/wrap-up-notice) true)))))

(defn await!
  "Wait up to `timeout-ms` for the open plea of `budget*`. Returns its
   verdict, or nil when none is open or nobody answered in time."
  [budget* timeout-ms]
  (when-let [settled (get-in @budget* [:plea :plea/settled])]
    (deref settled (max 0 (long timeout-ms)) nil)))

(defn withdraw!
  "Take back the open plea of `budget*`, if any: the run ended, or it stopped
   waiting. Never throws."
  [budget*]
  (let [[before _] (swap-vals! budget* dissoc :plea)]
    (when-let [p (:plea before)]
      (try (when-let [f (:plea/withdraw! p)] (f p))
           (catch #?(:clj Throwable :cljs :default) _ nil))
      (deliver (:plea/settled p) nil)
      true)))

;; =============================================================================
;; Contracts
;; =============================================================================

#?(:bb nil
   :clj
   (do
     (def Plea
       [:map
        [:plea/id :string] [:plea/opened-at :int] [:plea/expires-at :int]
        [:plea/request :map] [:plea/settled {:gen/fmap (fn [_] (promise)) :gen/schema :nil} :any]])
     (def Budget [:map [:plea {:optional true} [:maybe Plea]]])
     (def BudgetAtom [:fn {:gen/schema Budget :gen/fmap atom} #(instance? clojure.lang.IAtom %)])
     (m/=> plea [:=> [:cat [:or :string :uuid] :map :int [:int {:min 0 :max 86400000}]] Plea])
     (m/=> open? [:function [:=> [:cat Budget] :boolean] [:=> [:cat Budget [:maybe :string]] :boolean]])
     (m/=> open [:=> [:cat Budget Plea] Budget])
     (m/=> settle [:=> [:cat Budget [:maybe :string] :any] Budget])
     (m/=> life-left [:=> [:cat Budget :int] nat-int?])
     (m/=> ends-run? [:=> [:cat [:maybe :map]] :boolean])
     (m/=> ended? [:=> [:cat Budget] :boolean])
     (m/=> parks-run? [:=> [:cat budget/TurnBudget tb/Epoch] :boolean])
     (m/=> drain-answers! [:=> [:cat BudgetAtom] [:vector :map]])
     (m/=> answer-notices! [:=> [:cat BudgetAtom] [:vector :map]])
     (m/=> run-out! [:=> [:cat BudgetAtom :map]
                     [:maybe [:map [:notices [:vector :map]] [:final? :boolean]]]])
     (m/=> await! [:=> [:cat BudgetAtom [:int {:gen/schema [:int {:min 0 :max 5}]}]] :any])
     (m/=> withdraw! [:=> [:cat BudgetAtom] [:maybe :boolean]])))
