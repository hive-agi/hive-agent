;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget.boundary
  "What a kernel does with its lease between two turns, the same for both
   (hive-agent.loop.bb-ling and hive-agent.loop.drive): start the clock, tell
   the model when turns or time run low, and decide, when either has run out,
   whether the next call is the last.

   The lease is read from its atom every time, never kept: a grant, a loan or
   an answer may land while a turn, or the wait for an answer, goes on.

   Effects on the budget atom only. bb-clean."
  (:require [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.plea :as plea]
            [hive-agent.loop.time-budget :as tb]))

(defn start-clock!
  "Put the run's CLOCK on BUDGET* and start its time lease when the run has a
   wall-clock budget (:time-budget-ms, bounded by :time-ceiling-ms)."
  [budget* clock {:keys [time-budget-ms time-ceiling-ms]}]
  (let [lease (tb/lease (clock) time-budget-ms time-ceiling-ms)]
    (swap! budget* merge {:clock-fn clock} (when lease {:time lease}))))

(defn- with-low-water-notice
  "NOTICES plus the budget's LOW-WATER warning when `budget/should-warn?` at
   TURNS (noting it in BUDGET*, so each grant is announced once), else
   NOTICES."
  [budget* turns notices]
  (if (budget/should-warn? @budget* turns)
    (let [b (swap! budget* budget/note-warned)]
      (conj notices (budget/notice (budget/warning-notice b turns))))
    notices))

(defn- with-low-time-notice
  "NOTICES plus the clock's low-time warning when the run has a clock that
   reached a new warn level (noting it in BUDGET*, so each level is announced
   once per grant), else NOTICES."
  [budget* clock notices]
  (let [lease (:time @budget*)
        now   (when lease (clock))]
    (if-let [level (when lease (tb/warn-level lease now))]
      (do (swap! budget* update :time tb/note-warned level)
          (conj notices (budget/notice
                         (tb/warning-notice lease now (budget/hivemind-available? @budget*)))))
      notices)))

(defn with-low-notices
  "NOTICES plus the low-water and low-time warnings that are due. A FINAL? call
   gets none: it runs no tools, so nothing is left to act with."
  [{:keys [budget* turns clock final?]} notices]
  (if final?
    notices
    (->> notices
         (with-low-water-notice budget* turns)
         (with-low-time-notice budget* clock))))

(defn- last-call!
  "Close BUDGET* at NOW for its run's last call, when DUE? still holds for it: a
   grant that landed first keeps the run going. A plea still open is taken
   back. True when it was closed; from then on no grant is answered with yes."
  [budget* now due?]
  (when (:ending? (swap! budget* #(cond-> % (due? %) (budget/end now))))
    (plea/withdraw! budget*)
    true))

(defn out-of-time!
  "For a run whose clock ran out: wait for the answer to its open plea, as long
   as the plea lives (`tb/plea-wait-ms`), then `last-call!`. Falsy when minutes
   came, by the answer or by a grant of their own, and the run goes on."
  [budget* clock]
  (loop []
    (let [b    @budget*
          now  (clock)
          wait (if (plea/open? b)
                 (tb/plea-wait-ms (:time b) (plea/life-left b (tb/system-clock)) now)
                 0)]
      (when (and (pos? wait) (tb/lapsed? (:time b) now))
        (plea/await! budget* (min wait 1000))
        (recur))))
  (let [now (clock)]
    (last-call! budget* now #(tb/lapsed? (:time %) now))))

(defn told-to-end!
  "Whether an answer to a plea ended the run (kill, respawn, escalate): then its
   next call is its last (`last-call!`)."
  [budget* clock]
  (and (plea/ended? @budget*) (last-call! budget* (clock) some?)))

(defn out-of-turns!
  "`plea/run-out!`, with the lease closed when the next call is the last. The
   lease is read again as it is closed: turns granted while the run waited for
   its judge were promised, so it goes on with them, unless the answer ended the
   run or closed the lease."
  [budget* clock {:keys [turn] :as spent}]
  (let [told (plea/run-out! budget* spent)
        due? #(or (:ended? told) (:closed %) (budget/exhausted? % turn))]
    (cond
      (and told (not (:final? told)))         told
      (last-call! budget* (clock) due?)       told
      :else {:notices [(budget/notice (str "Your turn budget was extended while you waited. You now have "
                                           (budget/remaining @budget*) " turns left of "
                                           (budget/limit @budget*) "."))]
             :final?  false})))
