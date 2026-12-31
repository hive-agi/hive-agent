;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.suspect
  "Suspect completions: a :sense/completed that may not have delivered.

   The sense log already holds every sense a ling made, so the run facts
   the :ended-blocked verdict needs (the ling's last attention sense, and
   whether anyone answered it) are read off the log VALUE here; the verdict
   itself is hive-agent.loop.delivery/ended-blocked. A :suspect the shout
   already carries (the adapter's :no-deliverable, decided at the exit hop)
   competes with it by delivery/pick-suspect.

   An attention sense (blocked, ask) is ANSWERED once `mark-answered` saw a
   reply to it: a coordinator `ss reply`, the host resolving the ask, or a
   resolving shout of the same agent (`resolving-events`). A plea
   (:sense/detail :plea-id) blocks nobody: its asker works on, so neither its
   progress answers the plea nor an open plea makes its completion suspect.

   The class is never changed: the suspicion is :sense/detail :suspect plus
   a \"SUSPECT <kind>: \" prefix on :sense/text, so `ss recent` and
   `ss drain` show it with no new class to tune to.

   Stratum: Pure. Functions of log values and senses."
  (:require [hive-agent.loop.delivery :as delivery]
            [hive-agent.sixth-sense.log :as slog]))

(def resolving-events
  "Event types of a shout that is NOT a sense but means the speaking ling's
   pending blocker was resolved: it reported progress, or the host answered
   its ask. Both spellings, since a shout may have crossed JSON. A new
   resolving signal is one entry here."
  #{:progress :ask-answered "progress" "ask-answered"})

(defn resolving-shout?
  "Does `shout` resolve its speaker's pending attention sense? Pure."
  [shout]
  (contains? resolving-events (or (:event-type shout) (:event_type shout))))

(defn- latest-of
  "[seq-no sense] of `agent`'s newest sense in `log` that is no plea, or nil."
  [log agent]
  (some (fn [[_ s :as e]]
          (when (and (= agent (:sense/agent s))
                     (nil? (get-in s [:sense/detail :plea-id])))
            e))
        (rseq (vec (:entries log)))))

(defn attention-of
  "The run facts' :attention for `agent`: {:class :answered?} of its newest
   sense when that is an attention sense, else nil (its newest sense ended a
   run, or it has none). Pure."
  [log agent]
  (when-let [[_ s] (latest-of log agent)]
    (when (contains? delivery/attention-classes (:sense/class s))
      {:class     (:sense/class s)
       :answered? (true? (get-in s [:sense/detail :answered]))})))

(defn- with-suspect
  "`sense` with `suspect` as its detail :suspect and text prefix; nil keeps it."
  [sense suspect]
  (if-not suspect
    sense
    (-> sense
        (assoc-in [:sense/detail :suspect] suspect)
        (update :sense/text #(delivery/suspect-text suspect %)))))

(defn annotate
  "`sense` as heard against `log`: a completion whose agent's newest sense
   is an unanswered attention sense gains :suspect :ended-blocked; a
   :suspect the shout already carried competes by precedence. Every other
   sense is returned unchanged. Pure."
  [log sense]
  (if-not (= :sense/completed (:sense/class sense))
    sense
    (let [detail  (:sense/detail sense)
          blocked (:suspect (delivery/ended-blocked
                             {:termination (:termination detail)
                              :attention   (attention-of log (:sense/agent sense))}))]
      (with-suspect sense (delivery/pick-suspect blocked (:suspect detail))))))

(defn carry
  "A folded completion `target` after absorbing `incoming` (the completion
   the folding shout was perceived as): `incoming`'s :evidence joins the
   target's detail and the stronger :suspect of the two wins. Pure."
  [target incoming]
  (let [d      (:sense/detail incoming)
        target (cond-> target
                 (:evidence d) (assoc-in [:sense/detail :evidence] (:evidence d)))]
    (with-suspect target (delivery/pick-suspect (get-in target [:sense/detail :suspect])
                                                (:suspect d)))))

(defn amend
  "`folded`, the log after a fold rewrote retained sense `n` of `log` in
   place (so its sequence number, and every cursor past it, was kept),
   with an AMENDING sense appended when the fold changed that sense's
   :suspect: a copy under a fresh :sense/id with detail :amends n (the
   first sense amended, when `n` is itself an amendment), so a consumer
   that already drained `n` hears the change on its next drain. A fold
   that leaves :suspect alone (turns, tool-calls, exits) appends nothing.
   Pure."
  [log folded n]
  (let [at      (fn [l] (some (fn [[k s]] (when (= k n) s)) (:entries l)))
        before  (at log)
        after   (at folded)
        suspect #(get-in % [:sense/detail :suspect])]
    (if (or (nil? after) (= (suspect before) (suspect after)))
      folded
      (let [m (or (get-in before [:sense/detail :amends]) n)]
        (slog/append folded (-> after
                                (assoc :sense/id (str (:sense/id after) "#amends-" m))
                                (assoc-in [:sense/detail :amends] m)))))))

(defn- answer-where
  "`log` with every attention sense `pred` holds for marked :answered."
  [log pred]
  (update log :entries
          (fn [es] (mapv (fn [[k s :as e]]
                           (if (and (contains? delivery/attention-classes (:sense/class s))
                                    (pred k s))
                             [k (assoc-in s [:sense/detail :answered] true)]
                             e))
                         es))))

(defn mark-answered
  "`log` with `agent`'s newest sense marked :answered when it is an
   attention sense. Anything else leaves the log unchanged. Pure."
  [log agent]
  (if-let [[n _] (latest-of log agent)]
    (answer-where log (fn [k _] (= k n)))
    log))

(defn mark-ask-answered
  "`log` with the attention sense whose id or detail :ask-id is `ask-id`
   marked :answered, whoever made it. Pure."
  [log ask-id]
  (let [id (str ask-id)]
    (answer-where log (fn [_ s] (or (= id (:sense/id s))
                                    (= id (get-in s [:sense/detail :ask-id])))))))

(defn mark-resolved
  "`log` after the resolving `shout` of `agent`: its pending attention sense
   answered, and so is the ask the shout names (the host telling a supervisor
   how an ask was answered), a plea included. Pure."
  [log agent shout]
  (let [ask-id (or (:ask-id shout) (get-in shout [:data :ask-id]))]
    (cond-> (mark-answered log agent)
      ask-id (mark-ask-answered ask-id))))

(defn mark-to-answered
  "`log` after the coordinator replied `to`: the attention sense whose id or
   :ask-id is `to` (`mark-ask-answered`), else, when `to` is an agent id,
   that agent's newest sense (`mark-answered`). Pure."
  [log to]
  (let [by-ask (mark-ask-answered log to)]
    (if (= by-ask log)
      (mark-answered log (str to))
      by-ask)))
