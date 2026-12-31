;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.delivery
  "Did a run that ended :completed actually deliver? Pure verdicts.

   A ling can end `completed` without having delivered, and the
   coordinator cannot tell from the class alone. Two suspicions, each a
   pure function of the run's facts:

     :ended-blocked   the run's last attention signal (a :blocked shout or
                      an :ask) was never answered, and the run then exited
                      :completed. It stopped on a question, not on a result.
     :no-deliverable  a kanban-linked run left nothing behind in its cwd:
                      zero commits ahead of its base and a clean tree.

   The class taxonomy is NOT changed: a suspect completion is still
   :sense/completed (it ended normally; the exit contract is about HOW a run
   ended, and that is true). The suspicion rides as :detail {:suspect kw},
   plus :evidence for the delivery facts, and prefixes the sense text, so
   `ss recent` / `ss drain` show it without any reader learning a new class.
   That is the smaller change: no class, alias, collapse key or receptor
   filter moves.

   Stratum: L0 vocabulary + L1 calculations. No I/O. Evidence is gathered
   at the exit-hop boundary through a port (hive-agent.loop.delivery-evidence)
   and handed in as a value.")

;; =============================================================================
;; L0 — Vocabulary
;; =============================================================================

(def attention-classes
  "Sense classes that ask the coordinator for something. A run whose last
   such signal is unanswered has not finished its task."
  #{:sense/blocked :sense/ask})

(def completed-terminations
  "Terminations that read as a clean finish. nil is the exit contract's
   default (a payload that does not say why it stopped completed)."
  #{:completed nil})

(def suspect-precedence
  "When several suspicions hold, the first wins the :suspect slot: an
   unanswered question is what the coordinator must act on first."
  [:ended-blocked :no-deliverable])

;; =============================================================================
;; L1 — Verdicts
;; =============================================================================

(defn- kw [v]
  (cond (keyword? v) v
        (and (string? v) (seq v)) (keyword v)
        :else nil))

(defn ended-blocked
  "Run facts -> {:suspect :ended-blocked} | nil.
   `facts` is {:termination kw-or-nil
               :attention   {:class sense-class :answered? bool} | nil},
   the attention being the run's LAST non-terminal sense. Suspect when the
   run completed and that sense is an attention class nobody answered. Pure."
  [{:keys [termination attention]}]
  (when (and (contains? completed-terminations (kw termination))
             (contains? attention-classes (:class attention))
             (not (:answered? attention)))
    {:suspect :ended-blocked}))

(defn no-deliverable
  "Delivery facts -> {:suspect :no-deliverable} | nil.
   `facts` is {:termination kw-or-nil :kanban-task-id id-or-nil
               :evidence {:commits-ahead n :dirty? bool ...} | nil}.
   Suspect only for a completed, kanban-linked run whose evidence is KNOWN
   to show zero commits ahead and a clean tree. A run with no kanban task
   (a read-only scout, a question) is never suspect; unknown evidence (no
   cwd, not a git repo, a git failure) is never suspect either. Pure.
   For several recorded trees, every readable tree must be clean and have
   zero commits ahead; any delivered tree defeats the suspicion."
  [{:keys [termination kanban-task-id evidence]}]
  (let [trees (if (map? evidence) [evidence] evidence)]
    (when (and (contains? completed-terminations (kw termination))
               (some? kanban-task-id)
               (seq trees)
               (every? #(and (map? %)
                             (= 0 (:commits-ahead %))
                             (false? (:dirty? %))) trees))
      {:suspect :no-deliverable})))

(defn pick-suspect
  "The suspicion that wins among `suspects` (keywords, nils allowed) by
   suspect-precedence, else the first unknown one, else nil. Pure."
  [& suspects]
  (let [present (set (keep kw suspects))]
    (or (some present suspect-precedence)
        (first (keep kw suspects)))))

(defn suspect-text
  "`text` prefixed with the suspicion, once. nil suspect leaves it. Pure."
  [suspect text]
  (let [text   (or text "")
        prefix (when-let [s (kw suspect)] (str "SUSPECT " (name s) ": "))]
    (if (or (nil? prefix) (.startsWith ^String text "SUSPECT "))
      text
      (str prefix text))))
