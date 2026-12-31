(ns hive-agent.router.review
  "Cross-family review stage decisions: after a cheap worker model finishes
   a task, a reviewer from a different model family reads its diff; approve
   sends the card to review, reject escalates the task one tier up.

   Pure: no I/O beyond @pools/defaults, no atoms, no clock, no literal
   provider or model names, no literal numbers.

   Config keys consumed, in addition to pools.clj's:
     [:router :families]       map of provider-string -> family-keyword
     [:router :review]         {:pool pool-keyword}
     [:router :escalation]     vector of pool-keywords, cheapest first
     [:router :strategies]     map of pool-keyword -> strategy-keyword"
  (:require [hive-agent.router.pools :as pools]
            [hive-agent.router.strategy :as strategy]
            [malli.core :as m]))

;; ── Resource-backed defaults ────────────────────────────────────────────

(defn default-families
  []
  (:families @pools/defaults))

(defn default-review
  []
  (:review @pools/defaults))

(defn default-escalation
  []
  (:escalation @pools/defaults))

(defn default-strategies
  []
  (:strategies @pools/defaults))

;; ── Schemas ─────────────────────────────────────────────────────────────

(def Worker
  "A worker that completed a task and whose output may need review."
  [:map
   [:provider :string]
   [:model :string]
   [:pool :keyword]])

(def Review
  "A review outcome: verdict, the worker's identity and pool, the reviewer,
   and optional notes (e.g. why the work was rejected)."
  [:map
   [:verdict [:enum :approve :reject]]
   [:worker Worker]
   [:reviewer [:map [:provider :string] [:model :string]]]
   [:notes {:optional true} :string]])

(def Decision
  "What to do with the review outcome."
  [:map
   [:action [:enum :to-review :escalate :needs-human]]
   [:worker Worker]
   [:reviewer [:map [:provider :string] [:model :string]]]
   [:to-pool {:optional true} :keyword]
   [:notes {:optional true} :string]])

;; ── Private helpers ─────────────────────────────────────────────────────

(defn- families
  "Effective provider -> family map: config over the defaults."
  [config]
  (merge (default-families) (get-in config [:router :families])))

(defn- strategies
  "Effective pool -> strategy map: config over the defaults."
  [config]
  (merge (default-strategies) (get-in config [:router :strategies])))

(defn- strategy-for
  "The strategy configured for `pool`, falling back to the :frontier one."
  [config pool]
  (let [ss (strategies config)]
    (or (get ss pool) (get ss :frontier))))

(defn- escalation-ladder
  "Effective escalation ladder: config over the defaults."
  [config]
  (or (get-in config [:router :escalation]) (default-escalation)))

(defn- review-pool-key
  "The pool keyword used for reviews: config over the default."
  [config]
  (or (get-in config [:router :review :pool]) (:pool (default-review))))

(defn- with-notes
  "Attach :notes to decision result only when the review carries them."
  [m review]
  (if (contains? review :notes)
    (assoc m :notes (:notes review))
    m))

;; ── Public API ──────────────────────────────────────────────────────────

(defn family
  "The family keyword of a provider string, from config [:router :families]
   merged over the defaults.  An unknown provider gives nil."
  [config provider]
  (get (families config) provider))

(defn reviewer-candidates
  "Return, as a vector in pool order, the members of the review pool whose
   family differs from the worker's family.

   A member whose family is unknown (nil) is NOT a candidate.  When the
   worker's own family is unknown, every member with a known family is a
   candidate."
  [config worker]
  (let [pool-key (review-pool-key config)
        ps       (pools/pools config)
        members  (get ps pool-key ())
        wf       (family config (:provider worker))]
    (vec (filter (fn [m]
                   (let [mf (family config (:provider m))]
                     (and mf (not= mf wf))))
                 members))))

(defn choose-reviewer
  "Apply the strategy for the review pool to the candidates for `worker`.
   Returns {:provider p :model m :family f :pool review-pool-keyword}
   or nil when there is no candidate or the strategy chooses none."
  [config ctx worker]
  (let [pool-key   (review-pool-key config)
        candidates (reviewer-candidates config worker)
        strat      (strategy-for config pool-key)]
    (when-let [member (strategy/choose-member strat candidates ctx)]
      (assoc member
             :family (family config (:provider member))
             :pool pool-key))))

(defn next-pool
  "The pool after `pool` in the escalation ladder.  The ladder is
   config [:router :escalation] when given, else the default vector.
   The last pool, or a pool not in the ladder, gives nil."
  [config pool]
  (let [ladder (escalation-ladder config)
        idx    (.indexOf ladder pool)]
    (when (and (>= idx 0) (< idx (dec (count ladder))))
      (nth ladder (inc idx)))))

(defn decide
  "Translate a review verdict into a decision.

   Returns for :approve:
     {:action :to-review :worker worker :reviewer reviewer}

   For :reject: when `(next-pool config (:pool worker))` is non-nil:
     {:action :escalate :to-pool that-pool :worker worker
      :reviewer reviewer :notes notes}
   when nil:
     {:action :needs-human :worker worker :reviewer reviewer :notes notes}

   :notes appears in the result only when the review carries it."
  [config review]
  (let [worker   (:worker review)
        reviewer (:reviewer review)
        base     {:worker worker :reviewer reviewer}]
    (case (:verdict review)
      :approve (with-notes (assoc base :action :to-review) review)
      :reject  (if-let [next-p (next-pool config (:pool worker))]
                 (with-notes (assoc base :action :escalate :to-pool next-p) review)
                 (with-notes (assoc base :action :needs-human) review)))))

;; ── Contracts ───────────────────────────────────────────────────────────

(m/=> family [:=> [:cat pools/Config :string] [:maybe :keyword]])
(m/=> reviewer-candidates [:=> [:cat pools/Config Worker] [:vector pools/PoolMember]])
(m/=> choose-reviewer [:=> [:cat pools/Config strategy/Ctx Worker]
                       [:maybe [:map [:provider :string]
                               [:model :string]
                               [:family [:maybe :keyword]]
                               [:pool :keyword]]]])
(m/=> next-pool [:=> [:cat pools/Config :keyword] [:maybe :keyword]])
(m/=> decide [:=> [:cat pools/Config Review] Decision])
