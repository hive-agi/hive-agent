(ns hive-agent.hygiene.ledger
  "Pure session-activity ledger.  No I/O, no atoms, no clock reads —
   every threshold comes from the `config` argument."
  (:require [malli.core :as m]))

;; ── Schemas ──────────────────────────────────────────────────────────

(def Event
  "A single session-hygiene event."
  [:map
   [:session :string]
   [:kind [:enum :memory-write :kg-edge :kanban-update :wrap :compaction
           :tool-activity :context]]
   [:at :int]
   [:tokens {:optional true} [:and :int [:>= 0]]]])

(def Config
  "Configuration for session-activity analysis.
   All values are strictly positive ints (ms or token count)."
  [:map
   [:idle-gap-ms [:and :int [:> 0]]]
   [:wrap-stale-context-tokens [:and :int [:> 0]]]
   [:wrap-stale-active-ms [:and :int [:> 0]]]])

(def Summary
  "Per-session summary returned by `summary`."
  [:map
   [:session :string]
   [:events :int]
   [:counts [:map-of :keyword :int]]
   [:last-wrap-at [:maybe :int]]
   [:last-compaction-at [:maybe :int]]
   [:since-last-wrap-ms [:maybe :int]]
   [:active-ms :int]
   [:wrap-stale? :boolean]
   [:wrapped-since-compaction? :boolean]])

;; ── Public API ───────────────────────────────────────────────────────

(defn record
  "Return `ledger` with `event` appended to its session's vector.
   Creates the vector when the session is absent."
  [config ledger event]
  (update ledger (:session event) (fnil conj []) event))

(defn active-ms
  "Active time in ms over a session's event vector.
   Sort by :at, sum the gaps between consecutive events, but count a gap
   only when it is <= :idle-gap-ms (a longer gap is idle and adds 0).
   Empty or single-element vector returns 0."
  [config session-ledger]
  (let [idle-gap-ms (:idle-gap-ms config)
        sorted      (sort-by :at session-ledger)]
    (->> (partition 2 1 sorted)
         (reduce (fn [acc [a b]]
                   (let [gap (- (:at b) (:at a))]
                     (+ acc (if (<= gap idle-gap-ms) gap 0))))
                 0))))

(defn wrapped-since-compaction?
  "Did the session wrap between the previous compaction and the latest one?
   Let C be the :at of the latest :compaction event.
     No compaction         → true.
     One compaction (P = -∞) → true when some :wrap has  P < at <= C.
     Two+ compactions       → true when some :wrap has P < at <= C.
   Otherwise false."
  [session-ledger]
  (let [comp-ats (sort (map :at (filter #(= :compaction (:kind %)) session-ledger)))]
    (if (empty? comp-ats)
      true
      (let [c (last comp-ats)
            p (if (> (count comp-ats) 1) (nth comp-ats (- (count comp-ats) 2)) ##-Inf)]
        (boolean
         (some (fn [e]
                 (let [at (:at e)]
                   (and (< p at) (<= at c))))
               (filter #(= :wrap (:kind %)) session-ledger)))))))

(defn wrap-stale?
  "Is the work since the last :wrap large?
   Find the latest :wrap event.  When none, consider all events.
   True when EITHER the latest :context event after that point has
     :tokens >= :wrap-stale-context-tokens
   OR active-ms over those events >= :wrap-stale-active-ms.
   An empty event set is never stale."
  [config session-ledger]
  (let [last-wrap-at (->> session-ledger
                          (filter #(= :wrap (:kind %)))
                          last
                          :at)
        after-wrap   (if last-wrap-at
                       (filter #(> (:at %) last-wrap-at) session-ledger)
                       session-ledger)]
    (if (empty? after-wrap)
      false
      (let [latest-context (->> after-wrap
                                (filter #(= :context (:kind %)))
                                (sort-by :at)
                                last)
            by-tokens (and latest-context
                           (let [t (:tokens latest-context)]
                             (and t (>= t (:wrap-stale-context-tokens config)))))
            by-active (>= (active-ms config after-wrap)
                          (:wrap-stale-active-ms config))]
        (or by-tokens by-active)))))

(defn summary
  "Return a summary map for one session in the ledger.
   An unknown session returns defaults with :wrapped-since-compaction? true."
  [config ledger session now]
  (let [events (get ledger session [])
        last-wrap (->> events
                       (filter #(= :wrap (:kind %)))
                       last)
        last-comp (->> events
                       (filter #(= :compaction (:kind %)))
                       last)]
    {:session                session
     :events                 (count events)
     :counts                 (frequencies (map :kind events))
     :last-wrap-at           (:at last-wrap)
     :last-compaction-at     (:at last-comp)
     :since-last-wrap-ms     (when last-wrap (- now (:at last-wrap)))
     :active-ms              (active-ms config events)
     :wrap-stale?            (wrap-stale? config events)
     :wrapped-since-compaction? (wrapped-since-compaction? events)}))

;; ── Contracts ────────────────────────────────────────────────────────

(m/=> record [:=> [:cat Config [:map-of :string [:vector Event]] Event]
              [:map-of :string [:vector Event]]])

(m/=> active-ms [:=> [:cat Config [:vector Event]] :int])

(m/=> wrapped-since-compaction? [:=> [:cat [:vector Event]] :boolean])

(m/=> wrap-stale? [:=> [:cat Config [:vector Event]] :boolean])

(m/=> summary [:=> [:cat Config [:map-of :string [:vector Event]] :string :int]
               Summary])
