(ns hive-agent.router.health
  "Pure functions for deriving an :unhealthy set from observed provider events.
   No I/O, no atoms, no clock reads — the current time is an explicit argument.
   Thresholds come from a config map, never as literals."
  (:require [malli.core :as m]))

;; ── Schemas ────────────────────────────────────────────────────────────────

(def Event
  "A single observation of a provider/model interaction outcome."
  [:map
   [:provider :string]
   [:model :string]
   [:class [:enum :rate-limited :error :never-started :ok]]
   [:at :int]])

(def HealthConfig
  "Configuration for health determination.
   :window-ms  — lookback window in milliseconds (strictly positive).
   :thresholds — per-class event counts that mark a member unhealthy."
  [:map
   [:window-ms [:and :int [:> 0]]]
   [:thresholds [:map-of :keyword [:and :int [:> 0]]]]])

;; ── Public API ──────────────────────────────────────────────────────────────

(defn unhealthy
  "Return the set of [provider model] pairs that are unhealthy according
   to `config` given the observation window ending at `now` (epoch ms).

   A pair is unhealthy when, counting only events with
     (- now window-ms) < at <= now,
   any class present in :thresholds meets or exceeds its threshold.

   An :ok event at time T clears every earlier event for the same pair —
   only events after the pair's latest :ok (if any) are counted.
   Classes absent from :thresholds never contribute to unhealthiness."
  [config now events]
  (let [window-ms  (:window-ms config)
        thresholds (:thresholds config)
        cutoff     (- now window-ms)]
    (reduce-kv
      (fn [acc [provider model] pair-events]
        (let [latest-ok (reduce max ##-Inf
                                (map :at (filter #(= :ok (:class %)) pair-events)))
              relevant  (filter (fn [e]
                                  (and (> (:at e) cutoff)
                                       (<= (:at e) now)
                                       (> (:at e) latest-ok)))
                                pair-events)
              counts    (frequencies (map :class relevant))]
          (if (some (fn [[class threshold]]
                      (>= (get counts class 0) threshold))
                    thresholds)
            (conj acc [provider model])
            acc)))
      #{}
      (group-by (juxt :provider :model) events))))

(defn prune
  "Return the vector of events from `events` that fall inside
   the window ending at `now`.  Order is preserved.

   An event is kept when  (- now window-ms) < at <= now."
  [config now events]
  (let [window-ms (:window-ms config)
        cutoff    (- now window-ms)]
    (filterv (fn [e]
               (and (> (:at e) cutoff)
                    (<= (:at e) now)))
             events)))

;; ── Contracts ──────────────────────────────────────────────────────────────

(m/=> unhealthy [:=> [:cat HealthConfig :int [:vector Event]]
                 [:set [:tuple :string :string]]])

(m/=> prune [:=> [:cat HealthConfig :int [:vector Event]]
              [:vector Event]])
