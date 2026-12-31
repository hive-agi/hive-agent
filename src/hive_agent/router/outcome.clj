(ns hive-agent.router.outcome
  "Pure functions for recording and reporting routed ling run outcomes.
   No I/O, no atoms, no clock reads — storage is a later concern."
  (:require [malli.core :as m]
            [malli.error :as me]))

;; ── Schemas ────────────────────────────────────────────────────────────────

(def Outcome
  "Schema for a single router outcome record."
  [:map {:closed true}
   [:run-id :string]
   [:provider :string]
   [:model :string]
   [:work-class :keyword]
   [:pool :keyword]
   [:strategy :keyword]
   [:result [:enum :pass :rejected :truncated :error :killed]]
   [:turns [:and :int [:>= 0]]]
   [:cost-usd [:and double? [:>= 0.0]]]
   [:reviewer {:optional true} [:map [:provider :string] [:model :string]]]
   [:at :int]])

(def ReportRow
  "Schema for one aggregated report row."
  [:map
   [:provider :string]
   [:model :string]
   [:work-class :keyword]
   [:runs :int]
   [:pass :int]
   [:pass-rate double?]
   [:turns-avg double?]
   [:cost-usd-total double?]
   [:cost-usd-per-pass [:maybe double?]]])

;; ── Public API ─────────────────────────────────────────────────────────────

(defn outcome
  "Validate and return the outcome map `m`, or throw with humanized errors."
  [m]
  (if (m/validate Outcome m)
    m
    (throw (ex-info "invalid router outcome"
                    {:errors (me/humanize (m/explain Outcome m))}))))

(defn report
  "Aggregate a sequence of outcomes into report rows.
   Each row groups by [provider model work-class] and computes summary stats.
   Sorted by provider, model, then (name work-class)."
  [outcomes]
  (let [grouped (group-by (juxt :provider :model :work-class) outcomes)]
    (vec (sort-by (fn [{:keys [provider model work-class]}]
                    [provider model (name work-class)])
                  (for [[[provider model work-class] os] grouped
                        :let [runs (count os)
                              passes (count (filter #(= :pass (:result %)) os))
                              pass-rate (if (zero? runs) 0.0 (/ (double passes) (double runs)))
                              turns-avg (if (zero? runs)
                                          0.0
                                          (/ (double (reduce + 0 (map :turns os))) (double runs)))
                              cost-total (double (reduce + 0.0 (map :cost-usd os)))]]
                    {:provider provider
                     :model model
                     :work-class work-class
                     :runs runs
                     :pass passes
                     :pass-rate pass-rate
                     :turns-avg turns-avg
                     :cost-usd-total cost-total
                     :cost-usd-per-pass (if (zero? passes) nil (/ cost-total (double passes)))})))))

(defn weights
  "Compute pool weights from report rows.
   For each [provider model] pair, compute overall pass-rate across all its
   work-class rows, then weight = (max floor (Math/round (* scale rate))) as
   a long. `config` carries :floor and :scale, both positive integers: the
   scale is the weight of a model that always passes, and the floor keeps a
   failing model from being starved to zero."
  [{:keys [floor scale]} report-rows]
  (let [by-pair (group-by (juxt :provider :model) report-rows)]
    (into {}
          (for [[[provider model] rows] by-pair
                :let [total-runs (reduce + 0 (map :runs rows))
                      total-pass (reduce + 0 (map :pass rows))
                      rate (if (zero? total-runs) 0.0 (/ (double total-pass) (double total-runs)))
                      w (max (long floor) (long (Math/round (* (double scale) rate))))]]
            [[provider model] w]))))

;; ── Contracts ──────────────────────────────────────────────────────────────

(m/=> outcome [:=> [:cat [:map]] Outcome])
(m/=> report [:=> [:cat [:sequential Outcome]] [:vector ReportRow]])
(def WeightConfig
  "Weight policy, supplied by config: no number lives in this namespace."
  [:map [:floor pos-int?] [:scale pos-int?]])

(m/=> weights [:=> [:cat WeightConfig [:vector ReportRow]] [:map-of [:tuple :string :string] pos-int?]])
