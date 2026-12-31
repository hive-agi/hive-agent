;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip.limits
  "The limits of hive-agent.swarm.wip, read from a raw config value.

   Never throws, and never makes a limit larger by accident: number text is read
   as the number, a number out of bounds becomes the nearest bound, and a worse
   memory state never gets more places than a better one. What was not used as
   given is in :ignored, as {:path :given :why}, for the caller to log. Pure."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def default-limits
  "Builder places by memory state and over the limit, the units a ling costs,
   the bounds past which load and swap take a state off, and the waiting times.
   OFF unless config says otherwise."
  {:enabled?          false
   :places            {:ok 10 :tight 6 :low 3 :crit 0}
   :overshoot-places  2
   :cost              {:builder 2 :reader 1}
   :max-load-per-core 1.0
   :max-swap-pct      90.0
   :aging-ms          (* 20 60 1000)
   :helper-wait-ms    (* 10 60 1000)
   :max-wait-ms       (* 120 60 1000)
   :read-only-presets #{}
   :ignored           []})

(def ^:private max-places
  "More builders than any one host runs. A bigger number is a mistake."
  100)

(def ^:private minute-ms 60000)

(def ^:private number-bounds
  "The smallest and the biggest value a config number may have."
  {:places            [1 max-places]
   :overshoot-places  [0 max-places]
   :max-load-per-core [0.0 1000.0]
   :max-swap-pct      [0.0 100.0]
   :aging-ms          [minute-ms (* 24 60 minute-ms)]
   :helper-wait-ms    [minute-ms (* 24 60 minute-ms)]
   :max-wait-ms       [minute-ms (* 24 60 minute-ms)]})

(def ^:private number-paths
  [[:places :ok] [:places :tight] [:places :low] [:overshoot-places]
   [:max-load-per-core] [:max-swap-pct] [:aging-ms] [:helper-wait-ms] [:max-wait-ms]])

(defn- as-double
  "The number `v` is or spells, or nil. NaN is no number."
  [v]
  (let [d (cond (number? v) (double v)
                (string? v) (parse-double (str/trim v)))]
    (when-not (or (nil? d) (NaN? d)) d)))

(defn- read-number
  "The value config gives at `path`, inside its bounds, whole where the bounds
   are: {:value n}, with :why when it is not what was given."
  [path given default]
  (let [[low high] (number-bounds (first path))
        whole?     (integer? low)
        d          (as-double given)]
    (cond
      (nil? given) {:value default}
      (nil? d)     {:value default :why :not-a-number}
      (< d low)    {:value low :why :too-small}
      (> d high)   {:value high :why :too-big}
      whole?       (cond-> {:value (long d)}
                     (not (== d (long d))) (assoc :why :rounded-down))
      :else        {:value d})))

(defn- ignore
  "`limits` with a note that what config gave at `path` was not used as given.
   A number changed on two grounds gets a note for each, in that order."
  [limits path given why]
  (update limits :ignored conj {:path path :given given :why why}))

(defn- with-numbers
  "`limits` with the numbers of the config map `m`."
  [limits m]
  (reduce (fn [acc path]
            (let [given               (get-in m path)
                  {:keys [value why]} (read-number path given (get-in acc path))]
              (cond-> (assoc-in acc path value)
                why (ignore path given why))))
          limits
          number-paths))

(defn- worse-is-never-more
  "`limits` with :low <= :tight <= :ok, by lowering the worse state."
  [limits m]
  (reduce (fn [acc [better worse]]
            (let [bound (get-in acc [:places better])
                  path  [:places worse]
                  given (get-in m path)]
              (if (<= (get-in acc path) bound)
                acc
                (cond-> (assoc-in acc path bound)
                  ;; what is no number was never used, so only its own note is true
                  (as-double given) (ignore path given :more-than-a-better-state)))))
          limits
          [[:ok :tight] [:tight :low]]))

(defn- preset-name
  "The name the config value `v` gives, or nil."
  [v]
  (when (or (string? v) (ident? v))
    (not-empty (str/trim (name v)))))

(defn- with-presets
  "`limits` with the :read-only-presets of a config map: a list of names. What
   is no name is left out, so its lings count as builders."
  [limits {presets :read-only-presets}]
  (cond
    (nil? presets)
    limits

    (or (map? presets) (not (coll? presets)))
    (ignore limits [:read-only-presets] presets :not-a-list)

    :else
    (cond-> (assoc limits :read-only-presets (into #{} (keep preset-name) presets))
      (not-every? preset-name presets) (ignore [:read-only-presets] presets :not-all-names))))

(defn- note-the-rest
  "`limits` with a note for every entry of `m` that has no meaning here."
  [limits {:keys [places enabled?] :as m}]
  (let [counts  (when (map? places) places)
        unknown (concat (map vector (remove #{:enabled? :read-only-presets}
                                            (keys (apply dissoc m (keys number-bounds)))))
                        (map #(vector :places %) (keys (dissoc counts :ok :tight :low :crit))))]
    (cond-> (reduce #(ignore %1 %2 (get-in m %2) :unknown-key) limits unknown)
      (not= counts places)                         (ignore [:places] places :not-a-map)
      (not (contains? #{nil 0} (:crit counts)))    (ignore [:places :crit] (:crit counts) :always-zero)
      (not (contains? #{nil true false} enabled?)) (ignore [:enabled?] enabled? :not-true-or-false))))

(defn- plain
  "A map any key can be looked up in; a sorted one throws on a foreign key."
  [m]
  (let [flat (into {} m)]
    (cond-> flat
      (map? (:places flat)) (update :places #(into {} %)))))

(defn read-limits
  "The limits the raw config value `raw` (nil = none) declares over
   `default-limits`. :enabled? only when it is exactly true."
  [raw]
  (if (map? raw)
    (let [{:keys [places] :as m} (plain raw)
          numbers (cond-> m (not (map? places)) (dissoc :places))]
      (-> (assoc default-limits :enabled? (true? (:enabled? m)))
          (with-numbers numbers)
          (worse-is-never-more numbers)
          (with-presets m)
          (note-the-rest m)))
    (cond-> default-limits
      (some? raw) (ignore [] raw :not-a-map))))

(def Limits
  [:map
   [:enabled? :boolean]
   [:places [:and
             [:map [:ok pos-int?] [:tight pos-int?] [:low pos-int?] [:crit [:= 0]]]
             [:fn {:error/message "a worse state has more places"}
              (fn [{:keys [ok tight low]}] (<= low tight ok))]]]
   [:overshoot-places nat-int?]
   [:cost [:map [:builder pos-int?] [:reader pos-int?]]]
   [:max-load-per-core number?]
   [:max-swap-pct number?]
   [:aging-ms pos-int?]
   [:helper-wait-ms pos-int?]
   [:max-wait-ms pos-int?]
   [:read-only-presets [:set :string]]
   [:ignored [:vector [:map [:path [:vector :any]] [:given :any] [:why :keyword]]]]])

(m/=> read-limits [:=> [:cat :any] Limits])
