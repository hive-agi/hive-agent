(ns hive-agent.swarm.wip.limits-test
  "Reading the limits from config: never a throw, never a larger limit by
   accident, and a note of whatever was not used as given."
  (:require [clojure.test :refer [are deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.wip.limits :as limits]
            [malli.core :as m]))

(defn- notes [raw] (mapv (juxt :path :why) (:ignored (limits/read-limits raw))))

(deftest the-queue-is-off-unless-config-says-exactly-true
  (are [raw on?] (= on? (:enabled? (limits/read-limits raw)))
    nil                 false
    {}                  false
    {:enabled? "true"}  false
    {:enabled? 1}       false
    {:enabled? false}   false
    {:enabled? true}    true)
  (is (= [[[:enabled?] :not-true-or-false]] (notes {:enabled? "true"}))))

(deftest config-that-says-nothing-is-the-defaults-without-a-note
  (are [raw] (= limits/default-limits (limits/read-limits raw))
    nil {} {:enabled? false} {:places {}} {:places {:crit 0}}))

(deftest places-are-read-and-bounded
  (are [places read] (= read (:places (limits/read-limits {:places places})))
    {:ok "6"}                       {:ok 6 :tight 6 :low 3 :crit 0}
    {:ok " 12 "}                    {:ok 12 :tight 6 :low 3 :crit 0}
    {:ok 2.0}                       {:ok 2 :tight 2 :low 2 :crit 0}
    {:ok 4.9}                       {:ok 4 :tight 4 :low 3 :crit 0}
    {:low 9}                        {:ok 10 :tight 6 :low 6 :crit 0}
    {:ok 2 :tight 5 :low 4}         {:ok 2 :tight 2 :low 2 :crit 0}
    {:ok 0 :tight -4 :low "x"}      {:ok 1 :tight 1 :low 1 :crit 0}
    {:ok 99999999999999999999N}     {:ok 100 :tight 6 :low 3 :crit 0}
    {:ok Long/MAX_VALUE}            {:ok 100 :tight 6 :low 3 :crit 0}
    {:ok ##Inf :tight ##NaN}        {:ok 100 :tight 6 :low 3 :crit 0}
    {:crit 5}                       {:ok 10 :tight 6 :low 3 :crit 0}
    "many"                          {:ok 10 :tight 6 :low 3 :crit 0}))

(deftest the-other-numbers-are-read-and-bounded
  (are [k given read] (= read (get (limits/read-limits {k given}) k))
    :overshoot-places  0         0
    :overshoot-places  "3"       3
    :overshoot-places  -1        0
    :overshoot-places  nil       2
    :max-load-per-core "0.5"     0.5
    :max-load-per-core 2         2.0
    :max-load-per-core ##NaN     1.0
    :max-swap-pct      75        75.0
    :max-swap-pct      250       100.0
    :aging-ms          120000    120000
    :aging-ms          5         60000
    :aging-ms          "x"       1200000
    :helper-wait-ms    "180000"  180000
    :helper-wait-ms    nil       600000
    :max-wait-ms       nil       7200000
    :max-wait-ms       1         60000
    :max-wait-ms       "300000"  300000))

(deftest read-only-presets-are-names
  (are [given read] (= read (:read-only-presets (limits/read-limits {:read-only-presets given})))
    ["reader" :scout 'judge] #{"reader" "scout" "judge"}
    #{"reader"}              #{"reader"}
    ["reader" nil 7 " "]     #{"reader"}
    "reader"                 #{}
    {:reader 1}              #{}))

(deftest what-was-not-used-as-given-is-noted
  (are [raw noted] (= noted (notes raw))
    []                             [[[] :not-a-map]]
    {:places "many"}               [[[:places] :not-a-map]]
    {:places {:ok "six"}}          [[[:places :ok] :not-a-number]]
    {:places {:ok 1e30}}           [[[:places :ok] :too-big]]
    {:places {:low 0}}             [[[:places :low] :too-small]]
    {:places {:ok 7.5}}            [[[:places :ok] :rounded-down]]
    {:places {:low 9}}             [[[:places :low] :more-than-a-better-state]]
    {:places {:ok 4 :tight "six"}} [[[:places :tight] :not-a-number]]
    {:places {:ok 4 :tight 7.5}}   [[[:places :tight] :rounded-down] [[:places :tight] :more-than-a-better-state]]
    {:places {:ok 4 :tight 1000}}  [[[:places :tight] :too-big] [[:places :tight] :more-than-a-better-state]]
    {:places {:crit 2}}            [[[:places :crit] :always-zero]]
    {:places {"ok" 2}}             [[[:places "ok"] :unknown-key]]
    {:place {:ok 2}}               [[[:place] :unknown-key]]
    {:read-only-presets "reader"}  [[[:read-only-presets] :not-a-list]]
    {:read-only-presets ["a" nil]} [[[:read-only-presets] :not-all-names]]
    {:places {:ok "6"}}            []))

(def ^:private gen-value
  (gen/one-of [gen/any-equatable
               (gen/elements [0 -1 7 2.5 "4" "-4" "" ##Inf ##-Inf ##NaN 1/3 1e300
                              Long/MIN_VALUE 99999999999999999999N 1e400M])]))

(defspec any-config-gives-usable-limits 300
  (prop/for-all [raw (gen/one-of
                      [gen-value
                       (gen/map (gen/elements [:enabled? :places :overshoot-places :max-load-per-core
                                               :max-swap-pct :aging-ms :helper-wait-ms :read-only-presets])
                                gen-value)
                       (gen/fmap (partial hash-map :places)
                                 (gen/map (gen/elements [:ok :tight :low :crit "ok"]) gen-value))
                       (gen/fmap #(into (sorted-map) %) (gen/map gen/string gen-value))])]
    (m/validate limits/Limits (limits/read-limits raw))))
