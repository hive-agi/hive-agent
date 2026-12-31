(ns hive-agent.sixth-sense.host-pressure-test
  "Host pressure against a STUB IHostProbe, a stub clock and a recording sink
   in front of a real sensorium. No thread, no /proc: tests drive `tick!`."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.host-pressure :as hp]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.swarm.spawn-gate :as gate]))

(def gib 1048576)

(defn- meminfo [avail-gb & {:keys [swap-total-gb swap-free-gb] :or {swap-total-gb 8 swap-free-gb 2}}]
  (str "MemTotal:       " (* 64 gib) " kB\n"
       "MemFree:          123456 kB\n"
       "MemAvailable:   " (long (* avail-gb gib)) " kB\n"
       "SwapTotal:      " (* swap-total-gb gib) " kB\n"
       "SwapFree:       " (* swap-free-gb gib) " kB\n"))

;; =============================================================================
;; Pure: parsing
;; =============================================================================

(deftest parse-meminfo-reads-the-fields
  (is (= {:mem-total-kb (* 64 gib) :mem-available-kb (* 20 gib)
          :swap-total-kb (* 8 gib) :swap-free-kb (* 2 gib)}
         (hp/parse-meminfo (meminfo 20))))
  (is (nil? (hp/parse-meminfo "MemTotal: 1 kB")) "no MemAvailable, no reading")
  (is (nil? (hp/parse-meminfo nil)))
  (is (= 0 (:swap-total-kb (hp/parse-meminfo "MemAvailable: 5 kB\n"))) "no swap line = no swap"))

(deftest parse-loadavg-reads-the-three-loads
  (is (= {:load1 44.5 :load5 30.25 :load15 12.0}
         (hp/parse-loadavg "44.50 30.25 12.00 3/2100 99999\n")))
  (is (nil? (hp/parse-loadavg "")))
  (is (nil? (hp/parse-loadavg "garbage"))))

(deftest reading-derives-gb-swap-pct-and-load-per-core
  (is (= {:mem-available-gb 8.5 :mem-total-gb 64.0 :swap-used-pct 75.0
          :load1 44.0 :load-per-core 2.0 :cores 22}
         (hp/reading (meminfo 8.5) "44.0 1 1 1/1 1" 22)))
  (testing "load is optional"
    (is (= {:mem-available-gb 8.5 :load1 nil :load-per-core nil :cores nil}
           (select-keys (hp/reading (meminfo 8.5) nil nil)
                        [:mem-available-gb :load1 :load-per-core :cores]))))
  (is (nil? (hp/reading "nope" "1 1 1" 4))))

;; =============================================================================
;; Pure: hysteresis
;; =============================================================================

(deftest raw-state-bounds
  (is (= [:ok :ok :tight :tight :low :low :crit]
         (mapv hp/raw-state [30 14 13.99 10 9.99 4 3.99]))))

(deftest worse-states-are-entered-at-once
  (is (= :tight (hp/next-state :ok 13.5)))
  (is (= :crit (hp/next-state :ok 3.0)) "a fall may skip states")
  (is (= :low (hp/next-state :tight 9.0))))

(deftest better-states-need-the-margin
  (testing "crit recovers to low only at 4+2 = 6G"
    (is (= :crit (hp/next-state :crit 4.5)))
    (is (= :crit (hp/next-state :crit 5.99)))
    (is (= :low (hp/next-state :crit 6.0))))
  (testing "low recovers to tight at 12G, tight to ok at 16G"
    (is (= :low (hp/next-state :low 11.0)))
    (is (= :tight (hp/next-state :low 12.0)))
    (is (= :tight (hp/next-state :tight 15.0)))
    (is (= :ok (hp/next-state :tight 16.0))))
  (testing "a big recovery climbs several states in one reading"
    (is (= :ok (hp/next-state :crit 30.0)))
    (is (= :tight (hp/next-state :crit 12.5))))
  (testing "nil history is the raw state"
    (is (= :tight (hp/next-state nil 13.0)))))

(defspec next-state-never-flaps-within-the-margin 200
  (prop/for-all [gb (gen/double* {:min 0.0 :max 40.0 :NaN? false :infinite? false})
                 dither (gen/double* {:min 0.0 :max 1.99 :NaN? false :infinite? false})]
    ;; entered at gb, a rise of less than the margin never improves the state
    (let [s (hp/next-state nil gb)]
      (= s (hp/next-state s (+ gb dither))))))

(defspec next-state-is-monotone-in-memory 200
  (prop/for-all [prev (gen/elements (conj hp/states nil))
                 a (gen/double* {:min 0.0 :max 40.0 :NaN? false :infinite? false})
                 b (gen/double* {:min 0.0 :max 40.0 :NaN? false :infinite? false})]
    (let [rank (zipmap hp/states (range))
          [lo hi] (sort [a b])]
      ;; more memory never yields a worse state
      (<= (rank (hp/next-state prev hi)) (rank (hp/next-state prev lo))))))

(deftest transition-seeds-then-reports-changes
  (let [r (fn [gb] (hp/reading (meminfo gb) "22.0 1 1 1/1 1" 22))
        t0 (hp/transition nil (r 20) 1)]
    (is (nil? (:change t0)) "an ok first reading is no sense")
    (is (= {:state :ok :at 1 :since 1} (select-keys (:snapshot t0) [:state :at :since])))
    (let [t1 (hp/transition (:snapshot t0) (r 13) 2)
          t2 (hp/transition (:snapshot t1) (r 15) 3)
          t3 (hp/transition (:snapshot t2) (r 16.5) 4)]
      (is (= {:state :tight :prev-state :ok} (:change t1)))
      (is (nil? (:change t2)) "inside the margin: no change")
      (is (= 2 (:since (:snapshot t2))) ":since stays at the entry")
      (is (= 3 (:at (:snapshot t2))))
      (is (= {:state :ok :prev-state :tight} (:change t3)))))
  (is (= {:state :low :prev-state nil}
         (:change (hp/transition nil (hp/reading (meminfo 8) nil 4) 1)))
      "a first reading under pressure is a sense")
  (is (= {:snapshot {:state :ok} :change nil} (hp/transition {:state :ok} nil 9))
      "an unreadable host changes nothing"))

;; =============================================================================
;; The sense
;; =============================================================================

(def low-shout
  (let [{:keys [snapshot change]} (hp/transition {:state :tight :at 1 :since 1}
                                                 (hp/reading (meminfo 8.2) "94.82 1 1 1/1 1" 22) 77)]
    (hp/pressure-shout snapshot change)))

(deftest the-shout-is-perceived-as-a-host-pressure-sense
  (is (contains? (classes/class-set classes/default-registry) :sense/host-pressure))
  (let [sense (core/perceive (classes/registry) nil low-shout)]
    (is (schema/valid-sense? sense))
    (is (= :sense/host-pressure (:sense/class sense)))
    (is (= "host" (:sense/agent sense)))
    (is (= "host-pressure low (was tight): MemAvailable 8.2G, swap 75.0%, load/core 4.31"
           (:sense/text sense)))
    (is (= {:state :low :prev-state :tight :mem-available-gb 8.2 :swap-used-pct 75.0
            :load-per-core 4.31 :cores 22}
           (get-in sense [:sense/detail :host-pressure])))
    (is (= {"state" "low" "prev-state" "tight" "mem-available-gb" 8.2 "swap-used-pct" 75.0
            "load-per-core" 4.31 "cores" 22}
           (get-in (core/sense->wire sense) ["detail" "host-pressure"])))
    (testing "opt-in: a receptor that names no class does not hear it, scoped or not"
      (is (not (core/admits? core/open-receptor sense)))
      (is (not (core/admits? (core/->receptor {:parent "coordinator:x"}) sense)))
      (is (not (core/admits? (core/->receptor {:agents ["ling-a"]}) sense)))
      (is (not (core/admits? (core/->receptor {:projects ["hive-agent"]}) sense))))
    (testing "host-wide: naming the class hears it whatever parent, agents or projects the receptor names"
      (is (core/admits? (core/->receptor {:classes ["host-pressure"] :parent "coordinator:x"}) sense))
      (is (core/admits? (core/->receptor {:classes ["host-pressure"] :agents ["ling-a"]}) sense))
      (is (core/admits? (core/->receptor {:classes ["host-pressure"] :projects ["hive-agent"]}) sense)))
    (testing "only classes filter it"
      (is (not (core/admits? (core/->receptor {:classes ["completed"]}) sense)))
      (is (core/admits? (core/->receptor {:classes ["host-pressure"]}) sense)))
    (testing "other classes keep their parent scope"
      (is (not (core/admits? (core/->receptor {:parent "coordinator:x"})
                             (assoc sense :sense/class :sense/completed)))))))

;; =============================================================================
;; Boundary: the source over a stub probe
;; =============================================================================

(defrecord StubProbe [script*]
  hp/IHostProbe
  (meminfo [_] (let [[m & more] @script*] (reset! script* (or more [m])) m))
  (loadavg [_] "44.0 40.0 30.0 5/2000 1")
  (cores [_] 22))

(defn- rig [gbs]
  (let [recorded (atom [])
        clock    (atom 0)
        s        (state/->sensorium {:clock (constantly 77) :project-fn (constantly nil)})
        src      (hp/host-pressure-source {:probe (->StubProbe (atom (mapv #(some-> % meminfo) gbs)))
                                           :clock #(swap! clock + 1000)
                                           :interval-ms nil
                                           :publish? false})]
    (collect/attach! src (fn [shout] (swap! recorded conj shout) (state/sense! s shout)))
    {:src src :recorded recorded :s s}))

(deftest source-emits-one-sense-per-state-change
  (let [{:keys [src recorded s]} (rig [20 13 13.5 15 nil 9 3 5 6.5 30])]
    (is (= :host-pressure (collect/source-name src)))
    (is (collect/source-attached? src))
    (let [changes (vec (mapcat (fn [_] (mapv #(get-in % [:data :host-pressure :state]) (hp/tick! src)))
                               (range 10)))]
      (is (= [:tight :low :crit :low :ok] changes)
          "20 ok (seed), 13 tight, 13.5/15 stay, unreadable, 9 low, 3 crit, 5 stays, 6.5 low, 30 ok"))
    (is (= 5 (count @recorded)))
    (is (= [] (:senses (state/drain s nil (core/->receptor {:parent "coord"}) nil)))
        "a parent-scoped drain naming no class does not hear the host")
    (let [drained (:senses (state/drain s nil (core/->receptor {:parent "coord" :classes ["host-pressure"]}) nil))]
      (is (= 5 (count drained)) "heard by a parent-scoped drain that names the class")
      (is (every? #(= :sense/host-pressure (:sense/class %)) drained)))
    (collect/detach! src)
    (is (not (collect/source-attached? src)))))

(deftest proc-probe-reads-files-and-live-proc
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "hp" (make-array java.nio.file.attribute.FileAttribute 0)))
        mi  (java.io.File. dir "meminfo")
        la  (java.io.File. dir "loadavg")]
    (spit mi (meminfo 8.5))
    (spit la "44.0 1 1 1/1 1\n")
    (is (= 8.5 (:mem-available-gb (hp/probe-reading (hp/proc-probe (.getPath mi) (.getPath la))))))
    (is (nil? (hp/read-text (.getPath (java.io.File. dir "absent")))) "unreadable is nil, never a throw"))
  (when (.exists (java.io.File. "/proc/meminfo"))
    (testing "the live /proc: a stream read (slurp) throws on JDK 27; read-text does not"
      (is (string? (hp/read-text "/proc/meminfo")))
      (is (number? (:mem-available-gb (hp/probe-reading (hp/proc-probe))))))))

(deftest current-is-the-fresh-published-snapshot
  (hp/reset-latest!)
  (try
    (is (nil? (hp/current 0)) "no reading yet")
    (let [src (hp/host-pressure-source {:probe (->StubProbe (atom [(meminfo 3)]))
                                        :clock (constantly 1000) :interval-ms nil})]
      (hp/tick! src)
      (is (= :crit (:state (hp/current 1000))))
      (is (= :crit (:state (hp/current (+ 1000 hp/default-max-age-ms)))))
      (is (nil? (hp/current (+ 1001 hp/default-max-age-ms))) "a stale reading is no evidence"))
    (finally (hp/reset-latest!))))

;; =============================================================================
;; Spawn admission
;; =============================================================================

(deftest spawn-is-refused-only-while-crit
  (let [snap (fn [st] {:state st :mem-available-gb 3.1 :swap-used-pct 99.0 :load-per-core 18.2 :at 1})]
    (is (re-find #"^agent spawn refused, nothing was spawned: host memory is crit \(MemAvailable 3.1G"
                 (gate/host-pressure-refusal :spawn {} (snap :crit))))
    (is (re-find #"^agent batch-spawn refused"
                 (gate/host-pressure-refusal :batch-spawn {:operations []} (snap :crit))))
    (is (nil? (gate/host-pressure-refusal :spawn {} (snap :low))))
    (is (nil? (gate/host-pressure-refusal :spawn {} nil)) "no reading, no refusal")
    (is (nil? (gate/host-pressure-refusal :batch-spawn {:dry_run true} (snap :crit)))
        "a dry run spawns nothing")))

(deftest the-gate-reads-the-live-query
  (hp/reset-latest!)
  (try
    (hp/tick! (hp/host-pressure-source {:probe (->StubProbe (atom [(meminfo 2)]))
                                        :clock #(System/currentTimeMillis) :interval-ms nil}))
    (is (re-find #"host memory is crit" (str (gate/gate :spawn {"type" "ling" "parent" "coordinator:host-pressure-test"}))))
    (finally (hp/reset-latest!)))
  (is (nil? (gate/gate :spawn {"type" "ling" "parent" "coordinator:host-pressure-test"})) "after reset nothing refuses"))

(deftest config-defaults
  (is (= {:enabled? true :interval-ms 10000 :policy hp/default-policy} (hp/read-config nil)))
  (is (= {:enabled? false :interval-ms 5000
          :policy {:thresholds {:tight 20.0 :low 10.0 :crit 4.0} :margin-gb 1.0}}
         (hp/read-config {:enabled? false :interval-ms 5000 :tight-gb 20 :margin-gb "1"})))
  (is (= [] (hp/configured-sources (hp/read-config {:enabled? false}))))
  (is (= [:host-pressure]
         (mapv collect/source-name
               (hp/configured-sources {:enabled? true :interval-ms 0 :policy hp/default-policy})))))
