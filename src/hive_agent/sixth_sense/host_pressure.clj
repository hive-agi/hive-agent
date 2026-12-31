;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.host-pressure
  "Host pressure: the host's MemAvailable and load per core, read from /proc
   with no subprocess and no JVM, folded into a HYSTERESIS state

     :ok     MemAvailable >= 14G
     :tight  MemAvailable <  14G
     :low    MemAvailable <  10G
     :crit   MemAvailable <   4G

   A state is ENTERED as soon as MemAvailable falls below its bound, and LEFT
   upward only once MemAvailable is back at its bound plus a 2G margin (crit
   recovers to low at 6G, low to tight at 12G, tight to ok at 16G), so a host
   hovering at one bound does not flap. G is GiB (kB / 1048576), as
   ~/.local/bin/hive-heavy reads it.

   Every state CHANGE is ONE :sense/host-pressure sense (event type
   :host-pressure), spoken by agent \"host\", with the new and previous state,
   MemAvailable, swap used % and load per core. The first reading seeds the
   state and is a sense only when the host already is under pressure.

   Pure      `parse-meminfo`, `parse-loadavg`, `reading`, `raw-state`,
             `next-state`, `transition`, `pressure-shout`, `fresh`,
             `spawn-refusal`.
   Ports     IHostProbe: the /proc/meminfo and /proc/loadavg texts and the
             core count. `proc-probe` is the /proc adapter; tests pass a stub.
   Boundary  HostPressureSource, a collect/IShoutSource: `attach!` starts a
             daemon ticker, `tick!` reads, classifies, publishes the latest
             snapshot and pushes a shout per change into the sink.
   Query     `current`: the latest snapshot ({:state :mem-available-gb
             :swap-used-pct :load-per-core :cores :at :since}) or nil, read by
             spawn admission (hive-agent.swarm.spawn-gate) and the heavy-run
             slot fence. `fresh` and `spawn-refusal` are its pure halves.

   Config: config.edn [:services :agent :sixth-sense :host-pressure]
     {:enabled? true :interval-ms 10000
      :tight-gb 14 :low-gb 10 :crit-gb 4 :margin-gb 2}"
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.collect :as collect]
            [taoensso.timbre :as log])
  (:import [java.nio.file Files Paths]
           [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]))

(def event-type :host-pressure)
(def agent-id "host")
(def default-interval-ms 10000)

(def states
  "Best to worst."
  [:ok :tight :low :crit])

(def ^:private rank (zipmap states (range)))

(def default-policy
  "Entry bounds in GiB of MemAvailable, and the recovery margin."
  {:thresholds {:tight 14.0 :low 10.0 :crit 4.0}
   :margin-gb  2.0})

(def spawn-refuse-states
  "States in which spawn admission refuses a new ling."
  #{:crit})

(def default-max-age-ms
  "A snapshot older than this is not evidence of anything: the reader stopped."
  60000)

;; =============================================================================
;; Pure: parsing /proc
;; =============================================================================

(defn- kb-field [text field]
  (when-let [[_ v] (re-find (re-pattern (str "(?m)^" field ":\\s+(\\d+)")) text)]
    (parse-long v)))

(defn parse-meminfo
  "{:mem-total-kb :mem-available-kb :swap-total-kb :swap-free-kb} from the
   text of /proc/meminfo, or nil when it holds no MemAvailable. A missing
   swap line reads as no swap. Pure."
  [text]
  (when (string? text)
    (when-let [avail (kb-field text "MemAvailable")]
      {:mem-total-kb     (kb-field text "MemTotal")
       :mem-available-kb avail
       :swap-total-kb    (or (kb-field text "SwapTotal") 0)
       :swap-free-kb     (or (kb-field text "SwapFree") 0)})))

(defn parse-loadavg
  "{:load1 :load5 :load15} from the text of /proc/loadavg, or nil. Pure."
  [text]
  (when (string? text)
    (let [[a b c] (str/split (str/trim text) #"\s+")
          d       (fn [s] (try (Double/parseDouble s) (catch Exception _ nil)))]
      (when-let [l1 (some-> a d)]
        {:load1 l1 :load5 (some-> b d) :load15 (some-> c d)}))))

(defn- round-to [places x]
  (when (number? x)
    (let [f (Math/pow 10 places)] (/ (Math/round (* (double x) f)) f))))

(defn- kb->gb [kb] (when (number? kb) (/ (double kb) 1048576.0)))

(defn reading
  "One host reading from the /proc texts and the core count, or nil when
   MemAvailable cannot be read. Load is optional (nil when unreadable). Pure.
   -> {:mem-available-gb :mem-total-gb :swap-used-pct :load1 :load-per-core
       :cores}"
  [meminfo-text loadavg-text cores]
  (when-let [{:keys [mem-total-kb mem-available-kb swap-total-kb swap-free-kb]}
             (parse-meminfo meminfo-text)]
    (let [load  (:load1 (parse-loadavg loadavg-text))
          cores (when (and (integer? cores) (pos? cores)) (long cores))]
      {:mem-available-gb (round-to 2 (kb->gb mem-available-kb))
       :mem-total-gb     (round-to 2 (kb->gb mem-total-kb))
       :swap-used-pct    (if (pos? swap-total-kb)
                           (round-to 1 (* 100.0 (/ (double (- swap-total-kb swap-free-kb)) swap-total-kb)))
                           0.0)
       :load1            load
       :load-per-core    (when (and load cores) (round-to 2 (/ load cores)))
       :cores            cores})))

;; =============================================================================
;; Pure: the hysteresis
;; =============================================================================

(defn raw-state
  "The state MemAvailable `gb` falls in with no history. Pure."
  ([gb] (raw-state gb default-policy))
  ([gb {{:keys [tight low crit]} :thresholds}]
   (cond (< gb crit) :crit
         (< gb low)  :low
         (< gb tight) :tight
         :else :ok)))

(defn next-state
  "The state after `prev` (nil = no history) given MemAvailable `gb`. A worse
   state is entered at once; a better one only while `gb` is at least the
   current state's bound plus the margin, one step at a time, so a big
   recovery can climb several states in one reading. Pure."
  ([prev gb] (next-state prev gb default-policy))
  ([prev gb {:keys [thresholds margin-gb] :as policy}]
   (let [raw (raw-state gb policy)]
     (if (or (nil? prev) (>= (rank raw) (rank prev)))
       raw
       (loop [s prev]
         (let [bound (get thresholds s)]
           (if (and bound (>= gb (+ bound margin-gb)))
             (recur (nth states (dec (rank s))))
             s)))))))

(defn transition
  "Fold `reading` taken at `now` into `snapshot` (nil = none yet).
   -> {:snapshot snapshot' :change {:state :prev-state} | nil}. A nil reading
   leaves the snapshot as it was. The first reading is a change only when it
   is not :ok. Pure."
  ([snapshot reading now] (transition snapshot reading now default-policy))
  ([snapshot reading now policy]
   (if-not (number? (:mem-available-gb reading))
     {:snapshot snapshot :change nil}
     (let [prev  (:state snapshot)
           state (next-state prev (:mem-available-gb reading) policy)
           moved? (not= prev state)]
       {:snapshot (assoc reading
                         :state state
                         :at now
                         :since (if moved? now (:since snapshot)))
        :change   (when (and moved? (or prev (not= :ok state)))
                    {:state state :prev-state prev})}))))

(defn- fmt [x] (if (number? x) (str x) "?"))

(defn pressure-text
  "\"host-pressure low (was tight): MemAvailable 8.2G, swap 71.0%, load/core
   4.31\". Pure."
  [{:keys [state mem-available-gb swap-used-pct load-per-core]} prev-state]
  (str "host-pressure " (name state)
       (when prev-state (str " (was " (name prev-state) ")"))
       ": MemAvailable " (fmt mem-available-gb) "G, swap " (fmt swap-used-pct)
       "%, load/core " (fmt load-per-core)))

(defn pressure-shout
  "The shout a state change is perceived through. Pure."
  [snapshot {:keys [state prev-state]}]
  {:agent-id   agent-id
   :event-type event-type
   :shout-id   (str "host-pressure:" (name state) "@" (:at snapshot))
   :timestamp  (:at snapshot)
   :message    (pressure-text snapshot prev-state)
   :data       {:host-pressure
                (into {} (remove (comp nil? val))
                      {:state            state
                       :prev-state       prev-state
                       :mem-available-gb (:mem-available-gb snapshot)
                       :swap-used-pct    (:swap-used-pct snapshot)
                       :load-per-core    (:load-per-core snapshot)
                       :cores            (:cores snapshot)})}})

;; =============================================================================
;; Pure: the query
;; =============================================================================

(defn fresh
  "`snapshot` when it was taken within `max-age-ms` of `now`, else nil: a
   reader that stopped is no evidence the host is still under pressure. Pure."
  ([snapshot now] (fresh snapshot now default-max-age-ms))
  ([snapshot now max-age-ms]
   (when (and (map? snapshot) (number? (:at snapshot))
              (<= (- now (:at snapshot)) max-age-ms))
     snapshot)))

(defn spawn-refusal
  "The refusal message for `verb` (:spawn | :batch-spawn) when the FRESH
   `snapshot` is in a refusing state, else nil. Pure."
  ([verb snapshot] (spawn-refusal verb snapshot spawn-refuse-states))
  ([verb snapshot refuse-states]
   (when (contains? refuse-states (:state snapshot))
     (str "agent " (name verb) " refused, nothing was spawned: host memory is "
          (name (:state snapshot)) " (MemAvailable " (fmt (:mem-available-gb snapshot))
          "G, swap " (fmt (:swap-used-pct snapshot)) "%, load/core "
          (fmt (:load-per-core snapshot))
          "). Free RAM (idle nREPLs, test JVMs) or wait for the host-pressure sense to recover."))))

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol IHostProbe
  (meminfo [this] "The text of /proc/meminfo, or nil.")
  (loadavg [this] "The text of /proc/loadavg, or nil.")
  (cores [this] "The host's core count, or nil."))

(defn read-text
  "The text of `path`, or nil when it cannot be read. Files/readAllBytes,
   not slurp: on JDK 27 a stream read of a /proc file throws IOException
   \"Invalid argument\", which left `proc-probe` reading nothing at all."
  [path]
  (try (String. (Files/readAllBytes (Paths/get (str path) (make-array String 0))) "UTF-8")
       (catch Throwable _unreadable nil)))

(defrecord ProcProbe [meminfo-path loadavg-path]
  IHostProbe
  (meminfo [_] (read-text meminfo-path))
  (loadavg [_] (read-text loadavg-path))
  (cores [_] (.availableProcessors (Runtime/getRuntime))))

(defn proc-probe
  "The /proc adapter. No subprocess: two file reads."
  ([] (proc-probe "/proc/meminfo" "/proc/loadavg"))
  ([meminfo-path loadavg-path] (->ProcProbe meminfo-path loadavg-path)))

(defn probe-reading
  "One `reading` through `probe`, or nil. Never throws."
  [probe]
  (try (reading (meminfo probe) (loadavg probe) (cores probe))
       (catch Throwable t (log/debug t "[sixth-sense] host probe failed") nil)))

;; =============================================================================
;; Config
;; =============================================================================

(defn- positive-num [v]
  (cond (and (number? v) (pos? v)) v
        (string? v) (let [n (parse-double (str/trim v))] (when (and n (pos? n)) n))
        :else nil))

(defn read-config
  "{:enabled? :interval-ms :policy} from the raw config map `m` (nil = none),
   defaults filled. Enabled unless :enabled? is false. Pure."
  [m]
  (let [{{:keys [tight low crit]} :thresholds margin :margin-gb} default-policy
        g (fn [k d] (double (or (positive-num (get m k)) d)))]
    {:enabled?    (not (false? (:enabled? m)))
     :interval-ms (long (or (positive-num (:interval-ms m)) default-interval-ms))
     :policy      {:thresholds {:tight (g :tight-gb tight) :low (g :low-gb low) :crit (g :crit-gb crit)}
                   :margin-gb  (g :margin-gb margin)}}))

(defn- soft [sym] (try (requiring-resolve sym) (catch Throwable _absent nil)))

(defn configured
  "`read-config` of config.edn [:services :agent :sixth-sense :host-pressure]."
  []
  (read-config
   (try (when-let [getter (soft 'hive-mcp.config.core/get-in-config)]
          (let [m (getter [:services :agent :sixth-sense :host-pressure])] (when (map? m) m)))
        (catch Throwable _no-host-config nil))))

;; =============================================================================
;; Process-wide latest snapshot (read by `current`)
;; =============================================================================

(defonce ^:private latest* (atom nil))

(defn current
  "The latest host snapshot when it is fresh, else nil. Reads only.
   -> {:state :mem-available-gb :mem-total-gb :swap-used-pct :load1
       :load-per-core :cores :at :since} | nil"
  ([] (current (System/currentTimeMillis)))
  ([now] (fresh @latest* now)))

(defn reset-latest!
  "Forget the latest snapshot (tests, REPL)."
  []
  (reset! latest* nil))

;; =============================================================================
;; Boundary: the source
;; =============================================================================

(defn tick!
  "One reading: classify it, publish the snapshot to `current` (when the
   source is :publish?), push one shout per state change into the sink.
   An unreadable host changes nothing. Returns the shouts pushed."
  [{:keys [probe clock policy publish? snapshot* sink*]}]
  (if-let [r (probe-reading probe)]
    (let [{:keys [snapshot change]} (transition @snapshot* r (clock) policy)
          shouts (if change [(pressure-shout snapshot change)] [])]
      (reset! snapshot* snapshot)
      (when publish? (reset! latest* snapshot))
      (when change (log/info "[sixth-sense]" (pressure-text snapshot (:prev-state change))))
      (when-let [sink @sink*] (doseq [s shouts] (sink s)))
      shouts)
    []))

(defn- start-ticker! [source interval-ms]
  (let [ex (Executors/newSingleThreadScheduledExecutor
            (reify ThreadFactory
              (newThread [_ r] (doto (Thread. ^Runnable r "sixth-sense-host-pressure") (.setDaemon true)))))]
    (.scheduleWithFixedDelay ex
                             ^Runnable (fn [] (try (tick! source)
                                                   (catch Throwable t
                                                     (log/warn t "[sixth-sense] host pressure tick failed"))))
                             0 (long interval-ms) TimeUnit/MILLISECONDS)
    ex))

(defrecord HostPressureSource [probe clock policy interval-ms publish? snapshot* sink* ticker*]
  collect/IShoutSource
  (attach! [this sink]
    (when-not @sink*
      (reset! sink* sink)
      (when (and interval-ms (pos? interval-ms))
        (reset! ticker* (start-ticker! this interval-ms)))
      (log/info "[sixth-sense] host pressure watch started" {:interval-ms interval-ms}))
    this)
  (detach! [this]
    (when-let [^ScheduledExecutorService ex @ticker*]
      (.shutdownNow ex)
      (reset! ticker* nil))
    (reset! sink* nil)
    this)
  collect/IAttachReport
  (source-id [_] :host-pressure)
  (attached? [_] (some? @sink*)))

(defn host-pressure-source
  "A host pressure watch. Options (all optional): :probe (IHostProbe, default
   /proc), :clock, :policy, :interval-ms (nil or 0 = no ticker; the caller
   drives `tick!`), :publish? (default true: `current` answers this source's
   snapshot; tests pass false to leave the process query alone)."
  ([] (let [c (configured)] (host-pressure-source {:interval-ms (:interval-ms c) :policy (:policy c)})))
  ([opts]
   (->HostPressureSource (or (:probe opts) (proc-probe))
                         (or (:clock opts) #(System/currentTimeMillis))
                         (or (:policy opts) default-policy)
                         (if (contains? opts :interval-ms) (:interval-ms opts) default-interval-ms)
                         (if (contains? opts :publish?) (boolean (:publish? opts)) true)
                         (atom nil) (atom nil) (atom nil))))

(defn configured-sources
  "[the host pressure source] unless config.edn disables it, else []."
  ([] (configured-sources (configured)))
  ([{:keys [enabled? interval-ms policy]}]
   (if enabled? [(host-pressure-source {:interval-ms interval-ms :policy policy})] [])))
