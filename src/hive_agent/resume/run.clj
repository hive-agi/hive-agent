;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.resume.run
  "Section runner for `project resume`.

   A section is a spec of hive-agent.resume.sections (contract version 2).
   `run-sections` runs every :read on a bounded executor (daemon threads
   named `thread-prefix`), waits for each with its own timeout (counted from
   the moment its read starts) and for all within a whole-call bound.

   Inside the submitted task, so within the bound: the read is called; a
   result that is not a map, or holds a key outside the section's :provides,
   is refused; each provided key keeps at most its :rows cap (200 at most)
   and the rest is counted (at most 10000); the kept data is walked once,
   boundedly (`plain-data`: lazy seqs forced, only plain data allowed, at
   most 10000 nodes per key, no string over 100000 characters), so nothing
   lazy and no object leaves the task; the kept data is validated
   against the key's :schema. A throw, a timeout or a bad shape puts the
   whole section under :unavailable {:section id :reason s}; no other
   section's keys change.

   In-flight guard: while a previous read of a section still runs (a read
   that ignores the interrupt), a new call does not submit it again and
   lists it as \"previous read still running\". A call so leaves at most one
   thread per registered section behind, whatever the number of calls."
  (:require [clojure.walk]
            [hive-agent.resume.budget :as budget]
            [hive-agent.resume.sections :as sections]
            [malli.core :as m])
  (:import [java.util.concurrent ExecutorService Executors Future ThreadFactory
            TimeUnit TimeoutException ExecutionException CancellationException]
           [java.util.concurrent.atomic AtomicInteger AtomicLong]))

(def default-call-timeout-ms
  "Whole-call bound when opts name none."
  12000)

(def default-section-timeout-ms
  "Bound of a section that declares no :timeout-ms."
  4000)

(def default-threads
  "Executor size."
  4)

(def thread-prefix
  "Name prefix of every executor thread."
  "hive-resume-section-")

(defonce ^:private thread-seq (AtomicLong.))

(defn- executor
  "A fixed pool of N daemon threads named PREFIX<n>."
  ^ExecutorService [n prefix]
  (Executors/newFixedThreadPool
   (int n)
   (reify ThreadFactory
     (newThread [_ r]
       (doto (Thread. ^Runnable r (str prefix (.incrementAndGet ^AtomicLong thread-seq)))
         (.setDaemon true))))))

(defn- system-clock [] (System/currentTimeMillis))

(def max-rest-count
  "The bounded count of the rows a cap left out never walks further."
  10000)

(def ^:private reason-chars 120)

(defn- cut-reason [s]
  (if (> (count s) reason-chars) (str (subs s 0 (dec reason-chars)) "…") s))

(defn- failure-reason
  "The reason of a failed read: the bad-shape reason the task threw, else
   the exception's class and message, cut at 120 characters."
  [^Throwable t]
  (let [t (if (instance? ExecutionException t) (or (.getCause t) t) t)]
    (cut-reason
     (or (::reason (ex-data t))
         (let [msg (ex-message t)
               cls (.getSimpleName (class t))]
           (if msg (str cls ": " msg) cls))))))

;; ---------------------------------------------------------------------------
;; Inside the task: force, cap, count, check
;; ---------------------------------------------------------------------------

(defn- bad-shape [k why]
  (throw (ex-info (str "bad shape: " k) {::reason (str "bad shape: " k (when why (str " (" why ")")))})))

(defn- count-up-to
  "How many items COLL holds, walking at most N of them."
  [coll n]
  (loop [s (seq coll) i 0]
    (if (and s (< i n)) (recur (next s) (inc i)) i)))

(def max-nodes
  "Nodes the walk of `plain-data` visits under one provided key; one more
   refuses the section as too large."
  10000)

(def max-string-chars
  "The longest string a section may provide; a longer one refuses the
   section as too large."
  100000)

(defn- plain-leaf? [x]
  (or (nil? x) (boolean? x) (integer? x) (float? x) (ratio? x) (decimal? x)
      (char? x) (keyword? x) (symbol? x) (uuid? x) (instance? java.util.Date x)))

(defn plain-data
  "X, the data of provided key K, as plain data, walked once and boundedly.
   Lazy seqs are forced as the walk reaches them (into lists). Allowed: nil,
   boolean, number (integer, float, ratio, decimal), string, char, keyword,
   symbol, uuid, inst (as a java.util.Date), and a map, vector, list or set
   of allowed values; a record is taken as a map of its fields. Anything
   else (atom, ref, delay, future, function, any other object) throws the
   reason \"bad shape: K (not plain data)\". A string longer than
   `max-string-chars`, or more than `max-nodes` nodes, throws \"bad shape:
   K (too large)\"; the walk stops there and never visits the node past the
   bound."
  [k x]
  (let [n         (volatile! 0)
        too-large #(bad-shape k "too large")
        not-plain #(bad-shape k "not plain data")
        walk      (fn walk [x]
                    (when (>= @n max-nodes) (too-large))
                    (vswap! n inc)
                    (cond
                      (string? x)     (if (> (.length ^String x) max-string-chars) (too-large) x)
                      (plain-leaf? x) x
                      (inst? x)       (java.util.Date. (long (inst-ms x)))
                      (record? x)     (persistent!
                                       (reduce (fn [m [a b]] (assoc! m (walk a) (walk b))) (transient {}) x))
                      (map? x)        (if (sorted? x)
                                        (reduce (fn [m [a b]] (assoc m (walk a) (walk b))) (empty x) x)
                                        (persistent!
                                         (reduce (fn [m [a b]] (assoc! m (walk a) (walk b))) (transient {}) x)))
                      (vector? x)     (persistent! (reduce (fn [v e] (conj! v (walk e))) (transient []) x))
                      (set? x)        (if (sorted? x)
                                        (reduce (fn [s e] (conj s (walk e))) (empty x) x)
                                        (persistent! (reduce (fn [s e] (conj! s (walk e))) (transient #{}) x)))
                      (seq? x)        (loop [s (seq x) acc (transient [])]
                                        (if s
                                          (let [acc (conj! acc (walk (first s)))]
                                            ;; at the bound, the next item of a lazy
                                            ;; seq is not even realised
                                            (when (>= @n max-nodes) (too-large))
                                            (recur (next s) acc))
                                          (apply list (persistent! acc))))
                      :else           (not-plain)))]
    (walk x)))

(defn- take-rows
  "[kept-vector rest-count] of the sequential V: at most N rows kept, the
   rest counted up to `max-rest-count`."
  [v n]
  (let [kept (vec (take n v))]
    [kept (if (< (count kept) n) 0 (count-up-to (drop n v) max-rest-count))]))

(defn- cap-value
  "[value cut] of provided key data V capped at N rows: a sequential value
   is capped itself; a map has each sequential value capped (one level)."
  [v n]
  (cond
    (sequential? v) (let [[kept cut] (take-rows v n)] [kept cut])
    (map? v)        (reduce-kv (fn [[m cut] k x]
                                 (if (sequential? x)
                                   (let [[kept c] (take-rows x n)] [(assoc m k kept) (+ cut c)])
                                   [(assoc m k x) cut]))
                               [{} 0] v)
    :else           [v 0]))

(defn checked-result
  "The read result RES of section SPEC, checked: {:data {k v} :cut {k n}}.
   Throws ex-info with a bad-shape reason when RES is not a map, holds a
   key outside :provides, or a key's kept data does not fit its :schema.
   Every kept row is realised; nothing lazy is returned."
  [{:keys [provides header?]} res]
  (when-not (map? res) (bad-shape "result" "not a map"))
  (doseq [k (keys res)]
    (when-not (contains? provides k) (bad-shape k "not in :provides"))
    (when (contains? sections/reserved-keys k) (bad-shape k "reserved report key"))
    (when (and (contains? sections/header-keys k) (not header?))
      (bad-shape k "header key without :header? true")))
  (reduce-kv
   (fn [acc k v]
     (let [ks     (budget/key-spec k (get provides k))
           n      (min sections/max-rows (or (get-in ks [:cap :rows]) sections/max-rows))
           [v cut] (cap-value v n)
           v      (try (plain-data k v)
                       (catch InterruptedException e (throw e))
                       (catch Throwable t
                         (throw (ex-info (ex-message t) {::reason (failure-reason t)} t))))
           schema (:schema ks)]
       (when (and schema (not (m/validate schema v)))
         (bad-shape k nil))
       ;; print every kept row here, inside the bound: the caller's thread
       ;; then only joins strings
       (let [{:keys [value prints failed?]} (budget/pre-print k v (get provides k))]
         (cond-> (-> acc
                     (assoc-in [:data k] value)
                     (update :prints merge prints))
           (pos? cut) (assoc-in [:cut k] cut)
           failed?    (update :render-failed conj k)))))
   {:data {} :cut {} :prints {} :render-failed []}
   res))

;; ---------------------------------------------------------------------------
;; In-flight guard
;; ---------------------------------------------------------------------------

(defonce ^:private in-flight
  ;; section id -> {:token obj :state (atom :queued|:running|:done) :future promise}
  (atom {}))

(defn- busy? [entry]
  (when entry
    (case @(:state entry)
      :running true
      :queued  (let [f (deref (:future entry) 0 nil)]
                 (or (nil? f) (not (.isDone ^Future f))))
      false)))

(defn in-flight-ids
  "Ids of the sections whose read still runs (or waits to run)."
  []
  (set (keep (fn [[id e]] (when (busy? e) id)) @in-flight)))

(defn clear-in-flight!
  "Forget every in-flight read. The addon's shutdown calls it."
  []
  (reset! in-flight {})
  nil)

(defn- claim!
  "A fresh in-flight entry for ID, or nil when a previous read of ID still
   runs."
  [id]
  (let [entry {:token (Object.) :state (atom :queued) :future (promise)}
        [old new] (swap-vals! in-flight (fn [m] (if (busy? (get m id)) m (assoc m id entry))))]
    (when (identical? (get new id) entry) entry)))

(defn- release! [id entry]
  (reset! (:state entry) :done)
  (swap! in-flight (fn [m] (if (identical? (get m id) entry) (dissoc m id) m))))

(def ^:private slice-ms
  "Longest single wait; the clock is read again after each, so an injected
   clock bounds the wait as the system clock does."
  50)

(defn- await-one
  "Wait for FUT until the earlier of its section deadline (STARTED, an atom
   holding the clock reading when the read began, plus :timeout-ms) and the
   call deadline, read on CLOCK between waits of at most `slice-ms`. A read
   that never started waits for the call deadline only. Returns {:ok data}
   or {:reason s}."
  [^Future fut {:keys [timeout-ms]} started start call-deadline clock]
  (let [bound (- call-deadline start)]
    (try
      (loop []
        (if (.isDone fut)
          {:ok (.get fut)}
          (let [st              @started
                own             (when st (+ st timeout-ms))
                [until timeout] (cond
                                  (nil? st)
                                  [call-deadline (str "queued, whole-call bound " bound " ms")]
                                  (<= own call-deadline)
                                  [own (str "timeout " timeout-ms " ms")]
                                  :else
                                  [call-deadline (str "timeout: whole-call bound " bound " ms")])
                left            (- until (clock))]
            (if (pos? left)
              (let [res (try {:ok (.get fut (long (min left slice-ms)) TimeUnit/MILLISECONDS)}
                             (catch TimeoutException _ nil))]
                (or res (recur)))
              {:reason timeout}))))
      (catch CancellationException _ {:reason "cancelled"})
      (catch InterruptedException _
        (.interrupt (Thread/currentThread))
        {:reason "interrupted"})
      (catch Throwable t {:reason (failure-reason t)}))))

(defn- task
  "The Callable of SECTION's read: marks ENTRY running, records the start
   on CLOCK in STARTED, reads, checks (see `checked-result`), and releases
   the in-flight entry whatever happens."
  ^Callable [{:keys [id read] :as section} ctx entry started clock]
  (fn []
    (reset! (:state entry) :running)
    (reset! started (clock))
    (try
      (checked-result section (read ctx))
      (finally (release! id entry)))))

(defn run-sections
  "Run every section's :read with CTX. Opts: :call-timeout-ms (default
   12000), :threads (default 4), :clock (fn [] ms, default the system
   clock; inject one to test without sleeping), :thread-prefix (default
   `thread-prefix`), :grace-ms (how long the finally waits for cancelled
   reads to stop, default 0). Returns {:sections {provided-key data} :cut
   {provided-key rows-left-out} :unavailable [{:section id :reason s}]
   :elapsed-ms n}, :unavailable in input order. A section whose previous
   read still runs is not submitted again (see the namespace doc)."
  ([sections ctx] (run-sections sections ctx {}))
  ([sections ctx {:keys [call-timeout-ms threads clock grace-ms]
                  :or   {call-timeout-ms default-call-timeout-ms threads default-threads
                         clock system-clock grace-ms 0}
                  :as   opts}]
   (if (empty? sections)
     {:sections {} :unavailable [] :elapsed-ms 0}
     (let [start    (clock)
           deadline (+ start call-timeout-ms)
           pool     (executor threads (or (:thread-prefix opts) thread-prefix))
           jobs     (mapv (fn [{:keys [id] :as s}]
                            (let [s (update s :timeout-ms #(or % default-section-timeout-ms))]
                              (if-let [entry (claim! id)]
                                (let [started (atom nil)
                                      fut     (.submit pool (task s ctx entry started clock))]
                                  (deliver (:future entry) fut)
                                  {:section s :fut fut :started started})
                                {:section s :busy? true})))
                          sections)
           step     (fn [acc {:keys [section fut started busy?]}]
                      (if busy?
                        (update acc :unavailable conj
                                {:section (:id section) :reason "previous read still running"})
                        (let [res (await-one fut section started start deadline clock)]
                          (if (contains? res :ok)
                            (-> acc
                                (update :sections merge (:data (:ok res)))
                                (update :cut merge (:cut (:ok res)))
                                (update :prints merge (:prints (:ok res)))
                                (update :unavailable into
                                        (map (fn [k] {:section k :reason (str "render failed: " k)}))
                                        (:render-failed (:ok res))))
                            (do (.cancel ^Future fut true)
                                (update acc :unavailable conj
                                        {:section (:id section) :reason (:reason res)}))))))]
       (try
         (let [out (reduce step {:sections {} :cut {} :unavailable []} jobs)]
           (-> out
               (cond-> (empty? (:prints out)) (dissoc :prints))
               (assoc :elapsed-ms (- (clock) start))))
         (finally
           (doseq [{:keys [fut]} jobs :when fut] (.cancel ^Future fut true))
           (.shutdownNow pool)
           (when (pos? grace-ms)
             (.awaitTermination pool (long grace-ms) TimeUnit/MILLISECONDS))))))))
