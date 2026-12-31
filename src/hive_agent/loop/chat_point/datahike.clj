;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.chat-point.datahike
  "Datahike IChatPointStore.

   Messages are stored as EDN strings, verbatim. The transcript store's
   projection caps content and drops `tool_call_id`; this one must not,
   because what it stores is handed back to a provider.

   SPACE. This store once grew to 119G. Three things did it, and each has a
   counter here:

   1. Write amplification. Every append is a transaction, and Datahike's
      copy-on-write indexes rewrite whole leaf nodes per transaction. With
      tool outputs inline in those leaves, a 3KB message cost ~150KB of new
      nodes. Messages over `blob-threshold` chars now live in
      content-addressed gzip files under `<dir>/blobs`; the index holds a
      64-char hash.
   2. No collection. Superseded index nodes stay on disk until
      `gc-storage` runs, and nothing ran it. `maintain!` does, on a
      background schedule `open-store` starts.
   3. No retention. Runs idle past `:retention-days` that no kept run
      descends from are retracted by `maintain!`
      (`cp/prunable-run-ids`). New stores are created without history
      (`:keep-history? false`) so a retraction actually frees its datoms;
      a store made before keeps the history setting it was created with.

   It grew again, to 44G at ~1.2 GB/h (2026-11-25, an earlier design decision): the host collected once a day keeping a day of
   superseded nodes, and messages up to 4KB still sat inline in the index
   leaves. So now:

   - `:blob-threshold` is 1024: a turn's tool output is a blob, not a leaf
     payload every later transaction copies.
   - The host collects hourly with no retention window (`:gc-keep-days` 0,
     `:gc-min-age-ms` 1h), checked every 30 minutes.
   - A size budget. A pass that measures the store (database and blobs)
     over `:size-cap-gb` forces a keep-days-0 GC at once, whatever the GC
     interval says, and warns. Over `:hard-cap-gb` appends degrade: a TOOL
     RESULT over the blob threshold is stored as a stub carrying its length
     and sha256 (`elide`), not its body, until a pass measures the store
     back under the hard cap. Assistant and user messages are persisted
     whole even then — their reasoning fields and tool-call arguments go
     back to the provider on resume or fork, so dropping them would 400 a
     thinking model. Both are logged loudly.

   One append is one transaction: `append-messages!` folds every message of
   a turn and the run's activity stamp into a single transact.

   Datahike is resolved lazily so this ns loads without the dependency."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.connection :as connection]
            [hive-agent.loop.transcript.layout :as layout]
            [taoensso.timbre :as log])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.nio.channels FileChannel FileLock]
           [java.nio.file Files StandardCopyOption CopyOption OpenOption StandardOpenOption]
           [java.util.concurrent.locks ReentrantLock]
           [java.security MessageDigest]
           [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]
           [java.util.zip GZIPInputStream GZIPOutputStream]))

(defn- d
  "The function SYM of datahike.api, nil without datahike. Every use of a
   store's `conn` goes through here: `transact`, `db` and `gc-storage` go on
   working after a failed commit closed the writer (`connection/api`), also for
   a store record made before this namespace was reloaded."
  [sym]
  (connection/api sym))

(defn available? [] (some? (d 'connect)))

(def schema
  [{:db/ident :chat.run/id          :db/valueType :db.type/string :db/cardinality :db.cardinality/one :db/unique :db.unique/identity}
   {:db/ident :chat.run/parent-id   :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :chat.run/parent-seq  :db/valueType :db.type/long   :db/cardinality :db.cardinality/one}
   {:db/ident :chat.run/parent-turn :db/valueType :db.type/long   :db/cardinality :db.cardinality/one}
   {:db/ident :chat.run/task        :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :chat.run/meta        :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :chat.run/created-at  :db/valueType :db.type/long   :db/cardinality :db.cardinality/one}
   {:db/ident :chat.run/updated-at  :db/valueType :db.type/long   :db/cardinality :db.cardinality/one}
   {:db/ident :chat.msg/key         :db/valueType :db.type/string :db/cardinality :db.cardinality/one :db/unique :db.unique/identity}
   {:db/ident :chat.msg/run-id      :db/valueType :db.type/string :db/cardinality :db.cardinality/one :db/index true}
   {:db/ident :chat.msg/seq         :db/valueType :db.type/long   :db/cardinality :db.cardinality/one}
   {:db/ident :chat.msg/turn        :db/valueType :db.type/long   :db/cardinality :db.cardinality/one}
   {:db/ident :chat.msg/edn         :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :chat.msg/blob        :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   ;; sha256 of a body a degraded store did not persist (see `elide`)
   {:db/ident :chat.msg/elided      :db/valueType :db.type/string :db/cardinality :db.cardinality/one}])

(def default-opts
  "Space policy, overridable per `open-store` call.
     :blob-threshold          messages whose EDN exceeds this many chars go to a blob file
     :retention-days          runs idle longer than this are pruned; nil or <= 0 keeps every run
     :maintenance-interval-ms how often the background pass runs. nil (the default)
                              starts no schedule: one is opt-in, so a test or a
                              second open of a directory does not grow threads.
                              `recommended-maintenance-interval-ms` is what the
                              host's resolved store uses
     :maintenance-delay-ms    delay before the first pass
     :gc-enabled?             false skips `gc-storage` in a maintenance pass (the
                              retention prune and blob sweep still run)
     :gc-keep-days            commit snapshots younger than this many days survive
                              a GC. 0 by default: a store made without history
                              reads no older snapshot, so a window would only keep
                              garbage (~10G/day at peak, an earlier bug report)
     :gc-interval-ms          a GC starts at most once per this long, by the stamp
                              file `<dir>/gc.stamp`, so a restart does not collect
                              again. nil (the default) collects on every pass
     :gc-min-age-ms           index nodes younger than this survive a GC. Generous
                              because more than one process may write the store
     :gc-lock-budget-ms       longest a maintenance pass waits on `gc-storage` while
                              it holds the store lock. Every append takes that lock,
                              so an unbounded wait froze every ling of the host for
                              the length of a GC over a large store (14G, ~10 min,
                              2026-11-17). Past the budget the GC finishes unlocked:
                              `:gc-min-age-ms` already keeps every node a concurrent
                              writer can reach
     :gc-fn                   (conn remove-before opts) -> GC result or a deref-able
                              of one. nil uses datahike.api/gc-storage. Listed here
                              so `open-store` keeps it (it keeps only these keys)
     :stats-fn                (dir) -> {:files :gb :db-gb :blob-gb}, the store's
                              on-disk size. nil uses `store-stats`. Listed here so
                              `open-store` keeps it, and so a caller (a test)
                              injects a measurement instead of redefining the var
     :tx-batch                entities one locked prune or stamp transaction
                              retracts. A maintenance pass holds the store lock
                              per batch, never across the pass
     :sweep-batch             blob files one locked sweep step deletes
     :pause-ms                sleep between two locked batches of a pass, so the
                              appends queued on the lock run first
     :transact-fn             (conn tx) -> transact result. nil uses
                              datahike.api/transact. The seam for the
                              transactions of a maintenance pass (tests slow it)
     :blob-min-age-ms         an unreferenced blob younger than this is kept: its
                              message may be between blob write and transact
     :size-cap-gb             a pass that measures the store (database and blobs)
                              above this many GB forces a keep-days-0 GC at once,
                              ignoring `:gc-interval-ms`, and warns. nil disables
     :hard-cap-gb             above this many GB appends degrade: a TOOL RESULT
                              (`:role` tool) over `:blob-threshold` is stored
                              as an `elide` stub, not its body, until a pass
                              measures the store back under it. Assistant and
                              user messages are always persisted whole. nil
                              disables"
  {:blob-threshold          1024
   :retention-days          14
   :maintenance-interval-ms nil
   :maintenance-delay-ms    (* 10 60 1000)
   :gc-enabled?             true
   :gc-keep-days            0
   :gc-interval-ms          nil
   :gc-min-age-ms           (* 60 60 1000)
   :gc-lock-budget-ms       (* 30 1000)
   :gc-fn                   nil
   :stats-fn                nil
   :size-cap-gb             15
   :hard-cap-gb             25
   :blob-min-age-ms         (* 60 60 1000)
   :tx-batch                500
   :sweep-batch             200
   :pause-ms                5
   :transact-fn             nil})

(def recommended-maintenance-interval-ms
  "How often the host's maintainer runs: every 30 minutes, so an hourly GC
   is at most half an hour late and the size caps are read twice an hour.
   A pass whose GC is not due only measures the store and sweeps."
  (* 30 60 1000))

(defn- now-ms [] (System/currentTimeMillis))

;; =============================================================================
;; The store lock: one writer at a time, across threads AND processes
;; =============================================================================
;;
;; More than one JVM may open the same directory (two hive-mcp servers on one
;; host did). Datahike's GC safety and the blob sweep both reason about what
;; is in flight, and only within one process. So every write (blob through
;; commit) and every maintenance pass holds this lock: a JVM-local mutex per
;; canonical directory, then an OS lock on `<dir>/store.lock`. The mutex
;; comes first because a FileLock is held per process: a second thread asking
;; for it in the same JVM gets OverlappingFileLockException, not a wait.

(defonce ^:private dir-mutexes (atom {}))

(defn- dir-mutex ^ReentrantLock [dir]
  (let [k (.getCanonicalPath (io/file dir))]
    (or (get @dir-mutexes k)
        (get (swap! dir-mutexes #(if (get % k) % (assoc % k (ReentrantLock.)))) k))))

(def ^:private ^:dynamic *grouped*
  "The canonical dirs whose store lock is held for this thread by the leader
   of its group (see `call-locked`)."
  #{})

(defn- with-file-lock
  "Run `f` holding the OS lock on `<dir>/store.lock`; the caller holds the
   mutex of `dir`. With `try?`, -> ::busy when another process has it."
  [dir try? f]
  (.mkdirs (io/file dir))
  (with-open [ch (FileChannel/open (.toPath (io/file dir "store.lock"))
                                   (into-array OpenOption [StandardOpenOption/CREATE
                                                           StandardOpenOption/WRITE]))]
    (if-let [fl (if try? (.tryLock ch) (.lock ch))]
      (try (f) (finally (.release ^FileLock fl)))
      ::busy)))

(defn- call-exclusive
  "Run `f` alone, holding the store lock of `dir`. With `try?`, -> ::busy
   instead of waiting when another thread or process holds it. Maintenance and
   `put-run!` come this way; an append goes through `call-locked`. Inside an
   append `f` runs at once: that append's group holds the lock already, and
   its leader would wait for this thread."
  [dir try? f]
  (let [m (dir-mutex dir)]
    (cond
      (contains? *grouped* (.getCanonicalPath (io/file dir)))
      (f)

      (not (if try? (.tryLock m) (do (.lock m) true)))
      ::busy

      :else
      (try (if (> (.getHoldCount m) 1)
             (f) ; re-entered: this thread already holds the file lock
             (with-file-lock dir try? f))
           (finally (.unlock m))))))

;; Appends share one hold of the store lock. One append at a time meant one
;; commit, with its fsync, per turn: with fifty lings the lock was held 99% of
;; the time and a turn waited minutes for it (2026-12-25). Now the first append
;; to arrive leads a group. While it waits for the lock, later appends join; once
;; it holds the lock it closes the group, every member writes and transacts on
;; its own thread, and datahike's writer commits the transactions that wait
;; together. The lock is released when the last member is done, so a sweep, a GC
;; or another process still sees all of an append or none of it.

(defonce ^:private open-groups (atom {})) ; canonical dir -> the group that takes members

(defn- join-group!
  "Join the open group of the directory K, or open one and lead it.
   -> [:leader|:member group]."
  [k]
  (locking open-groups
    (if-let [g (get @open-groups k)]
      (do (swap! (:left g) inc) [:member g])
      (let [g {:start (promise) :left (atom 1) :done (promise)}]
        (swap! open-groups assoc k g)
        [:leader g]))))

(defn- close-group!
  "Group G of the directory K takes no more members."
  [k g]
  (locking open-groups
    (swap! open-groups #(if (identical? g (get % k)) (dissoc % k) %))))

(defn- leave-group! [g]
  (when (zero? (long (swap! (:left g) dec))) (deliver (:done g) true)))

(defn- await-group!
  "Wait until every member of G has left. An interrupt does not end the wait,
   it is set again afterwards: the lock must outlive every member's write."
  [g]
  (loop [interrupted? false]
    (if (try @(:done g) true (catch InterruptedException _ false))
      (when interrupted? (.interrupt (Thread/currentThread)))
      (recur true))))

(defn- lead-group!
  "Take the store lock of DIR for the group G and run F with its members. When
   the lock cannot be taken the members are told to try again without us."
  [dir k g f]
  (try
    (call-exclusive dir false
                    (fn []
                      (close-group! k g)
                      (deliver (:start g) :go)
                      (try (binding [*grouped* (conj *grouped* k)] (f))
                           (finally (leave-group! g) (await-group! g)))))
    (finally (close-group! k g)
             (deliver (:start g) :retry))))

(defn- follow-group!
  "Run F as a member of G once its leader holds the lock of the directory K,
   -> the value of F, or ::retry when the leader could not take the lock."
  [k g f]
  (try (if (= :go @(:start g))
         (binding [*grouped* (conj *grouped* k)] (f))
         ::retry)
       (finally (leave-group! g))))

(defn- call-locked
  "Run `f`, the write of one append, under the store lock of `dir`, together
   with the appends that wait at the same time (see above). An `f` that throws
   fails its own caller only. With `try?`, or when this thread holds the lock
   already, the same as `call-exclusive`."
  [dir try? f]
  (let [k (.getCanonicalPath (io/file dir))]
    (cond
      (contains? *grouped* k)
      (f)

      (or try? (.isHeldByCurrentThread (dir-mutex dir)))
      (call-exclusive dir try? f)

      :else
      (let [[role g] (join-group! k)
            r        (if (= :leader role)
                       (lead-group! dir k g f)
                       (follow-group! k g f))]
        (if (= ::retry r) (recur dir try? f) r)))))

;; =============================================================================
;; Blobs: content-addressed gzip files beside the database
;; =============================================================================

(defn- sha256-hex [^String s]
  (let [md (MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" (bit-and % 0xff))
                    (.digest md (.getBytes s StandardCharsets/UTF_8))))))

(defn- blobs-dir ^File [dir] (io/file dir "blobs"))

(defn- blob-file ^File [dir ^String hash]
  (io/file (blobs-dir dir) (subs hash 0 2) (str hash ".edn.gz")))

(defn- write-blob!
  "Store `s` under its hash, once. Written to a temp file and moved, so a
   reader never sees half a blob. -> the hash."
  [dir ^String s]
  (let [hash (sha256-hex s)
        f    (blob-file dir hash)]
    ;; Reusing a blob refreshes its age, so a sweep racing this append
    ;; (its live set read before our transaction) cannot take it.
    (when (.exists f) (.setLastModified f (now-ms)))
    (when-not (.exists f)
      (.mkdirs (.getParentFile f))
      (let [tmp (File/createTempFile "blob" ".tmp" (.getParentFile f))]
        (with-open [out (GZIPOutputStream. (io/output-stream tmp))]
          (.write out (.getBytes s StandardCharsets/UTF_8)))
        (Files/move (.toPath tmp) (.toPath f)
                    (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                            StandardCopyOption/REPLACE_EXISTING]))))
    hash))

(defn- read-blob [dir hash]
  (with-open [in (GZIPInputStream. (io/input-stream (blob-file dir hash)))]
    (slurp in :encoding "UTF-8")))

(defn- history? [db] (boolean (get-in db [:config :keep-history?])))

(defn- blob-files [dir]
  (->> (file-seq (blobs-dir dir))
       (filter #(.isFile ^File %))))

;; =============================================================================
;; Reads
;; =============================================================================

(defn- run->tx [{:run/keys [id parent task meta]} now]
  (cond-> {:chat.run/id id :chat.run/created-at now :chat.run/updated-at now}
    parent (assoc :chat.run/parent-id (:run-id parent)
                  :chat.run/parent-seq (long (:seq parent))
                  :chat.run/parent-turn (long (or (:turn parent) 0)))
    task   (assoc :chat.run/task (str task))
    meta   (assoc :chat.run/meta (pr-str meta))))

(defn- tx->run [{:chat.run/keys [id parent-id parent-seq parent-turn task meta]}]
  (cond-> {:run/id id}
    parent-id (assoc :run/parent {:run-id parent-id :seq parent-seq :turn parent-turn})
    task      (assoc :run/task task)
    meta      (assoc :run/meta (edn/read-string meta))))

(def ^:private run-pull
  [:chat.run/id :chat.run/parent-id :chat.run/parent-seq :chat.run/parent-turn
   :chat.run/task :chat.run/meta])

(defn- run-eid [db run-id]
  ((d 'q) '[:find ?e . :in $ ?id :where [?e :chat.run/id ?id]] db run-id))

(defn- db-run
  "The Run with `run-id`, nil when absent. Queried rather than pulled by
   lookup ref, because datahike's pull throws on a ref that resolves to
   nothing."
  [db run-id]
  (when-let [e (run-eid db run-id)]
    (tx->run ((d 'pull) db run-pull e))))

(defn- db-messages [db dir run-id]
  (->> ((d 'q) '[:find ?s ?t ?e
                 :in $ ?r
                 :where [?e :chat.msg/run-id ?r]
                 [?e :chat.msg/seq ?s]
                 [?e :chat.msg/turn ?t]]
               db run-id)
       (sort-by first)
       (mapv (fn [[s t e]]
               (let [{:chat.msg/keys [edn blob]} ((d 'pull) db [:chat.msg/edn :chat.msg/blob] e)]
                 {:seq s :turn t
                  :message (edn/read-string (or edn (read-blob dir blob)))})))))

(defn- db-runs [db]
  (->> ((d 'q) '[:find [?id ...] :where [_ :chat.run/id ?id]] db)
       (mapv #(db-run db %))))

;; =============================================================================
;; Maintenance: retention, GC, blob sweep
;; =============================================================================

(defn- last-active
  "run id -> last activity (epoch ms), for runs that carry a stamp."
  [db]
  (into {}
        ((d 'q) '[:find ?id ?t
                  :where [?e :chat.run/id ?id]
                  [?e :chat.run/updated-at ?t]]
                db)))

(defn- transact-with
  "Transact TX on CONN through TX-FN, `datahike.api/transact` when nil. The
   `:transact-fn` opt is this seam for the transactions a maintenance pass
   makes, so a test can slow them down or act between them."
  [tx-fn conn tx]
  ((or tx-fn (d 'transact)) conn tx))

(defn- lineage
  "Every run as {:run/id :run/parent {:run-id}}, from two index queries and
   no pulls: the shape `cp/prunable-run-ids` reads, cheap enough to take
   again under the lock for every prune batch."
  [db]
  (let [ids     ((d 'q) '[:find [?id ...] :where [_ :chat.run/id ?id]] db)
        parents (into {} ((d 'q) '[:find ?id ?p
                                   :where [?e :chat.run/id ?id]
                                   [?e :chat.run/parent-id ?p]]
                                 db))]
    (mapv (fn [id] (cond-> {:run/id id}
                     (parents id) (assoc :run/parent {:run-id (parents id)})))
          ids)))

(defn- prunable-now
  "The ids of the runs of DB a retention pass with CUTOFF-MS may delete."
  [db cutoff-ms]
  (cp/prunable-run-ids (lineage db) (last-active db) cutoff-ms))

(declare pause!)

(defn- stamp-batch!
  "Stamp the runs of BATCH that are still unstamped, read under the lock (a
   run an append stamped since is left alone: its stamp is newer than NOW).
   -> how many."
  [conn now batch {:keys [transact-fn]}]
  (let [stamped (last-active ((d 'db) conn))
        ids     (vec (remove stamped batch))]
    (when (seq ids)
      (transact-with transact-fn conn
                     (mapv (fn [id] {:chat.run/id id :chat.run/updated-at now}) ids)))
    (count ids)))

(defn- stamp-unstamped!
  "Give runs written before stamps existed a stamp of `now`, so they age
   out from today instead of being pruned the moment retention arrives.
   The unstamped runs are read once, with no lock; the store lock is taken
   once per batch (`:tx-batch` runs), never for the pass. With `:try?` the
   first acquisition does not wait: -> ::busy when the lock is held.
   Otherwise -> how many runs were stamped."
  [dir conn now {:keys [try? tx-batch] :as cfg}]
  (let [stamped (last-active ((d 'db) conn))
        ids     (vec (remove stamped ((d 'q) '[:find [?id ...] :where [_ :chat.run/id ?id]]
                                             ((d 'db) conn))))]
    (loop [batches (partition-all (long tx-batch) ids), total 0, try? try?]
      (if-let [[batch & more] (seq batches)]
        (let [n (call-exclusive dir try? #(stamp-batch! conn now batch cfg))]
          (if (= ::busy n)
            ::busy
            (do (pause! cfg) (recur more (+ total n) false))))
        total))))

(defn- pause!
  "Between two locked batches of a maintenance pass: let the writers queued
   on the store lock (and other processes, whose OS lock is not fair) in."
  [{:keys [pause-ms]}]
  (when (and pause-ms (pos? (long pause-ms)))
    (Thread/sleep (long pause-ms))))

(defn- parent-depths
  "run id -> distance to its root, over LINEAGE (`lineage`). Pure; a cycle
   in bad data is cut at a fixed depth."
  [lineage]
  (let [parents (into {} (keep (fn [r] (when-let [p (get-in r [:run/parent :run-id])]
                                         [(:run/id r) p])))
                      lineage)]
    (into {} (map (fn [{id :run/id}]
                    [id (loop [x id, n 0]
                          (let [p (parents x)]
                            (if (and p (< n 10000)) (recur p (inc n)) n)))]))
          lineage)))

(defn- children-first
  "IDS ordered so no run comes before a descendant of it. Pure.
   A run is deleted only after every prunable descendant is, so a resume that
   lands between two batches on a run still there finds its whole lineage."
  [lineage ids]
  (let [depth (parent-depths lineage)]
    (vec (sort-by (fn [id] [(- (long (get depth id 0))) id]) ids))))

(defn- tombstone-runs!
  "Under the store lock: of the candidate runs CHUNK, retract those a pass
   with CUTOFF-MS still finds prunable in the database as it is NOW. A run an
   append touched or a branch was cut from since the candidates were read is
   kept. The run entity goes first: a run that is gone can no longer be
   resumed or branched, so its messages are dead whatever happens next.
   -> the ids retracted."
  [dir conn chunk {:keys [transact-fn cutoff-ms]}]
  (call-exclusive
   dir false
   (fn []
     (let [db  ((d 'db) conn)
           ok  (prunable-now db cutoff-ms)
           ids (filterv ok chunk)
           eds (vec (keep #(run-eid db %) ids))]
       (when (seq eds)
         (transact-with transact-fn conn (mapv (fn [e] [:db/retractEntity e]) eds)))
       ids))))

(defn- retract-messages!
  "Retract the messages of the retracted runs IDS, the store lock taken once
   per batch of `:tx-batch` entities. -> messages retracted."
  [dir conn ids {:keys [tx-batch transact-fn] :as cfg}]
  (let [msgs ((d 'q) '[:find [?e ...] :in $ [?r ...] :where [?e :chat.msg/run-id ?r]]
                     ((d 'db) conn) (vec ids))]
    (doseq [batch (partition-all (long tx-batch) msgs)]
      (call-exclusive dir false
                      #(transact-with transact-fn conn (mapv (fn [e] [:db/retractEntity e]) batch)))
      (pause! cfg))
    (count msgs)))

(defn- retract-runs!
  "Retract the runs IDS and all their messages, children before parents, the
   store lock held only for one batch of `:tx-batch` entities at a time.
   Nothing a concurrent writer can reach is deleted: every batch re-reads
   under the lock which of its runs a retention pass with CUTOFF-MS may
   still delete (`prunable-now`). -> {:runs n :messages n}."
  [dir conn ids {:keys [tx-batch] :as cfg}]
  (let [order (children-first (lineage ((d 'db) conn)) ids)]
    (reduce (fn [acc chunk]
              (let [gone (tombstone-runs! dir conn chunk cfg)
                    msgs (if (seq gone) (retract-messages! dir conn gone cfg) 0)]
                (pause! cfg)
                (-> acc (update :runs + (count gone)) (update :messages + msgs))))
            {:runs 0 :messages 0}
            (partition-all (long tx-batch) order))))

(defn- sweep-blobs!
  "Delete blob files no message references, older than `min-age-ms`.

   The candidates are chosen WITHOUT the store lock (the walk over the blob
   tree and the live-set query are slow on a big store). Each batch of
   `:sweep-batch` candidates is then deleted under the lock, re-checking the
   file's age first. An append holds the lock from its blob write (which
   refreshes the file's age) through its commit, so under the lock no append
   is half done; and an append that committed after the live set was read
   refreshed its blob to a time after this pass began, which is younger than
   the cutoff. So a blob an in-flight or later write can reference is never
   deleted. -> files deleted."
  [dir conn {:keys [sweep-batch now blob-min-age-ms] :as cfg}]
  (let [cutoff (- now blob-min-age-ms)
        db     ((d 'db) conn)
        ;; A store with history still reads retracted messages through
        ;; as-of, so their blobs stay live there.
        db     (if (history? db) ((d 'history) db) db)
        live   (set ((d 'q) '[:find [?h ...] :where [_ :chat.msg/blob ?h]] db))
        dead   (filterv (fn [^File f]
                          (let [n (.getName f)]
                            (and (< (.lastModified f) cutoff)
                                 (or (.endsWith n ".tmp")
                                     (not (live (subs n 0 (max 0 (- (count n) 7)))))))))
                        (blob-files dir))]
    (reduce (fn [deleted batch]
              (let [n (call-exclusive dir false
                                      (fn [] (count (filter (fn [^File f]
                                                              (and (< (.lastModified f) cutoff)
                                                                   (.delete f)))
                                                            batch))))]
                (pause! cfg)
                (+ deleted n)))
            0
            (partition-all (long sweep-batch) dead))))

(defonce ^:private gc-in-flight (atom {}))

(defn- tree-stats [^File root]
  (if (.isDirectory root)
    (let [fs (filter #(.isFile ^File %) (file-seq root))]
      {:files (count fs)
       :bytes (reduce + 0 (map #(.length ^File %) fs))})
    {:files 0 :bytes 0}))

(defn store-stats
  "What the store at DIR holds on disk: {:files :gb} over its datahike
   directory and its blobs together, plus :db-gb and :blob-gb. nil when DIR
   has neither (an explicit `:db-cfg` elsewhere, or a memory store). One
   directory walk; the size caps are read from it."
  [dir]
  (let [db   (io/file dir "datahike")
        blob (blobs-dir dir)]
    (when (or (.isDirectory db) (.isDirectory blob))
      (let [a (tree-stats db)
            b (tree-stats blob)]
        {:files   (+ (:files a) (:files b))
         :gb      (/ (double (+ (:bytes a) (:bytes b))) 1e9)
         :db-gb   (/ (double (:bytes a)) 1e9)
         :blob-gb (/ (double (:bytes b)) 1e9)}))))

(defn- measure
  "The size of the store at DIR as STATS-FN reports it, `store-stats` when
   STATS-FN is nil. The store's `:stats-fn` opt is this seam: production
   leaves it nil, a test injects a measurement instead of redefining a var."
  [stats-fn dir]
  ((or stats-fn store-stats) dir))

;; =============================================================================
;; Size caps: a forced GC over the soft cap, degraded appends over the hard one
;; =============================================================================

(defonce ^:private degraded-dirs (atom #{}))

(defn- canonical [dir] (.getCanonicalPath (io/file dir)))

(defn degraded?
  "True while the store at DIR was last measured above its `:hard-cap-gb`:
   appends then stub the body of each TOOL RESULT over the blob threshold
   (`elide`), keeping every other message whole. Read on every append, so
   it costs no I/O; only a maintenance pass (or the GC it starts) measures
   and sets it."
  [dir]
  (contains? @degraded-dirs (canonical dir)))

(defn- apply-size!
  "Enter or leave degraded mode for the store at DIR from its measured STATS
   against HARD-CAP-GB, logging each change loudly. Touches no disk.
   -> degraded?"
  [dir stats hard-cap-gb]
  (let [k    (canonical dir)
        gb   (:gb stats)
        over (boolean (and hard-cap-gb gb (> (double gb) (double hard-cap-gb))))
        was  (contains? @degraded-dirs k)]
    (when (and gb (not= over was))
      (if over
        (do (swap! degraded-dirs conj k)
            (log/error "[hive-agent] chat-point store" k "is" (format "%.2fG," gb)
                       "over its hard cap of" (str hard-cap-gb "G:")
                       "DEGRADED, tool results over the blob threshold are stored as"
                       "stubs (hash and length), not bodies, until it shrinks"))
        (do (swap! degraded-dirs disj k)
            (log/warn "[hive-agent] chat-point store" k "is back under its hard cap"
                      (str "(" (format "%.2fG" gb) " <= " hard-cap-gb "G):")
                      "full message bodies are persisted again"))))
    (if gb over was)))

(defn size-state-file
  "The file holding the last size measured for the store at DIR, so a JVM
   restart starts from the last known state instead of from healthy."
  ^File [dir]
  (io/file dir "size.state"))

(defn read-size-state
  "The last persisted measurement of the store at DIR, {:gb :db-gb :blob-gb
   :at-ms}, nil when there is none or it cannot be read."
  [dir]
  (try (let [f (size-state-file dir)]
         (when (.isFile f)
           (let [m (edn/read-string (slurp f))]
             (when (and (map? m) (number? (:gb m))) m))))
       (catch Throwable _ nil)))

(defn- persist-size!
  "Write STATS (with a timestamp) as the store's last known size. Temp file
   and move, so a reader never sees half of it; fail-soft, a store that
   cannot record its size still works."
  [dir stats]
  (try
    (let [f   (size-state-file dir)
          tmp (File/createTempFile "size" ".tmp" (.getParentFile (.getAbsoluteFile f)))]
      (spit tmp (pr-str (assoc (select-keys stats [:gb :db-gb :blob-gb :files]) :at-ms (now-ms))))
      (Files/move (.toPath tmp) (.toPath f)
                  (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                          StandardCopyOption/REPLACE_EXISTING])))
    (catch Throwable t
      (log/warn "[hive-agent] chat-point store" (canonical dir)
                "could not persist its size:" (ex-message t)))))

(defonce ^:private noted-at (atom {}))

(defn- note-size!
  "Record the size STATS of the store at DIR against HARD-CAP-GB: enter or
   leave degraded mode, logging each change loudly, and persist the
   measurement (`size-state-file`). -> degraded?

   `at` is when the measurement STARTED (default now, for one just taken). A
   measurement that started before the newest one already recorded is
   dropped: the walk at open is slow and must not overwrite what a
   maintenance pass measured meanwhile."
  ([dir stats hard-cap-gb] (note-size! dir stats hard-cap-gb (now-ms)))
  ([dir stats hard-cap-gb at]
   (locking noted-at
     (let [k (canonical dir)]
       (if (and (:gb stats) (< (long at) (long (get @noted-at k 0))))
         (degraded? dir)
         (let [r (apply-size! dir stats hard-cap-gb)]
           (when (:gb stats)
             (swap! noted-at assoc k (long at))
             (persist-size! dir stats))
           r))))))

(defonce ^:private open-measures (atom {}))

(defn- seed-from-state!
  "At open: start from the last persisted size, judged against the CURRENT
   hard cap. A few bytes of file I/O, never a directory walk. -> the state
   or nil."
  [dir hard-cap-gb]
  (when-let [st (read-size-state dir)]
    (apply-size! dir st hard-cap-gb)
    st))

(defn- start-open-measure!
  "Measure the store at DIR once, off the opening thread, and record it
   (`note-size!`, stamped with the time the walk started). The walk of a
   store of tens of GB is slow, so open never waits for it. Single flight per
   directory. -> a promise of the measurement (nil when there is none),
   delivered when the thread ends."
  [dir {:keys [stats-fn hard-cap-gb]}]
  (let [k       (canonical dir)
        p       (promise)
        started (now-ms)]
    (or (let [cur (get @open-measures k)] (when (and cur (not (realized? cur))) cur))
        (do (swap! open-measures assoc k p)
            (doto (Thread.
                   ^Runnable
                   (fn []
                     (deliver p (try (let [s (measure stats-fn dir)]
                                       (when s (note-size! dir s hard-cap-gb (dec started)))
                                       s)
                                     (catch Throwable t
                                       (log/warn "[hive-agent] chat-point open-time size measure failed:"
                                                 (ex-message t))
                                       nil))))
                   "chat-point-open-measure")
              (.setDaemon true)
              (.start))
            p))))

(defn- tool-result? [message]
  (= "tool" (some-> (or (get message :role) (get message "role")) name)))

(defn elide
  "The message persisted for MESSAGE, whose EDN is S, while its store is
   degraded.

   ONLY a tool RESULT (`:role` \"tool\") is stubbed: its `:content` becomes a
   line naming the body's length and sha256, and every other key is kept.
   A tool result is large, re-derivable by re-running the tool, and no
   provider ever sends one back.

   Every other message — assistant and user alike — is returned WHOLE, every
   key, unread. An assistant message's `:reasoning` / `:reasoning_details`
   (Anthropic's signed thinking) and `:reasoning_content` (Kimi, Moonshot,
   OpenRouter) are sent back to the provider on the next turn
   (llm/reasoning.clj `outbound-message`), and its `:tool_calls` carry the
   arguments the model chose. Dropping or rewriting any of them makes a run
   resumed or forked from the degraded window fail at the provider: a 400 on
   thinking models, or a tool call whose arguments no longer match its
   result. So the assistant turn must round-trip; only the tool result body
   is safe to lose. Pure."
  [message ^String s]
  (if (tool-result? message)
    ;; dissoc BOTH spellings first: a tool result with string keys would
    ;; otherwise keep its full body under "content" beside the stub.
    (-> message
        (dissoc :content "content")
        (assoc :content
               (str "[chat-point: tool result not persisted, store over its hard cap; "
                    (count s) " chars, sha256 " (sha256-hex s) "]")))
    message))

(defn gc-stamp-file
  "The file recording when the store at DIR last started a GC."
  ^File [dir]
  (io/file dir "gc.stamp"))

(defn- read-gc-stamp [dir]
  (try (let [f (gc-stamp-file dir)]
         (when (.exists f) (parse-long (.trim ^String (slurp f)))))
       (catch Throwable _ nil)))

(defn- log-gc! [r]
  (binding [*out* *err*] (println "[hive-agent] chat-point storage GC:" (pr-str r))))

(defn- run-gc!
  "Start one `gc-storage` pass for DIR, or report the one still running, and
   wait for it at most `:gc-lock-budget-ms`. -> {:status :done|:background|
   :still-running|:disabled|:not-due|:error :removed n}. Single flight per
   directory: a pass that outlived its budget keeps running unlocked, and the
   next maintenance pass does not start a second one beside it.

   Bounded and fail-soft: `:gc-enabled? false` skips it; with
   `:gc-interval-ms` a pass starts at most once per that long, by the stamp
   file `gc-stamp-file` (so a restart does not re-collect); snapshots younger
   than `:gc-keep-days` survive; a GC that throws is logged and reported as
   :error, never thrown. Every pass that runs is logged with the store's
   file count and GB before and after (after: once it finishes, also when it
   finishes in the background).

   `force?` (the store is over `:size-cap-gb`) starts a pass even when the
   interval says it is not due, and with no retention window: keep-days 0.
   `before` is the size the caller already measured. When the pass ends its
   measured size re-decides degraded mode against `:hard-cap-gb`."
  [dir gc-fn conn now {:keys [gc-enabled? gc-keep-days gc-interval-ms gc-min-age-ms gc-lock-budget-ms
                              hard-cap-gb stats-fn force? before]}]
  (let [running (get @gc-in-flight dir)
        last    (when gc-interval-ms (read-gc-stamp dir))]
    (cond
      (false? gc-enabled?)
      {:status :disabled :removed 0}

      (and running (not (realized? running)))
      {:status :still-running :removed 0}

      (and (not force?) last (< (- (long now) (long last)) (long gc-interval-ms)))
      {:status :not-due :removed 0}

      :else
      (try
        (when gc-interval-ms (spit (gc-stamp-file dir) (str now)))
        (let [before (or before (measure stats-fn dir))
              keep   (if force? 0 (long (or gc-keep-days 0)))
              cutoff (java.util.Date. (- (long now) (* keep 24 60 60 1000)))
              base   (cond-> {:dir dir :remove-before cutoff :min-age-ms gc-min-age-ms :before before}
                       force? (assoc :forced :size-cap))
              p      (gc-fn conn cutoff {:min-age-ms gc-min-age-ms})
              ;; datahike's promise is a bare IDeref with no timed deref, so a
              ;; future carries the wait the budget can cut short. It logs the
              ;; outcome itself, so a pass that outlives the budget still does.
              fut    (future
                       (try
                         (let [v     (if (instance? clojure.lang.IDeref p) @p p)
                               after (measure stats-fn dir)]
                           (log-gc! (assoc base :status :done
                                           :removed (if (coll? v) (count v) 0)
                                           :after after
                                           :ms (- (now-ms) (long now))))
                           (when after (note-size! dir after hard-cap-gb))
                           v)
                         (catch Throwable t
                           (log-gc! (assoc base :status :error :error (ex-message t)))
                           ::failed)))
              _      (swap! gc-in-flight assoc dir fut)
              v      (deref fut (long gc-lock-budget-ms) ::timeout)]
          (cond
            (= ::timeout v) {:status :background :removed 0}
            (= ::failed v)  {:status :error :removed 0}
            :else           {:status :done :removed (if (coll? v) (count v) 0)}))
        (catch Throwable t
          (log-gc! {:dir dir :status :error :error (ex-message t)})
          {:status :error :removed 0})))))

(defn- prune-pass!
  "The retention prune of one pass: the candidates are read from a snapshot
   with no lock, `retract-runs!` re-verifies each batch under the lock.
   -> {:runs n :messages n}."
  [dir conn {:keys [retention-days now] :as cfg}]
  (if (and retention-days (pos? (long retention-days)))
    (let [cutoff (- (long now) (* (long retention-days) 24 60 60 1000))
          ids    (prunable-now ((d 'db) conn) cutoff)]
      (if (seq ids)
        (retract-runs! dir conn ids (assoc cfg :cutoff-ms cutoff))
        {:runs 0 :messages 0}))
    {:runs 0 :messages 0}))

(defn- gc-pass!
  "The storage GC of one pass, started and awaited at most `:gc-lock-budget-ms`
   under the store lock (the only part of a pass that waits on it for that
   long: `run-gc!`). -> {:gc gc-result :forced? bool}."
  [dir conn size {:keys [size-cap-gb gc-fn now] :as cfg}]
  (let [over? (boolean (and size-cap-gb size (> (double (:gb size)) (double size-cap-gb))))]
    (when over?
      (log/warn "[hive-agent] chat-point store" (canonical dir) "is"
                (format "%.2fG," (double (:gb size))) "over its size cap of"
                (str size-cap-gb "G:") "forcing a keep-days-0 storage GC now"))
    {:forced? over?
     :gc      (call-exclusive dir false
                              #(run-gc! (canonical dir) (or gc-fn (d 'gc-storage)) conn now
                                        (assoc cfg :force? over? :before size)))}))

(defn- maintain-pass!
  "One maintenance pass over the store, with NO lock held across it: the
   stamp, each prune batch, the GC wait and each blob-sweep batch take the
   store lock for themselves. -> the result map of `maintain!`, or ::busy
   when `:try-lock?` and the first lock was held."
  [{:keys [conn dir]} {:keys [now] :as cfg} size]
  (let [cfg     (assoc cfg :try? false)
        ;; A scheduled pass (`:try-lock?`) skips when the lock is held at its
        ;; start, whatever work it then finds: the probe takes and drops it.
        busy?   (and (:try-lock? cfg) (= ::busy (call-exclusive dir true (fn [] :free))))
        stamped (if busy? ::busy (stamp-unstamped! dir conn now cfg))]
    (if (= ::busy stamped)
      ::busy
      (let [pruned (prune-pass! dir conn cfg)
            {:keys [gc forced?]} (gc-pass! dir conn size cfg)]
        {:stamped         stamped
         :pruned-runs     (:runs pruned)
         :pruned-messages (:messages pruned)
         :gc-removed      (:removed gc)
         :gc-status       (:status gc)
         :gc-forced?      forced?
         :size-gb         (:gb size)
         :degraded?       (degraded? dir)
         :blobs-removed   (sweep-blobs! dir conn cfg)}))))

(defn maintain!
  "One space pass over the store: stamp legacy runs, prune runs idle past
   `:retention-days`, collect superseded index nodes, sweep orphan blobs.

   The pass holds NO lock across itself. Every append takes the store lock,
   and a pass over a big store once held it for minutes while a datahike
   transact sat in fsync (2026-12-14: 14 lings parked in `append-messages!`).
   Now each unit takes the lock for itself and is bounded: a stamp batch, a
   prune batch of `:tx-batch` entities, the GC wait (`:gc-lock-budget-ms`),
   a blob-sweep batch of `:sweep-batch` files, with `:pause-ms` between them
   so the queued writers get in. The invariant is kept by re-checking under
   the lock: a prune batch deletes only runs a retention pass still finds
   prunable in the database as it then is, and a blob is deleted only while
   still older than `:blob-min-age-ms` (see `sweep-blobs!`).

   With `:try-lock? true` the pass skips instead of waiting when the lock is
   held at its start. Safe to call at any time, and two passes overlapping
   delete nothing the other would not.

   Every pass first measures the store, with no lock, and records it
   (`note-size!`) BEFORE any slow step, so the degraded state does not wait
   behind a prune. Over `:size-cap-gb` the GC is forced: it runs now,
   ignoring `:gc-interval-ms`, with keep-days 0. Over `:hard-cap-gb` the
   store enters degraded mode (see `degraded?`); a measurement under it
   leaves it.
   -> {:stamped n :pruned-runs n :pruned-messages n :gc-removed n :gc-status kw
       :gc-forced? bool :size-gb gb :degraded? bool :blobs-removed n}
      or {:skipped :busy}"
  ([store] (maintain! store {}))
  ([{:keys [dir opts] :as store} overrides]
   (let [cfg  (merge default-opts opts {:now (now-ms)} overrides)
         size (measure (:stats-fn cfg) dir)
         _    (when size (note-size! dir size (:hard-cap-gb cfg)))
         r    (maintain-pass! store cfg size)]
     (if (= ::busy r) {:skipped :busy} r))))

(defn- start-maintenance!
  "A daemon thread running `maintain!` every `:maintenance-interval-ms`.
   Failures are logged and the schedule keeps going."
  ^ScheduledExecutorService [store {:keys [maintenance-interval-ms maintenance-delay-ms]}]
  (let [ex (Executors/newSingleThreadScheduledExecutor
            (reify ThreadFactory
              (newThread [_ r]
                (doto (Thread. ^Runnable r "chat-point-maintenance") (.setDaemon true)))))]
    (.scheduleWithFixedDelay
     ex
     (fn []
       (try
         (let [r (maintain! store {:try-lock? true})]
           (when (or (:gc-forced? r) (:degraded? r)
                     (some #(and (number? %) (pos? %)) (vals (dissoc r :size-gb))))
             (binding [*out* *err*] (println "[hive-agent] chat-point maintenance:" r))))
         (catch Throwable t
           (binding [*out* *err*] (println "[hive-agent] chat-point maintenance failed:" (ex-message t))))))
     (long maintenance-delay-ms) (long maintenance-interval-ms) TimeUnit/MILLISECONDS)
    ex))

(defn stop-maintenance!
  "Stop a store's background maintenance, if it has one."
  [{:keys [maintenance]}]
  (when maintenance (.shutdownNow ^ScheduledExecutorService maintenance)))

;; =============================================================================
;; The store
;; =============================================================================

(defn- quarantine-orphan!
  "Rename whatever is at `path` to `<path>.orphan-<ms>`. -> the new path, nil
   when nothing is at `path`. Throws when the rename fails."
  [^String path]
  (let [f (java.io.File. path)]
    (when (.exists f)
      (let [dest (str path ".orphan-" (System/currentTimeMillis))]
        (when-not (.renameTo f (java.io.File. dest))
          (throw (ex-info "could not move orphan chat-point store aside"
                          {:path path :dest dest})))
        (binding [*out* *err*]
          (println "[hive-agent] chat-point store at" path
                   "held no database; moved to" dest))
        dest))))

(defn- message->tx
  "The entity of one message. At or under THRESHOLD chars its EDN is
   inline; over it, a blob.

   With DEGRADED? (the store is over its hard cap) a TOOL RESULT over the
   threshold is stubbed instead: `elide` rewrites only its body, keeping
   its length and sha256 under :chat.msg/elided. `elided?` is the ONLY
   degraded branch, so an assistant or user message over the threshold
   still takes the ordinary blob path and is persisted whole — its
   reasoning fields and tool-call arguments must round-trip to the
   provider. The degrade is a tool-result budget, not a message budget."
  [dir threshold degraded? run-id {:keys [seq turn message]}]
  (let [s        (cp/message->edn message)
        small    (<= (count s) threshold)
        elided?  (and degraded? (not small) (tool-result? message))]
    (cond-> {:chat.msg/key    (str run-id "/" seq)
             :chat.msg/run-id run-id
             :chat.msg/seq    (long seq)
             :chat.msg/turn   (long turn)}
      small                          (assoc :chat.msg/edn s)
      elided?                        (assoc :chat.msg/edn (pr-str (elide message s))
                                            :chat.msg/elided (sha256-hex s))
      (and (not small) (not elided?)) (assoc :chat.msg/blob (write-blob! dir s)))))

(defn append-tx
  "The ONE transaction an append writes: every message of MESSAGES (a
   turn's worth) and, when the run exists, its activity stamp. Writes the
   blobs the messages need; transacts nothing. Batching here is the
   amplification guard: datahike path-copies its index leaves per
   transaction, so N transactions per turn cost N times the nodes."
  [conn dir opts run-id messages]
  (let [threshold (long (:blob-threshold opts))
        degraded  (degraded? dir)
        tx        (mapv #(message->tx dir threshold degraded run-id %) messages)
        touch     (when (run-eid ((d 'db) conn) run-id)
                    [{:chat.run/id run-id :chat.run/updated-at (now-ms)}])]
    (into tx touch)))

(defrecord DatahikeChatPointStore [conn dir opts maintenance]
  cp/IChatPointStore
  (put-run! [this run]
    (call-exclusive dir false
                    #(or (cp/get-run this (:run/id run))
                         (do ((d 'transact) conn [(run->tx run (now-ms))]) run))))
  (get-run [_ run-id] (db-run ((d 'db) conn) run-id))
  (append-messages! [_ run-id messages]
    ;; Locked from the first blob write through the commit, so a sweep or a
    ;; GC in any process sees either none of this append or all of it.
    ;; One transact per call, so one per turn (see `append-tx`); appends that
    ;; wait at the same time share the lock and the commit (`call-locked`).
    (call-locked dir false
                 #((d 'transact) conn (append-tx conn dir opts run-id messages)))
    (count messages))
  (run-messages [_ run-id] (db-messages ((d 'db) conn) dir run-id))
  (list-runs [_] (db-runs ((d 'db) conn))))

(defn open-store
  "Open (creating when absent) the chat-point store under `dir`, or at the
   explicit Datahike config `:db-cfg`. The database lives in `<dir>/datahike`,
   because konserve refuses to create a store in a directory that already
   exists and `dir` is a place an operator may well have made. A directory
   at that path holding no database is renamed aside first, its bytes kept
   (see `quarantine-orphan!`). Throws when datahike is not on the classpath:
   a caller that asked for durable chat points must not silently get
   volatile ones.

   Any key of `default-opts` may be given to override the space policy.
   Background maintenance starts unless `:maintenance-interval-ms` is nil;
   `stop-maintenance!` stops it.

   DEGRADED STATE AT OPEN. `degraded?` used to start false in every JVM and
   change only at the first maintenance pass, ten minutes in, so a store over
   its hard cap read as healthy meanwhile. Open now (1) seeds the state from
   the size the last measurement persisted (`size-state-file`, a few bytes of
   I/O) and (2) starts ONE measurement on a daemon thread, which records and
   persists the real size when it ends. Open never waits for the walk of a
   store that may hold tens of GB.

   The store id is derived from the path, not a constant: datahike caches
   connections by store id, so two directories sharing one id would read
   each other's runs."
  [{:keys [dir db-cfg] :as opts}]
  (when-not (available?)
    (throw (ex-info "datahike is not on the classpath" {:hint "add org.replikativ/datahike"})))
  (let [opts (merge default-opts (select-keys opts (keys default-opts)))
        path (str dir "/datahike")
        cfg  (or db-cfg (assoc (layout/datahike-file-cfg (str "chat-points:" path) path)
                               :keep-history? false))]
    (when-not ((d 'database-exists?) cfg)
      (when-not db-cfg (quarantine-orphan! path))
      ((d 'create-database) cfg))
    (let [conn  (connection/connect cfg)
          ;; Every open, not only on create: the schema only grows, and a
          ;; store made before an attribute existed must learn it.
          _     ((d 'transact) conn schema)
          store (->DatahikeChatPointStore conn dir opts nil)]
      (when dir (seed-from-state! dir (:hard-cap-gb opts)))
      (let [store (cond-> store
                    dir (assoc :open-measure (start-open-measure! dir opts)))]
        (if (:maintenance-interval-ms opts)
          (assoc store :maintenance (start-maintenance! store opts))
          store)))))

(defn as-of-store
  "A read-only view of the store as it stood at transaction `t` (a tx id or
   a java.util.Date). Only meaningful on a store created with history; a
   store created without it answers with its current state."
  [{:keys [conn dir]} t]
  (let [db       ((d 'db) conn)
        snapshot (if (history? db) ((d 'as-of) db t) db)
        refuse   (fn [] (throw (ex-info "as-of store is read-only" {})))]
    (reify cp/IChatPointStore
      (put-run! [_ _] (refuse))
      (append-messages! [_ _ _] (refuse))
      (get-run [_ run-id] (db-run snapshot run-id))
      (run-messages [_ run-id] (db-messages snapshot dir run-id))
      (list-runs [_] (db-runs snapshot)))))
