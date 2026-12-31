;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.owned-sessions-effect
  "Stop what a ling owns when its run ends, and list what is owned.

   Ports (a map). The installed ports start INERT: every effect refuses, so
   a test, a dev REPL or any JVM that did not mount the addon in a host can
   never ask Emacs or signal a process. `install!` (the addon's initialize!)
   swaps in `host-ports`, and refuses to while the system property
   `hive-agent.owned-sessions.inert` is set (the :test alias sets it).
     :list-sessions  (fn []) -> {:ok [{:name :port :agent-id} ...]} | {:error}
     :kill-session!  (fn [name]) -> {:ok true} | {:error text}
     :process-table  (fn []) -> [{:pid :exe :argv :started-at} ...], nil = unreadable
     :signal!        (fn [pid started-at :term|:kill])
     :sleep!         (fn [ms])
     :live-agent?    (fn [agent-id]) -> true while that agent's run is live
     :rss-kb         (fn [pid]) -> resident set in kB, or nil
     :now-ms         (fn []) -> epoch ms

   Ownership proof, per row (see hive-agent.swarm.owned-sessions):
   1. The row's marker must be in its spawn's argv (:marked?), else the row
      is :unproven and nothing is touched.
   2. The process table must be readable, else :unproven.
   3. Exactly one process may carry the marker. More than one: :unproven.
      None: the session is gone (row forgotten, nothing signalled) only
      when every argv in the table was read in full and the row's pinned
      process no longer runs; otherwise :unproven, kept and reported. The
      host table reads each argv from /proc/<pid>/cmdline in full: the
      JDK's Info.arguments() is EMPTY past 4 KB, and a clojure-CLI nREPL's
      argv is 11-20 KB.
   4. That process (pid + start instant) is the session. Emacs is asked to
      kill-session only when its own entry has the session's name, the row's
      owner as :agent-id and that process's --port. Otherwise, or when Emacs
      does not answer within `session-port-timeout-ms`, or the process
      outlives the Emacs kill, that exact (pid, start instant) is signalled:
      TERM, grace, KILL, its start instant re-checked before each signal.

   Off the caller's thread: `reap-agent-async!` claims the rows (:reaping)
   at once and runs the reap on a small daemon pool, so a wedged Emacs never
   holds finish-run! or the killer's thread."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.swarm.owned-sessions :as owned]
            [malli.core :as m]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent ArrayBlockingQueue ExecutorService Future
            RejectedExecutionException ThreadFactory ThreadPoolExecutor TimeUnit
            TimeoutException]))

(def grace-ms 1000)

(def session-port-timeout-ms
  "Longest one Emacs call (list or kill) may take before the reap goes on
   without it."
  3000)

(def inert-property "hive-agent.owned-sessions.inert")

;; ── pure ────────────────────────────────────────────────────────────────

(defn- argv-of [proc] (mapv str (:argv proc)))

(defn marked-processes
  "The processes in ROWS whose argv carries ROW's marker. Pure."
  [row rows]
  (let [marks (owned/marker-args (:id row))]
    (->> rows (filter #(some marks (argv-of %))) (sort-by :pid) vec)))

(defn process-port
  "The --port PROC's argv names, or nil. Pure."
  [proc]
  (let [argv (argv-of proc)
        i    (.indexOf ^java.util.List argv "--port")]
    (when (>= i 0) (some-> (get argv (inc i)) parse-long))))

(defn emacs-entry-proves?
  "True when Emacs session ENTRY is ROW's session on PROC: same name, the
   agent that spawned it as :agent-id (the bridge stamps it), and PROC's
   port. A same-named session a coordinator, a human or another ling
   started never matches. Pure."
  [row proc entry]
  (and (= (:session row) (str (:name entry)))
       (= (or (:spawner row) (:owner row)) (some-> (:agent-id entry) str))
       (some? (process-port proc))
       (= (process-port proc) (let [p (:port entry)] (if (string? p) (parse-long p) p)))))

(defn proc-start
  "PROC's start instant as text (how a row records it), or nil. Pure."
  [proc]
  (some-> (:started-at proc) str))

(defn- argv-unknown?
  "True when the table could not read PROC's argv (:argv-complete? false), so
   the absence of a marker in it proves nothing. Pure."
  [proc]
  (false? (:argv-complete? proc)))

(defn- pinned-alive
  "The process in ROWS that is ROW's pinned (pid, start instant), or nil. Pure."
  [row rows]
  (when (:pid row)
    (some #(when (and (= (:pid row) (:pid %)) (= (:proc-start row) (proc-start %))) %) rows)))

(defn identify
  "Prove ROW's process from process table ROWS (nil = unreadable):
   {:proc p} | {:gone true} | {:unproven reason}. The process must carry the
   row's marker, and only one may. When the row pinned a (pid, start
   instant) at spawn and the marked process is another one, it is Emacs'
   port-in-use respawn of the same spawn (it carries this spawn's marker):
   {:proc p :respawned true}. A process that merely holds the pinned pid
   or the recorded port without the marker is never the session.
   :gone needs evidence of absence: no process shows the marker, every
   argv in the table was read in full, and the pinned process (if any) no
   longer runs. A process still alive whose marker could not be read keeps
   the row :unproven. Pure."
  [row rows]
  (cond
    (not (:marked? row)) {:unproven "no identity marker in its argv (repl type not launched by the clojure CLI)"}
    (nil? rows)          {:unproven "process table unreadable"}
    :else (let [ps (marked-processes row rows)]
            (case (count ps)
              0 (let [pinned  (pinned-alive row rows)
                      unknown (filter argv-unknown? rows)]
                  (cond
                    pinned
                    {:unproven (str "pinned process " (:pid pinned) " still runs but its argv "
                                    (if (argv-unknown? pinned) "could not be read" "no longer shows the marker"))}
                    (seq unknown)
                    {:unproven (str (count unknown) " running process(es) whose argv could not be read; "
                                    "the session may be one of them")}
                    :else {:gone true}))
              1 (let [p (first ps)]
                  (cond-> {:proc p}
                    (and (:pid row) (not (and (= (:pid row) (:pid p))
                                              (= (:proc-start row) (proc-start p)))))
                    (assoc :respawned true)))
              {:unproven (str (count ps) " processes carry the marker")}))))

;; ── ports ───────────────────────────────────────────────────────────────

(def inert-ports
  "Every effect refuses: no Emacs call, no process table, no signal."
  {:list-sessions (fn [] {:error "inert ports (not installed in a host)"})
   :kill-session! (fn [_] {:error "inert ports (not installed in a host)"})
   :process-table (fn [] nil)
   :signal!       (fn [& _] (throw (ex-info "inert ports never signal" {})))
   :sleep!        (fn [_])
   :live-agent?   (constantly false)
   :rss-kb        (constantly nil)
   :now-ms        #(System/currentTimeMillis)})

(defonce ^:private ports* (atom inert-ports))

(defn current-ports [] @ports*)

(defn set-ports!
  "Replace the installed ports with PORTS (merged over inert-ports). Returns
   the previous ports."
  [ports]
  (let [prev @ports*]
    (reset! ports* (merge inert-ports ports))
    prev))

(defn pin-process!
  "Record on row ID the (pid, start instant) of the one process carrying its
   marker, read through PORTS' process table (default: the installed ports).
   Nothing when the table is unreadable (inert ports) or not exactly one
   process carries the marker. Never throws."
  ([id] (pin-process! id (current-ports)))
  ([id ports]
   (try
     (when-let [row (owned/row id)]
       (when-let [proc (:proc (identify row ((:process-table ports))))]
         (owned/pin! id (:pid proc) (proc-start proc))))
     (catch Throwable _ nil))
   nil))

(def pin-delays-ms
  "When, after a spawn, the process carrying its marker is looked up: Emacs
   launches it asynchronously and the clojure CLI may resolve deps first."
  [2000 10000 30000 90000])

(defonce ^:private ^java.util.concurrent.ScheduledExecutorService pin-pool
  (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
   (reify ThreadFactory
     (newThread [_ r]
       (doto (Thread. ^Runnable r "owned-sessions-pin") (.setDaemon true))))))

(defn pin-later!
  "Schedule pin-process! of row ID at each of pin-delays-ms until it is
   pinned or gone. Inert ports read no table, so this does nothing in tests.
   Never throws."
  [id]
  (try
    (doseq [d pin-delays-ms]
      (.schedule pin-pool
                 ^Runnable (fn []
                             (let [r (owned/row id)]
                               (when (and r (nil? (:pid r)) (= :live (:status r)))
                                 (pin-process! id))))
                 (long d) TimeUnit/MILLISECONDS))
    (catch Throwable _ nil))
  nil)

(defonce ^:private ^ExecutorService emacs-pool
  ;; Emacs calls run here so a wedged emacsclient costs a bounded number of
  ;; threads, never one per reap; a full pool answers an error at once.
  (ThreadPoolExecutor. 0 2 30 TimeUnit/SECONDS (ArrayBlockingQueue. 4)
                       (reify ThreadFactory
                         (newThread [_ r]
                           (doto (Thread. ^Runnable r "owned-sessions-emacs") (.setDaemon true))))))

(defn- bounded-call
  "F on emacs-pool, waited for at most TIMEOUT-MS. F's value, else {:error}."
  [f timeout-ms]
  (try
    (let [^Future fut (.submit emacs-pool ^Callable f)]
      (try (.get fut (long timeout-ms) TimeUnit/MILLISECONDS)
           (catch TimeoutException _ (.cancel fut true) {:error "Emacs did not answer in time"})))
    (catch RejectedExecutionException _ {:error "Emacs calls saturated (earlier calls still hang)"})
    (catch Throwable t {:error (or (ex-message t) (str (class t)))})))

(defn host-exec
  "The host executor (hive-mcp.agent.executor/execute-tool), or nil off-host."
  []
  (try (requiring-resolve 'hive-mcp.agent.executor/execute-tool) (catch Throwable _ nil)))

(defn- answer-error [r what]
  (str (or (:error r) (get-in r [:result :content 0 :text]) (str what " failed"))))

(defn- emacs-list-sessions []
  (if-let [exec (host-exec)]
    (bounded-call
     (fn []
       (let [r (exec "code" {:command "cider sessions"})]
         (if (owned/ok-answer? r)
           (let [v (try (json/read-str (str (owned/answer-text r)) :key-fn keyword)
                        (catch Exception _ ::bad))]
             (if (sequential? v) {:ok (vec v)} {:error "unreadable cider sessions answer"}))
           {:error (answer-error r "cider sessions")})))
     session-port-timeout-ms)
    {:error "no host executor"}))

(defn- emacs-kill-session! [nm]
  (if-let [exec (host-exec)]
    (bounded-call
     (fn []
       (let [r (exec "code" {:command "cider kill-session" :session_name nm})]
         (if (owned/ok-answer? r) {:ok true} {:error (answer-error r "kill-session")})))
     session-port-timeout-ms)
    {:error "no host executor"}))

(defn- rss-kb
  "VmRSS of PID in kB from /proc, or nil."
  [pid]
  (try
    (some->> (slurp (str "/proc/" pid "/status"))
             str/split-lines
             (some #(when (str/starts-with? % "VmRSS:") %))
             (re-find #"\d+")
             parse-long)
    (catch Exception _ nil)))

(defn- live-agent? [agent-id]
  (some? (try ((requiring-resolve 'hive-agent.loop.run-guard/live) agent-id)
              (catch Throwable _ nil))))

(defn host-ports
  "The real wiring: hive-emacs through the host executor, the OS process
   table and start-instant-checked signals. Only `install!` installs it."
  []
  {:list-sessions emacs-list-sessions
   :kill-session! emacs-kill-session!
   :process-table (fn [] ((requiring-resolve 'hive-agent.swarm.reap-effect/process-table)))
   :signal!       (fn [pid started-at sig]
                    ((requiring-resolve 'hive-agent.swarm.reap-effect/signal!) pid started-at sig))
   :sleep!        #(Thread/sleep (long %))
   :live-agent?   live-agent?
   :rss-kb        rss-kb
   :now-ms        #(System/currentTimeMillis)})

;; ── stopping one row ────────────────────────────────────────────────────

(defn- table [ports]
  (try ((:process-table ports)) (catch Throwable _ nil)))

(defn- same-process? [ports {:keys [pid started-at]}]
  (boolean (some #(and (= pid (:pid %)) (= started-at (:started-at %))) (table ports))))

(defn- signal-exact!
  "TERM the exact process PROC, grace, then KILL if it is still that same
   process (pid and start instant). The signal port re-checks the instant."
  [ports {:keys [pid started-at] :as proc}]
  ((:signal! ports) pid started-at :term)
  ((:sleep! ports) grace-ms)
  (when (same-process? ports proc)
    ((:signal! ports) pid started-at :kill)))

(defn- emacs-proof
  "The Emacs entry proving ROW's session on PROC, or {:error why}."
  [ports row proc]
  (let [r (try ((:list-sessions ports)) (catch Throwable t {:error (ex-message t)}))]
    (if-let [entries (:ok r)]
      (or (some #(when (emacs-entry-proves? row proc %) %) entries)
          {:error "Emacs has no session with this name, owner and port"})
      {:error (str "cider sessions: " (:error r))})))

(defn- ask-emacs-kill!
  "Ask Emacs to kill SESSION's session port, when ENTRY proved the session is
   its own: ENTRY's {:error ...} short-circuits, a throwing port becomes one.
   Effectful."
  [ports entry session]
  (if (:error entry)
    entry
    (try ((:kill-session! ports) session)
         (catch Throwable t {:error (ex-message t)}))))

(defn- stop-proven!
  "Stop the PROVEN process PROC of ROW through PORTS: let Emacs kill the
   session port first, then signal the exact (pid, start-instant) when Emacs
   did not answer or the process outlived it. Answers the outcome row."
  [ports base row proc]
  (let [entry (emacs-proof ports row proc)
        k     (ask-emacs-kill! ports entry (:session row))]
    (when (:ok k) ((:sleep! ports) grace-ms))
    (if (and (:ok k) (not (same-process? ports proc)))
      (assoc base :outcome :stopped :via :session-port :pid (:pid proc))
      (do (signal-exact! ports proc)
          (assoc base :outcome :stopped :via :process-port :pid (:pid proc)
                 :session-port-error (:error k))))))

(defn- identified-outcome
  "The outcome of ROW identified as GONE, UNPROVEN (with REASON) or a proven
   PROC that is then stopped."
  [ports base row {:keys [gone unproven proc]}]
  (cond
    gone     (assoc base :outcome :gone)
    unproven (assoc base :outcome :unproven :reason unproven)
    :else    (stop-proven! ports base row proc)))

(defn stop-row!
  "Stop ROW's session only when its process is proven (see the ns doc).
   {:id :session :outcome :stopped|:gone|:unproven|:failed ...}. Never throws."
  [ports row]
  (let [base (select-keys row [:id :session :port])]
    (try
      (identified-outcome ports base row (identify row (table ports)))
      (catch Throwable t
        (assoc base :outcome :failed :reason (or (ex-message t) (str (class t))))))))

(defn- live-agent-port
  "A liveness predicate over PORTS' :live-agent? port: false on any throw, so
   a broken reader reads as dead and never as live."
  [ports]
  (fn [id] (boolean (try ((:live-agent? ports) id) (catch Throwable _ false)))))

(defn- hand-off-rows
  "The hand-off rows a reap plan recorded, each [row heir ok?]: the hand-off
   itself is applied as the row is realised."
  [hand-off live?]
  (vec (for [[row heir] hand-off]
         (do (owned/hand-off! (:id row) heir)
             ;; the heir's own end claims after it stops
             ;; being live, so a dead heir here means its
             ;; reap may have missed this row
             [row heir (live? heir)]))))

(defn- reap-targets
  "Every row to stop: the plan's stops plus each handed-off row whose heir
   turned out to be dead."
  [stop kept]
  (into stop (keep (fn [[row _ ok?]] (when-not ok? row))) kept))

(defn- settle-results!
  "Write each reap RESULT back to the ledger and warn about a gone row that
   was never pinned. A stopped or gone row is forgotten; an unproven one is
   marked :unproven; anything else :reap-failed."
  [agent-id results]
  (doseq [{:keys [id outcome]} results
          :when (and (= :gone outcome) (nil? (:pid (owned/row id))))]
    ;; a gone row that was never pinned: no process ever showed its
    ;; marker while it was watched, so say so loudly
    (log/warn "[owned-sessions] session never seen running, now absent; row forgotten"
              {:agent-id agent-id :row (owned/row id)}))
  (doseq [{:keys [id outcome reason]} results]
    (case outcome
      (:stopped :gone) (owned/forget! id)
      :unproven        (owned/mark! id :unproven reason)
      (owned/mark! id :reap-failed reason))))

(defn- reap-report
  "The reap report built from RESULTS and the handed-off KEPT rows."
  [results kept]
  (let [by (group-by :outcome results)]
    {:stopped (vec (:stopped by))
     :gone (vec (:gone by))
     :unproven (vec (:unproven by))
     :failed (vec (:failed by))
     :handed-off (vec (for [[row heir ok?] kept :when ok?]
                        {:id (:id row) :session (:session row) :owner heir}))}))

(defn reap-agent!
  "Settle every reapable session AGENT-ID owns with PORTS (default: the
   installed ones). A session another live agent uses is handed to it, and
   stopped after all if that agent turns out to have ended meanwhile. A
   stopped or gone row leaves the ledger; an unproven one is marked
   :unproven and a failed one :reap-failed, both left visible with the
   reason and never signalled. Report {:stopped :gone :unproven :failed
   :handed-off}. Never throws."
  ([agent-id] (reap-agent! agent-id (current-ports) nil))
  ([agent-id ports] (reap-agent! agent-id ports nil))
  ([agent-id ports ids]
   (let [empty-report {:stopped [] :gone [] :unproven [] :failed [] :handed-off []}
         live? (live-agent-port ports)
         scope (if ids (select-keys (owned/ledger) ids) (owned/ledger))]
     (try
       (let [{:keys [stop hand-off]} (owned/reap-plan scope agent-id live?)
             kept    (hand-off-rows hand-off live?)
             results (mapv #(stop-row! ports %) (reap-targets stop kept))]
         (settle-results! agent-id results)
         (let [report (reap-report results kept)]
           (when (some seq (vals report))
             (log/info "[owned-sessions] settled what the ling owned"
                       {:agent-id agent-id :report report}))
           report))
       (catch Throwable t
         (log/warn t "[owned-sessions] reap failed" {:agent-id agent-id})
         (doseq [r (vals scope)
                 :when (and (= agent-id (:owner r)) (owned/reapable-statuses (:status r)))]
           (owned/mark! (:id r) :reap-failed (str "reap threw: " (ex-message t))))
         empty-report)))))

;; ── off the caller's thread ─────────────────────────────────────────────

(defonce ^:private ^ExecutorService reap-pool
  (ThreadPoolExecutor. 0 2 30 TimeUnit/SECONDS (ArrayBlockingQueue. 256)
                       (reify ThreadFactory
                         (newThread [_ r]
                           (doto (Thread. ^Runnable r "owned-sessions-reap") (.setDaemon true))))))

(defonce ^:private pending* (atom #{}))

(defn reap-agent-async!
  "Claim AGENT-ID's :live rows (:reaping, at once, on the caller's thread)
   and settle them on the reap pool with the installed ports. Returns a
   promise of the report. The caller never waits on Emacs or a signal. When
   the pool refuses, the claimed rows are marked :reap-failed."
  ([agent-id] (reap-agent-async! agent-id (owned/claim-for-reap! agent-id)))
  ([agent-id ids]
   (let [p (promise)]
     (if (empty? ids)
       (deliver p {:stopped [] :gone [] :unproven [] :failed [] :handed-off []})
       (let [ports (current-ports)
             task  (fn []
                     (try (deliver p (reap-agent! agent-id ports ids))
                          (finally (swap! pending* disj p) (deliver p nil))))]
         (swap! pending* conj p)
         (try (.execute reap-pool ^Runnable task)
              (catch RejectedExecutionException _
                (swap! pending* disj p)
                (doseq [id ids] (owned/mark! id :reap-failed "reap queue full"))
                (deliver p nil)))))
     p)))

(defn await-reaps!
  "Wait up to TIMEOUT-MS for every pending background reap. True when none
   is left."
  [timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond
        (empty? @pending*) true
        (> (System/currentTimeMillis) deadline) false
        :else (do (Thread/sleep 10) (recur))))))

;; ── persistence and the boot sweep ──────────────────────────────────────

(def file-property "hive-agent.owned-sessions.file")

(def instance-property
  "System property naming this hive-mcp instance on its host (env
   HIVE_MCP_INSTANCE also works); default \"default\". Two hive-mcp servers
   on one host that should each reap their own lings set different names."
  "hive.mcp.instance")

(defn- hostname []
  (or (some-> (System/getenv "HOSTNAME") str/trim not-empty)
      (try (some-> (slurp "/proc/sys/kernel/hostname") str/trim not-empty) (catch Exception _ nil))
      (try (.getHostName (java.net.InetAddress/getLocalHost)) (catch Exception _ nil))
      "unknown-host"))

(defn host-id
  "This host's ledger identity: {:hostname :instance}. Rows are stamped with
   it and a ledger file is restored and swept only by the same identity."
  []
  {:hostname (hostname)
   :instance (or (some-> (System/getProperty instance-property) str/trim not-empty)
                 (some-> (System/getenv "HIVE_MCP_INSTANCE") str/trim not-empty)
                 "default")})

(defn- safe-name [s] (str/replace (str s) #"[^A-Za-z0-9._-]" "_"))

(defn default-file
  "The ledger file of HOST (default host-id): one file per host and instance,
   so no other host or instance ever reads or rewrites it. The file property
   overrides it."
  ([] (default-file (host-id)))
  ([{:keys [hostname instance]}]
   (or (System/getProperty file-property)
       (str (System/getProperty "user.home") "/.local/state/hive-agent/owned-sessions/"
            (safe-name hostname) "/" (safe-name instance) ".edn"))))

(def unproven-ttl-ms
  "An :unproven row older than this is dropped at boot: it was never going
   to be stopped, and it was reported when it was marked."
  (* 24 60 60 1000))

(defn- write-atomically! [path text]
  (locking pending*
    (let [f   (io/file path)
          tmp (io/file (str path ".tmp"))]
      (io/make-parents f)
      (spit tmp text)
      (java.nio.file.Files/move (.toPath tmp) (.toPath f)
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/REPLACE_EXISTING
                                             java.nio.file.StandardCopyOption/ATOMIC_MOVE])))))

(defn- persist!
  "Write LEDGER, stamped as HOST's, to PATH. Rows another host stamped into
   the same file (an explicit shared file) are kept as they are, never
   dropped or rewritten, so one host's write cannot erase another's rows.
   An OS file lock beside PATH serialises hosts sharing it."
  [path host ledger]
  (locking pending*
    (let [lock-file (io/file (str path ".lock"))]
      (io/make-parents lock-file)
      (with-open [ch (java.nio.channels.FileChannel/open
                      (.toPath lock-file)
                      (into-array java.nio.file.OpenOption
                                  [java.nio.file.StandardOpenOption/CREATE
                                   java.nio.file.StandardOpenOption/WRITE]))]
        (let [lock   (.lock ch)
              f      (io/file path)
              others (try (->> (or (when (.exists f) (owned/<-edn (slurp f))) {})
                               (remove (fn [[_ r]] (= host (:host r))))
                               (into {}))
                          (catch Exception _ {}))]
          (try
            (write-atomically! path (owned/->edn (merge others (update-vals ledger #(assoc % :host host)))))
            (finally (.release lock))))))))

(defn stamp-rows
  "LEDGER with every row stamped :host HOST (the host-id that persists it). Pure."
  [ledger host]
  (update-vals ledger #(assoc % :host host)))

(defn load-file-rows
  "The rows persisted at PATH that belong to HOST (their :host stamp equals
   it; a row without a stamp, or another host's, is never restored), with
   :unproven ones older than unproven-ttl-ms at NOW-MS dropped; {} when the
   file is absent or unreadable."
  ([path now-ms] (load-file-rows path now-ms (host-id)))
  ([path now-ms host]
   (let [f (io/file path)]
     (->> (or (when (.exists f) (owned/<-edn (slurp f))) {})
          (filter (fn [[_ r]] (= host (:host r))))
          (remove (fn [[_ r]] (and (= :unproven (:status r))
                                   (> (- now-ms (:started-ms r 0)) unproven-ttl-ms))))
          (into {})))))

(defn sweep-orphans!
  "Settle every row whose owner has no live run (after a host restart: all
   of them), retrying :reap-failed ones, with PORTS. One background reap per
   owner; returns their promises."
  [ports]
  (let [live? (fn [id] (boolean (try ((:live-agent? ports) id) (catch Throwable _ false))))
        ids   (owned/claim-for-reap! (complement live?) #{:live :reap-failed})
        by-owner (group-by #(:owner (owned/row %)) ids)]
    (vec (for [[owner owner-ids] by-owner]
           (reap-agent-async! owner owner-ids)))))

(defonce ^:private owner-lock*
  ;; {:path p :channel ch :lock l} while this JVM owns a ledger file
  (atom nil))

(defn- release-owner-lock! []
  (when-let [{:keys [^java.nio.channels.FileChannel channel ^java.nio.channels.FileLock lock]} @owner-lock*]
    (try (.release lock) (catch Throwable _ nil))
    (try (.close channel) (catch Throwable _ nil))
    (reset! owner-lock* nil)))

(defn- take-owner-lock!
  "Hold an exclusive OS lock on PATH's owner file for this JVM's life (until
   uninstall!). True when this JVM holds it, false when another live process
   does: that one owns the ledger, and this JVM must neither restore nor
   sweep its rows. The OS drops the lock when its holder dies."
  [path]
  (let [owner (str path ".owner")]
    (if (= owner (:path @owner-lock*))
      true
      (do (release-owner-lock!)
          (io/make-parents (io/file owner))
          (let [ch (java.nio.channels.FileChannel/open
                    (.toPath (io/file owner))
                    (into-array java.nio.file.OpenOption
                                [java.nio.file.StandardOpenOption/CREATE
                                 java.nio.file.StandardOpenOption/WRITE]))
                l  (try (.tryLock ch) (catch java.nio.channels.OverlappingFileLockException _ nil))]
            (if l
              (do (reset! owner-lock* {:path owner :channel ch :lock l}) true)
              (do (.close ch) false)))))))

(defn install!
  "Mount the reaper in a host: install PORTS (default host-ports), persist
   the ledger to FILE (default: this host and instance's own file) on every
   change, restore what FILE held for HOST (default host-id), and sweep the
   rows whose owner is no longer running. Rows another host or instance
   stamped are never restored, swept, rewritten or dropped. When another
   live JVM holds FILE's owner lock (a second server with the same host id),
   this one reaps its own lings in memory only: it neither restores, sweeps
   nor writes FILE. Host ports are refused while the system property
   `inert-property` is set (the test alias sets it), so a test that
   initializes the addon cannot reach Emacs or a process."
  ([] (install! {}))
  ([{:keys [ports file sweep? host] :or {sweep? true}}]
   (if (and (nil? ports) (System/getProperty inert-property))
     {:installed? false :reason (str "-D" inert-property " is set: ports stay inert")}
     (let [host (or host (host-id))
           path (or file (default-file host))]
       (set-ports! (or ports (host-ports)))
       (if-not (take-owner-lock! path)
         (do (owned/set-on-change! nil)
             (log/warn "[owned-sessions] another live process owns the ledger file; reaping in memory only"
                       {:file path :host host})
             {:installed? true :file path :host host :persisting? false
              :reason "another live process holds the ledger's owner lock" :rows (count (owned/ledger))
              :sweeping 0})
         (do
           (owned/restore! (load-file-rows path ((:now-ms (current-ports))) host))
           (owned/set-on-change! (fn [ledger]
                                   (try (persist! path host ledger)
                                        (catch Throwable t
                                          (log/warn t "[owned-sessions] could not persist" {:file path})))))
           (persist! path host (owned/ledger))
           {:installed? true :file path :host host :persisting? true :rows (count (owned/ledger))
            :sweeping (if sweep? (count (sweep-orphans! (current-ports))) 0)}))))))

(defn uninstall!
  "Back to inert ports; stop persisting; give up the ledger's owner lock."
  []
  (owned/set-on-change! nil)
  (set-ports! inert-ports)
  (release-owner-lock!)
  nil)

;; ── read-only listing ───────────────────────────────────────────────────

(defn status-rows
  "Read-only: every recorded session with id, owner, port, status, reason,
   age-ms, and, when exactly one process carries its marker, that process's
   pid, port and rss-kb. Signals nothing."
  ([] (status-rows (current-ports)))
  ([ports]
   (let [now   ((:now-ms ports))
         procs (table ports)]
     (->> (vals (owned/ledger))
          (sort-by (juxt :session :started-ms))
          (mapv (fn [row]
                  (let [{:keys [proc]} (identify row procs)]
                    (cond-> (assoc (select-keys row [:id :session :kind :owner :port :project-dir
                                                     :status :reason :users :marked?])
                                   :age-ms (- now (:started-ms row 0)))
                      proc (assoc :pid (:pid proc)
                                  :port (or (process-port proc) (:port row))
                                  :rss-kb (try ((:rss-kb ports) (:pid proc))
                                               (catch Throwable _ nil)))))))))))

(defn handle-owned-sessions
  "MCP handler for `agent owned-sessions`: the sessions lings started through
   hive tools and still own, or that a reap could not settle, with owner,
   port, age-ms, pid and rss-kb, so a coordinator sees leftovers. Read-only."
  [_params]
  (let [rows (status-rows)]
    {:content [{:type "text"
                :text (json/write-str
                       {:count    (count rows)
                        :sessions rows
                        :note     (str "Recorded when a ling runs `code cider spawn`; stopped when "
                                       "that ling's run ends, only once its process is proven by "
                                       "the identity marker in its argv. :unproven rows were left "
                                       "alone on purpose (:reason says why); :reap-failed rows are "
                                       "retried at the next host boot.")})}]}))

;; ── contracts ───────────────────────────────────────────────────────────

(def Pid [:int {:min 1 :max 4194304}])

(def Proc
  "A process-table row."
  [:map [:pid Pid]
   [:argv {:optional true} [:maybe [:sequential :any]]]
   [:started-at {:optional true} :any]
   [:argv-complete? {:optional true} :boolean]])

(def Row
  "An owned-sessions ledger row, as identify and the stop path read it."
  [:map [:id :string]
   [:session {:optional true} [:maybe :string]]
   [:owner {:optional true} [:maybe :string]]
   [:spawner {:optional true} [:maybe :string]]
   [:port {:optional true} [:maybe :int]]
   [:marked? {:optional true} [:maybe :boolean]]
   [:pid {:optional true} [:maybe Pid]]
   [:proc-start {:optional true} [:maybe :string]]
   [:status {:optional true} :keyword]
   [:started-ms {:optional true} :int]])

(def Entry
  "One `cider sessions` entry."
  [:map [:name {:optional true} :any] [:agent-id {:optional true} :any]
   [:port {:optional true} [:maybe [:or :int :string]]]])

(def Ports
  "A ports map. Callers (and tests) pass any subset: every effect reads its
   own key, so a missing one refuses where it is used."
  [:map {:gen/elements [inert-ports]}
   [:list-sessions {:optional true} :any] [:kill-session! {:optional true} :any]
   [:process-table {:optional true} :any] [:signal! {:optional true} :any]
   [:sleep! {:optional true} :any] [:live-agent? {:optional true} :any]
   [:rss-kb {:optional true} :any] [:now-ms {:optional true} :any]])

(def Identified
  [:or [:map {:closed true} [:proc Proc] [:respawned {:optional true} [:= true]]]
   [:map {:closed true} [:gone [:= true]]]
   [:map {:closed true} [:unproven :string]]])

(def Report
  [:map {:closed true} [:stopped [:vector :map]] [:gone [:vector :map]] [:unproven [:vector :map]]
   [:failed [:vector :map]] [:handed-off [:vector :map]]])

(def HostId [:map {:closed true} [:hostname :string] [:instance :string]])

(def StopOutcome
  [:map [:id :string] [:outcome [:enum :stopped :gone :unproven :failed]]])

(m/=> marked-processes [:=> [:cat Row [:sequential Proc]] [:vector Proc]])
(m/=> process-port [:=> [:cat Proc] [:maybe :int]])
(m/=> emacs-entry-proves? [:=> [:cat Row Proc Entry] :boolean])
(m/=> proc-start [:=> [:cat Proc] [:maybe :string]])
(m/=> identify [:=> [:cat Row [:maybe [:sequential Proc]]] Identified])
(m/=> current-ports [:=> [:cat] Ports])
(m/=> set-ports! [:=> [:cat [:map-of :keyword :any]] Ports])
(m/=> pin-process! [:function [:=> [:cat :string] :nil] [:=> [:cat :string Ports] :nil]])
(m/=> pin-later! [:=> [:cat :string] :nil])
(m/=> host-exec [:=> [:cat] [:maybe ifn?]])
(m/=> host-ports [:=> [:cat] Ports])
(m/=> stop-row! [:=> [:cat Ports Row] StopOutcome])
(m/=> reap-agent! [:function [:=> [:cat :string] Report] [:=> [:cat :string Ports] Report]
                   [:=> [:cat :string Ports [:maybe [:sequential :string]]] Report]])
(m/=> reap-agent-async! [:function [:=> [:cat :string] some?]
                         [:=> [:cat :string [:maybe [:sequential :string]]] some?]])
(m/=> await-reaps! [:=> [:cat :int] :boolean])
(m/=> host-id [:=> [:cat] HostId])
(m/=> default-file [:function [:=> [:cat] :string] [:=> [:cat HostId] :string]])
(m/=> stamp-rows [:=> [:cat [:map-of :string :map] HostId] [:map-of :string :map]])
(m/=> load-file-rows [:function [:=> [:cat :string :int] [:map-of :string :map]]
                      [:=> [:cat :string :int HostId] [:map-of :string :map]]])
(m/=> sweep-orphans! [:=> [:cat Ports] [:vector some?]])
(m/=> install! [:function [:=> [:cat] [:map [:installed? :boolean]]]
                [:=> [:cat [:map [:ports {:optional true} [:maybe Ports]]
                            [:file {:optional true} [:maybe :string]]
                            [:sweep? {:optional true} :boolean]
                            [:host {:optional true} [:maybe HostId]]]]
                 [:map [:installed? :boolean]]]])
(m/=> uninstall! [:=> [:cat] :nil])
(m/=> status-rows [:function [:=> [:cat] [:vector :map]] [:=> [:cat Ports] [:vector :map]]])
(m/=> handle-owned-sessions [:=> [:cat :any] [:map [:content [:vector [:map [:type :string] [:text :string]]]]]])
