;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.spawn-intents
  "Pre-effect owner INTENT for a long-lived session, so a session that
   survives the JVM that asked for it can still be attributed.

   The gap this closes. hive-agent.swarm.owned-sessions records a session
   only AFTER a delegated `code cider spawn` answers. An MCP JVM that dies
   mid-call leaves nothing on disk: the spawned nREPL may outlive it (it is
   an Emacs or bash child, not an MCP-JVM descendant, so
   hive-agent.swarm.reap-effect never sees it), the CIDER registry still
   lists it, and the ledger has no row to restore. The survivor is then
   orphaned-but-unowned: `:agent-id nil` in the registry, absent from the
   ledger, and the worktree guard correctly refuses the same-worktree
   resume. Seen after the 2026-11-28 OOM.

   The record. An intent is written BEFORE the executor call, carrying who
   asked, the worktree and session they asked in, and the host that wrote
   it. It is dropped once the marker row of the same id exists (the session
   is then proven by its argv marker, which is stronger) or when it ages out.

   The proof. `reconcile` reads intents, the CIDER registry and the worktree
   reservations, and answers what MAY be claimed and what stays fenced. It
   never signals, kills or adopts: claiming is a later, explicit, owner-side
   act through the existing guard. Everything it cannot prove is fenced with
   its reason, the same posture owned-sessions-effect takes.

   Persistence mirrors the ledger: one file per host and instance, rows
   stamped :host, another host's or instance's rows never restored or
   rewritten."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def intent-ttl-ms
  "An intent older than this is stale: no session it describes is still
   plausibly the one running, and its owner is long gone."
  (* 24 60 60 1000))

;; ── pure ─────────────────────────────────────────────────────────────────────

(def ^:private persisted-keys
  [:id :owner :spawner :parent :session :port :project-dir :started-ms :host])

(defn ->edn
  "INTENTS as EDN text, rows only with their plain keys. Pure."
  [m]
  (pr-str (into (sorted-map) (map (fn [[k v]] [k (select-keys v persisted-keys)])) m)))

(defn <-edn
  "EDN text -> intent map, rows without a matching :id dropped; nil on
   unreadable text. Pure."
  [text]
  (try
    (let [m (edn/read-string text)]
      (when (map? m)
        (into {} (keep (fn [[k v]]
                         (when (and (string? k) (map? v) (= k (:id v))) [k v])))
              m)))
    (catch Exception _ nil)))

(defn- arg [args k] (or (get args k) (get args (name k))))

(defn- session-label
  "The session name ARGS asks for: :session_name, else :name, else nil when
   both are blank."
  [args]
  (or (not-empty (str (or (arg args :session_name) "")))
      (not-empty (str (or (arg args :name) "")))))

(defn- requested-port
  "The port ARGS asks for as a long, nil when absent or unreadable."
  [args]
  (let [p (arg args :port)]
    (cond (integer? p) (long p)
          (string? p) (parse-long p)
          :else nil)))

(defn intent-row
  "The intent for a spawn OWNER asked for with ARGS, at NOW-MS, under ID;
   nil when OWNER is blank or no ID is given. :project-dir is the worktree
   the session is asked for, :port the one asked for (a spawn may let the
   tool choose), :parent the coordinator the ling answers to. Pure."
  [owner args now-ms id {:keys [parent]}]
  (when (and id (not (str/blank? (str owner))))
    {:id id
     :owner (str owner)
     :spawner (str owner)
     :parent (some-> parent str not-empty)
     :session (session-label args)
     :port (requested-port args)
     :project-dir (or (arg args :project_dir) (arg args :directory))
     :started-ms (or now-ms (System/currentTimeMillis))}))

(defn- live-owner?
  "True when INTENT's owner still runs, so the session it describes is its
   own and needs no reconciliation. Pure."
  [intent live-agent?]
  (boolean (and (:owner intent)
                (try (live-agent? (:owner intent)) (catch Throwable _ false)))))

(defn- norm-dir [d]
  (some-> d str str/trim not-empty (str/replace #"/+$" "")))

(defn inside?
  "True when PATH is DIR or lies under it, in either direction (the registry
   may record a subdirectory of the worktree, or the worktree of the
   registry's dir). nil-safe. Pure."
  [path dir]
  (let [p (norm-dir path) d (norm-dir dir)]
    (boolean (and p d (or (= p d)
                          (str/starts-with? p (str d "/"))
                          (str/starts-with? d (str p "/")))))))

(defn same-process?
  "True when (PID, START-INSTANT) still names one running process in ROWS.
   Identity is the pair, never the pid alone: a recycled pid is a different
   process. Pure."
  [start-instant pid rows]
  (boolean (some #(and (= pid (:pid %)) (= start-instant (:started-at %))) rows)))

(defn- attributed? [session]
  (not (str/blank? (str (or (:agent-id session) "")))))

(defn- worktree-reservation
  "The hive-git owner recorded on the worktree containing DIR, or nil. The
   default owner \"hive-git\" names nobody. Pure."
  [worktrees dir]
  (some (fn [w]
          (let [o (:worktree/owner w)]
            (when (and o (not= "hive-git" o) (inside? dir (:worktree/path w))) o)))
        worktrees))

(defn session-of-intent
  "The registry session INTENT describes: same port, else same name, else an
   unattributed one in the intent's worktree. Pure."
  [intent sessions]
  ;; Port, then name. NEVER directory alone: two lanes' sessions can share a
  ;; worktree, so proximity must not marry an intent to a stranger's session
  ;; (scout finding, an earlier bug report). An intent with neither a
  ;; port nor a name cannot identify anything and is reported stale instead.
  (or (when (:port intent) (some #(when (= (:port intent) (:port %)) %) sessions))
      (when-not (:port intent)
        (when (:session intent)
          (some #(when (= (:session intent) (:name %)) %) sessions)))))

(defn fence-reason
  "Why INTENT's SESSION must stay fenced, or nil when it may be claimed.
   INTENT is only ever offered when its owner is dead. Pure."
  [intent session live-agent?]
  (cond
    (nil? session)
    "no session matches the intent"

    (not (inside? (:project-dir session) (:project-dir intent)))
    "session runs outside the intent's worktree"

    (and (attributed? session) (not= (:owner intent) (str (:agent-id session))))
    (str "session is attributed to " (:agent-id session)
         ", not the intent's owner " (:owner intent))

    (live-owner? intent live-agent?)
    (str "the intent's owner " (:owner intent) " is live")))

(defn- intent-verdict
  "The reconciliation verdict for one INTENT of {:id :intent :sessions
   :live? :worktrees :matched}. :fenced carries its reason, :stale names the
   intent, :claimable carries the provenance. :matched records each session
   name an intent accounts for. Pure apart from the atom."
  [{:keys [id intent sessions live? worktrees matched]}]
  (let [session (session-of-intent intent sessions)
        _       (when session (swap! matched conj (:name session)))
        reason  (fence-reason intent session live?)
        base    (select-keys intent [:owner :port :project-dir])
        with-session (assoc base :intent id :session (:name session))]
    (cond
      (nil? session)
      {:stale {:intent id :reason "no session matches the intent"}}

      reason
      {:fenced (assoc with-session :reason reason)}

      :else
      (let [res (worktree-reservation worktrees (:project-dir intent))]
        (if (and res (not= res (:owner intent)) (not= res (:parent intent)))
          {:fenced (assoc with-session
                          :reason (str "worktree is reserved for " res
                                       ", not the intent's owner or its parent"))}
          {:claimable (assoc with-session
                             :reason (str "owner is dead, session sits in the intent's worktree, "
                                          "the worktree reservation agrees"))})))))

(defn- orphan-sessions
  "Registry SESSIONS no intent accounts for, unattributed, as fenced rows.
   SESSIONS-MATCHED is the set of names the intents claimed."
  [sessions sessions-matched]
  (->> sessions
       (remove #(contains? @sessions-matched (:name %)))
       (remove attributed?)
       (mapv (fn [s] {:session (:name s) :port (:port s)
                      :project-dir (:project-dir s)
                      :reason "no intent recorded it: fenced (unknown ownership)"}))))

(defn reconcile
  "Report what a boot MAY claim and what stays fenced. OPTIONS:
     :intents     {id row} as restored for this host (load-intents)
     :sessions    CIDER-registry entries [{:name :agent-id :project-dir :port}]
     :worktrees   hive-git records [{:worktree/path :worktree/owner}]
     :ports       ports map (only :live-agent? is read here)
     :host        this host's id, echoed for the caller
     :live-agent? override for the liveness port
   -> {:host :claimable [...] :fenced [...] :stale [...]}

   A session is offered as :claimable only when an intent of this host names
   it, the intent's owner is dead, the session sits in the intent's worktree,
   the session is unattributed or attributed to that owner, and the worktree
   reservation is that owner or its parent. Everything else is :fenced with
   its reason, including a registry session no intent accounts for. Provenance
   only: nothing is signalled, killed or adopted."
  [{:keys [intents sessions worktrees ports host live-agent?]}]
  (let [live?     (or live-agent? (:live-agent? ports) (constantly false))
        sessions  (vec (or sessions []))
        worktrees (vec (or worktrees []))
        matched   (atom #{})                       ; session names an intent accounts for
        ;; realized on purpose (mapv, not a lazy for): the :matched atom above
        ;; is filled as each intent is matched and the orphan pass below reads
        ;; it, so a lazy seq would count every session as an orphan.
        rows      (mapv (fn [[id intent]]
                          (intent-verdict {:id id :intent intent :sessions sessions
                                           :live? live? :worktrees worktrees
                                           :matched matched}))
                        (sort-by key (or intents {})))]
    {:host host
     :claimable (vec (keep :claimable rows))
     :fenced (into (vec (keep :fenced rows)) (orphan-sessions sessions matched))
     :stale (vec (keep :stale rows))}))

(defn settled-state
  "STATE after the most recent write attempt finished OK? at NOW-MS with ERROR
   (nil when it succeeded), leaving ROWS intents in memory. Pure, so the whole
   durability report is ONE derivation rather than fields patched from several
   places.

   :persisting? and :durable? FOLLOW the most recent attempt, never the install
   probe. Reporting the probe's answer forever would tell a host it is durable
   while every write since has failed, which is precisely the incident this
   namespace exists to prevent (audit, finding 1: true
   at init, false from the second write on). :degraded? is the same fact in one
   key, for a caller that asks a single question.

   :write-failures counts every failed attempt over the mount's life and is
   never reset: a later success restores the durability claim and clears
   :reason, and the count still says the record was memory-only for a while."
  [state ok? now-ms error rows]
  (let [s        (or state {})
        failures (:write-failures s 0)]
    (cond-> (assoc s
                   :persisting? (boolean ok?)
                   :durable? (boolean ok?)
                   :degraded? (not ok?)
                   :last-write (cond-> {:ok? (boolean ok?) :ms now-ms}
                                 (not ok?) (assoc :error error))
                   :write-failures (if ok? failures (inc failures)))
      rows      (assoc :rows rows)
      ok?       (assoc :reason nil)
      (not ok?) (assoc :reason (str "could not write " (:file s)
                                    (when error (str ": " error)))))))

;; ── the shell: one atom, mirroring owned-sessions ────────────────────────────

(defonce ^:private intents* (atom {}))

(defonce ^:private on-change*
  ;; (fn [intents]) called after every change; install! sets it to persist.
  (atom nil))

(defn set-on-change!
  "Install F (fn [intents]) as the change hook, or nil to remove it."
  [f]
  (reset! on-change* f))

(defn current [] @intents*)

(defn- change! [f & args]
  (let [after (apply swap! intents* f args)]
    (when-let [hook @on-change*]
      (try (hook after) (catch Throwable _ nil)))
    after))

(defn record-intent!
  "Record INTENT (from intent-row); nil ignored. Returns it. The call site
   must run BEFORE the executor call: that is the whole point of the record."
  [intent]
  (when intent (change! assoc (:id intent) intent))
  intent)

(defn forget! [id] (change! dissoc id) nil)

(defn drop-settled!
  "Drop every intent whose id now has a proven ledger row in LEDGER, or whose
   row is older than intent-ttl-ms at NOW-MS. Returns the dropped ids."
  ([ledger] (drop-settled! ledger (System/currentTimeMillis)))
  ([ledger now-ms]
   (let [dropped (atom [])]
     (change! (fn [m]
                (reset! dropped [])
                (reduce-kv (fn [acc id intent]
                             (if (or (contains? ledger id)
                                     (> (- now-ms (:started-ms intent 0)) intent-ttl-ms))
                               (do (swap! dropped conj id) acc)
                               (assoc acc id intent)))
                           {} m)))
     @dropped)))

(defn reset-all!
  "Forget every intent and drop the change hook. Tests only."
  []
  (reset! on-change* nil)
  (reset! intents* {}))

;; ── persistence, the ledger's discipline ────────────────────────────────────

(def file-property "hive-agent.spawn-intents.file")

(defn- safe-name [s] (str/replace (str s) #"[^A-Za-z0-9._-]" "_"))

(defn default-file
  "The intent file of HOST: one per host and instance, beside the ledger."
  ([] (default-file {}))
  ([{:keys [hostname instance]}]
   (or (System/getProperty file-property)
       (str (System/getProperty "user.home") "/.local/state/hive-agent/spawn-intents/"
            (safe-name (or hostname "unknown-host")) "/"
            (safe-name (or instance "default")) ".edn"))))

(defn- write-atomically! [path text]
  (locking intents*
    (let [f   (io/file path)
          tmp (io/file (str path ".tmp"))]
      (io/make-parents f)
      (spit tmp text)
      (java.nio.file.Files/move (.toPath tmp) (.toPath f)
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/REPLACE_EXISTING
                                             java.nio.file.StandardCopyOption/ATOMIC_MOVE])))))

(defn persist!
  "Write INTENTS, stamped as HOST's, to PATH. Rows another host or instance
   stamped are kept as they are. Serialised by an OS lock beside PATH."
  [path host intents]
  (locking intents*
    (let [lock-file (io/file (str path ".lock"))]
      (io/make-parents lock-file)
      (with-open [ch (java.nio.channels.FileChannel/open
                      (.toPath lock-file)
                      (into-array java.nio.file.OpenOption
                                  [java.nio.file.StandardOpenOption/CREATE
                                   java.nio.file.StandardOpenOption/WRITE]))]
        (let [lock   (.lock ch)
              f      (io/file path)
              others (try (->> (or (when (.exists f) (<-edn (slurp f))) {})
                               (remove (fn [[_ r]] (= host (:host r))))
                               (into {}))
                          (catch Exception _ {}))]
          (try
            (write-atomically! path (->edn (merge others (update-vals intents #(assoc % :host host)))))
            (finally (.release lock))))))))

(defn load-intents
  "The intents at PATH belonging to HOST (their :host stamp equals it; a row
   without a stamp, or another host's or instance's, is never restored), those
   older than intent-ttl-ms at NOW-MS dropped; {} when absent or unreadable."
  [path now-ms host]
  (let [f (io/file path)]
    (->> (or (when (.exists f) (<-edn (slurp f))) {})
         (filter (fn [[_ r]] (= host (:host r))))
         (remove (fn [[_ r]] (> (- now-ms (:started-ms r 0)) intent-ttl-ms)))
         (into {}))))

;; ── ports and the read-only verb ────────────────────────────────────────────

(defn inert-ports
  "No registry, no worktree list, nobody live: reconciliation answers from
   the intents alone."
  []
  {:sessions (fn [] [])
   :worktrees (fn [] [])
   :live-agent? (constantly false)
   :now-ms #(System/currentTimeMillis)})

(defonce ^:private ports* (atom (inert-ports)))

(defn current-ports [] @ports*)

(defn set-ports!
  "Replace the installed ports (merged over inert). Returns the previous."
  [ports]
  (let [prev @ports*]
    (reset! ports* (merge (inert-ports) ports))
    prev))

(defn host-ports
  "Real wiring: the published CIDER registry, hive-git's worktrees and the
   run guard's liveness. Only install! installs it."
  []
  {:sessions (fn []
               (if-let [read (try (requiring-resolve 'hive-emacs.cider.spawn/read-registry)
                                  (catch Throwable _ nil))]
                 (try (into [] (vals (read))) (catch Throwable _ []))
                 []))
   :worktrees (fn []
                (try
                  (let [main  (requiring-resolve 'hive-git.worktree/main-checkout)
                        all   (requiring-resolve 'hive-git.worktree/all-worktrees)
                        ->cli (requiring-resolve 'hive-git.adapter.cli/->cli)
                        git   (->cli {:timeout-ms 10000})]
                    (vec (all git (main git (System/getProperty "user.dir")))))
                  (catch Throwable _ [])))
   :live-agent? (fn [id]
                  (some? (try ((requiring-resolve 'hive-agent.loop.run-guard/live) id)
                              (catch Throwable _ nil))))
   :now-ms #(System/currentTimeMillis)})

(defn handle-spawn-intents
  "MCP handler for `agent spawn-intents`: the persisted pre-effect intents of
   this host, and with :reconcile the claim/fence report. Read-only: signals
   nothing, kills nothing, adopts nothing."
  [params]
  (let [ports (current-ports)
        rows  (current)
        recon? (boolean (or (true? (:reconcile params))
                            (= "true" (str (:reconcile params)))))]
    {:content [{:type "text"
                :text (pr-str
                       (cond-> {:count (count rows)
                                :intents (vec (vals (sort-by key rows)))
                                :host (or (:host params)
                                          (some-> (first (vals rows)) :host))}
                         recon? (assoc :reconciliation
                                       (reconcile {:intents rows
                                                   :sessions ((:sessions ports))
                                                   :worktrees ((:worktrees ports))
                                                   :ports ports
                                                   :host (:host params)}))))}]}))

;; ── install: the hook that makes the record survive the JVM ─────────────────
;; Defined LAST: it reads the ports and the persistence helpers above.

(defonce ^:private installed* (atom nil))

(defn- host-id
  "This host's ledger identity, the same one the owned-sessions file uses, so
   an intent and a row of one server agree on their host."
  []
  (try (when-let [f (requiring-resolve 'hive-agent.swarm.owned-sessions-effect/host-id)]
         (f))
       (catch Throwable _ nil)))

(defn- attempt-write!
  "Run WRITER for PATH/HOST over INTENTS; answer [ok? error]. The disk is
   reached through the INJECTED writer, so a fault is a port a host can supply
   rather than something a test has to redef. Never throws."
  [writer path host intents]
  (try
    (writer path host intents)
    [true nil]
    (catch Throwable e
      [false (or (.getMessage e) (str (type e)))])))

(defn install!
  "Mount the intents in a host: persist to FILE (default: this host and
   instance's own file) on every change and restore what FILE held for HOST
   (default: the same host-id the ledger uses). Another host's or instance's
   rows are never restored or rewritten.

   Without this call the intents live in memory only, so a JVM that dies
   mid-call takes the record with it, which is the failure this namespace
   exists to prevent. install! is therefore not optional in a host.

   The report is TRUE OF THE MOST RECENT WRITE, not of this call's probe.
   install! probes once through the same path every later change takes, so
   :persisting?, :durable?, :degraded?, :last-write always describe what
   actually happened last: a later failed put flips :degraded? true and a
   later successful put clears it again. Reporting the probe forever was the
   audit's finding 1: true at init, false from the
   second write on, while the host was told it was durable.

   A persistence failure NEVER loses the in-memory record and NEVER throws
   out of the hook: the intent still answers reconcile for this process's
   life, and the file is retried on the next change. The WRITER itself comes
   from the ports ({:persist! (fn [path host intents])}), defaulting to
   persist!. Returns {:installed? :file :host :persisting? :durable?
   :degraded? :last-write :write-failures :rows}."
  ([] (install! {}))
  ([{:keys [file host ports] :or {host ::auto}}]
   (let [host (if (= ::auto host)
                (or (host-id) {:hostname "unknown-host" :instance "default"})
                host)
         path (or file (default-file host))]
     (when ports (set-ports! ports))
     (let [ps     (current-ports)
           now    #(long ((:now-ms ps)))
           writer (or (:persist! ps) persist!)
           ;; ONE path: the probe below and every later change run this, so
           ;; the report cannot drift from what the writes actually did.
           write-and-settle!
           (fn [intents]
             (let [[ok? err] (attempt-write! writer path host intents)]
               (swap! installed* settled-state ok? (now) err (count intents)))
             nil)
           restored (try (load-intents path (now) host) (catch Throwable _ {}))]
       ;; Seed BEFORE any change so a hook that fires early still has a state to
       ;; settle onto; the fields it reports are all derived, never assumed.
       (reset! installed* {:installed? true :file path :host host
                           :persisting? false :durable? false :degraded? true
                           :last-write nil :write-failures 0 :rows 0})
       (when (seq restored) (change! #(merge restored %)))
       (set-on-change! write-and-settle!)
       ;; Probe the write ONCE now, through the same path, and answer what it
       ;; did. A first write that fails reports :degraded? true immediately.
       (write-and-settle! (current))
       @installed*))))

(defn installed
  "What install! most recently settled at, or nil when it was never called:
   in memory only, which means the record dies with this JVM.

   Truthful about the LAST write, not about the install probe. Every change
   settles the whole report through settled-state, so :persisting?, :durable?,
   :degraded?, :last-write describe the most recent attempt: after a
   failed put :degraded? is true and :persisting? false, even though the mount
   was durable at init; a later successful put restores both. :write-failures
   counts the failed attempts for the mount's life, so a report that reads
   durable now still says it was memory-only for a while.

   A caller deciding whether to trust the record across a JVM death must read
   :persisting? (or :degraded?) from HERE, not the install! return value it
   captured at boot \u2014 that answer is only about the probe."
  []
  @installed*)

(defn uninstall!
  "Stop persisting and forget the install marker. The in-memory intents stay
   readable; forgetting them is reset-all!."
  []
  (set-on-change! nil)
  (reset! installed* nil)
  nil)
