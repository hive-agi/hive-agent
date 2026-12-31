;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.orphan-jvm
  "Orphan JVMs: an nREPL or test JVM whose worktree NOTHING alive is using
   becomes ONE :sense/orphan-jvm sense {pid rss-mb cwd owner-guess}, so the
   RAM owner can reap it. This namespace never kills anything: it reports.

   Which JVMs are judged
     A `java` process whose argv runs nrepl.cmdline (an nREPL) or a test
     runner (cognitect.test-runner, kaocha). Anything else (hive-mcp, a
     Keycloak, an LSP) is not a candidate.

   What keeps a JVM (any one is enough; the first that holds is its reason)
     :hive-mcp        it is this process, or it listens on an excluded port
                      (default 7910, the live hive-mcp), or it runs
                      hive-mcp.server.core
     :young           it started less than :min-age-ms ago (default 10 min)
     :no-cwd          its cwd cannot be read: no evidence either way
     :cider-owned     a CIDER session the hive-emacs addon reports, on its
                      port or in its worktree, is owned by a live agent or a
                      coordinator
     :ling-ancestor   the JVM's process ancestor chain reaches the recorded
                      pid of a ling live in the pulse (a test JVM a ling
                      started is its descendant, whatever its cwd)
     :owner-live      the worktree's recorded hive-git owner is live in the
                      pulse
     :coordinator-claim  that recorded owner is a coordinator (a
                      coordinator's liveness cannot be told; unknown is
                      never read as dead)
     :card-branch     the worktree's branch is one the kanban card of a ling
                      live in the pulse names (the card's workspace entries
                      carry :branch)
     :live-ling       a ling live in the pulse (`ss pulse`) has its cwd in
                      the JVM's worktree, or the worktree is named after it
   Otherwise it is :orphan.

   ppid 1 is NOT evidence and is never read: hive nREPLs detach to ppid 1
   while still in use. Liveness comes from the pulse only, so a source that
   just attached waits :min-age-ms (its warm-up) before it judges: an empty
   pulse after a restart is not proof that nobody works.

   Pure      `jvm-kind`, `nrepl-port`, `candidate`, `inside?`, `verdict`,
             `owner-guess`, `judge`, `newly-orphaned`, `orphan-shout`,
             `parse-listeners`, `parse-start-ticks`.
   Ports     IProcessTable: the java processes now and the pids listening
             on given ports (`proc-table` reads /proc, no subprocess).
             ICiderSessions: the CIDER sessions the hive-emacs addon
             publishes (soft-resolved; absent = none). Lings come from
             liveness/ISpawnSource (their cwd, recorded pid and kanban
             card) and a live-agents fn (the pulse); worktree owners and
             branches from git-progress/IWorktreeLister, asked only when a
             candidate is left, and cached; card branches from ICardBranches
             (the working-memory store's entries, soft-resolved), asked only
             while a candidate is still left.
   Boundary  OrphanJvmSource, a collect/IShoutSource like the host pressure
             watch: `attach!` starts a daemon ticker, `tick!` judges and
             pushes one shout per NEWLY orphaned pid (a pid stays reported
             while it stays orphaned; one that recovers and orphans again is
             reported again).

   Config: config.edn [:services :agent :sixth-sense :orphan-jvm]
     {:enabled? true :interval-ms 60000 :min-age-ms 600000
      :exclude-ports [7910]}"
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.git-progress :as git-progress]
            [hive-agent.sixth-sense.liveness :as liveness]
            [taoensso.timbre :as log])
  (:import [java.io File]
           [java.nio.file Files LinkOption Paths]
           [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]))

(def event-type :orphan-jvm)
(def agent-id "host")
(def default-interval-ms 60000)
(def default-min-age-ms 600000)
(def default-exclude-ports #{7910})
(def owners-ttl-ms
  "Longest a worktree-owner listing is reused: listing every repo's
   worktrees costs one git call per repo."
  600000)

;; =============================================================================
;; Pure: reading a process
;; =============================================================================

(defn- blank->nil [s] (when (and (string? s) (not (str/blank? s))) s))

(defn- trim-slash [p] (some-> (blank->nil p) (str/replace #"/+$" "")))

(def test-mains
  "argv entries that mark a test-runner JVM."
  #{"cognitect.test-runner" "kaocha.runner" "kaocha.main" "eftest.runner"})

(defn jvm-kind
  "{:nrepl | :test | nil} for a process `argv`. Pure."
  [argv]
  (let [args (set argv)]
    (cond (or (contains? args "nrepl.cmdline") (contains? args "nrepl.server")) :nrepl
          (some test-mains argv)                                                :test
          :else                                                                 nil)))

(defn nrepl-port
  "The port the argv's --port / -p names, or nil. Pure."
  [argv]
  (some (fn [[k v]] (when (#{"--port" "-p"} k) (some-> v str/trim parse-long)))
        (partition 2 1 argv)))

(defn hive-mcp-main?
  "Does `argv` run the hive-mcp server? Pure."
  [argv]
  (boolean (some #{"hive-mcp.server.core"} argv)))

(defn candidate
  "Process row `p` ({:pid :rss-kb :cwd :argv :started-ms}) with :kind and
   :port when it is an nREPL or test JVM, else nil. Pure."
  [p]
  (when-let [k (jvm-kind (:argv p))]
    (cond-> (assoc p :kind k)
      (nrepl-port (:argv p)) (assoc :port (nrepl-port (:argv p))))))

(defn inside?
  "Is directory `dir` the directory `root` or below it? Pure."
  [root dir]
  (let [r (trim-slash root) d (trim-slash dir)]
    (boolean (and r d (or (= r d) (str/starts-with? d (str r "/")))))))

(defn coordinator?
  "Does `id` name a coordinator? Pure."
  [id]
  (and (string? id) (str/starts-with? id "coordinator")))

;; =============================================================================
;; Pure: the verdict
;; =============================================================================

(defn- session-for
  "The CIDER sessions that serve `jvm`: on its port, or with a project dir in
   its worktree."
  [jvm sessions]
  (filter (fn [s] (or (and (:port jvm) (= (:port jvm) (:port s)))
                      (and (:worktree jvm) (inside? (:worktree jvm) (:project-dir s)))))
          sessions))

(defn- live-or-coordinator? [live-agents id]
  (and (string? id) (or (contains? live-agents id) (coordinator? id))))

(defn- spawns-in [worktree spawns]
  (filter (fn [s] (or (inside? worktree (:cwd s)) (inside? worktree (:worktree s)))) spawns))

(defn named-agent
  "The live agent of LIVE-AGENTS whose id is the last path segment of the
   worktree path WT (`~/PP/hive-wt/<ling-id>`), or nil. A ling registers the
   main checkout as its cwd and works in a worktree named after it, so the cwd
   match alone calls its nREPL an orphan.
   Pure."
  [wt live-agents]
  (let [leaf (some-> (trim-slash wt) (str/split #"/") last)]
    (when (and (string? leaf) (contains? live-agents leaf)) leaf)))

(defn ancestor-pids
  "The pids of `jvm`'s ancestor chain, nearest first, read from `procs`
   ({pid ppid} of the process table). An empty or absent table is no
   ancestry; walking stops at a cycle or a pid the table lacks. Pure."
  [jvm procs]
  (if (map? procs)
    (loop [p    (get procs (:pid jvm))
           seen #{}
           out  []]
      (if (and p (pos? (long p)) (not (contains? seen p)))
        (recur (get procs p) (conj seen p) (conj out p))
        out))
    []))

(defn- live-spawn?
  "Is `s` a spawn of a ling the pulse shows alive? Pure."
  [live-agents s]
  (and (string? (:agent s)) (contains? live-agents (:agent s))))

(defn ling-by-ancestry
  "The live ling of `spawns` whose recorded :pid is on `jvm`'s ancestor chain
   (`ancestor-pids`), or nil. an earlier bug report: a ling
   registers the repo root as its cwd and runs its test JVM from
   `.worktrees/<lane>`, so neither cwd nor the worktree names it, yet the
   test JVM descends from the ling's own process. Pure."
  [jvm {:keys [procs spawns live-agents]}]
  (let [anc (set (ancestor-pids jvm procs))]
    (when (seq anc)
      (some (fn [s] (when (and (live-spawn? live-agents s) (contains? anc (:pid s))) s)) spawns))))

(defn ling-by-card-branch
  "The live ling of `spawns` whose kanban card names the branch `jvm`'s
   worktree is on, or nil. `wt-branches` is {worktree-path branch} and
   `card-branches` is {card-id #{branch}} from the card workspace's entries.
   Pure."
  [jvm {:keys [wt-branches spawns live-agents card-branches]}]
  (let [b (get wt-branches (trim-slash (:worktree jvm)))]
    (when (and (string? b) (seq card-branches))
      (some (fn [s] (when (and (live-spawn? live-agents s)
                               (contains? (get card-branches (:kanban-task-id s) #{}) b))
                      s))
            spawns))))

(defn- process-verdict
  "The kept verdict that needs only the process itself (never the agents), or nil."
  [jvm {:keys [now min-age-ms exclude-pids]}]
  (cond
    (or (contains? exclude-pids (:pid jvm)) (hive-mcp-main? (:argv jvm))) :hive-mcp
    (and (number? (:started-ms jvm)) (< (- now (:started-ms jvm)) min-age-ms)) :young
    (nil? (:worktree jvm)) :no-cwd))

(defn- claim-verdict
  "The kept verdict from who owns `jvm`'s worktree, or nil when nobody does."
  [jvm {:keys [live-agents spawns sessions owners] :as facts}]
  (let [wt    (:worktree jvm)
        owner (get owners wt)]
    (cond
      (some #(live-or-coordinator? live-agents (:agent-id %)) (session-for jvm sessions)) :cider-owned
      (ling-by-ancestry jvm facts) :ling-ancestor
      (and (string? owner) (contains? live-agents owner)) :owner-live
      (coordinator? owner) :coordinator-claim
      (ling-by-card-branch jvm facts) :card-branch
      (some #(contains? live-agents (:agent %)) (spawns-in wt spawns)) :live-ling
      (named-agent wt live-agents) :live-ling)))

(defn verdict
  "Why `jvm` (a `candidate` with :worktree) is kept, or :orphan. `facts`:
     :now :min-age-ms :exclude-pids #{pid}
     :live-agents #{agent-id}   the agents live in the pulse
     :spawns [{:agent :cwd :pid :kanban-task-id}]  the registry's lings
     :sessions [{:port :agent-id :project-dir}]  hive-emacs CIDER sessions
     :owners {worktree-path owner} | nil  hive-git's recorded owners
     :procs {pid ppid}          the process table's ancestry (nil = none)
     :wt-branches {path branch} the worktrees' checked-out branches
     :card-branches {card-id #{branch}}  the branches a kanban card names
   Pure. ppid is not read."
  [jvm facts]
  (or (process-verdict jvm facts)
      (claim-verdict jvm facts)
      :orphan))

(defn owner-guess
  "Who most likely left `jvm` behind: a CIDER session's agent, else the
   worktree's recorded owner, else the latest-spawned registry ling in its
   worktree, else nil. Pure."
  [jvm {:keys [spawns sessions owners] :as facts}]
  (or (some #(blank->nil (:agent-id %)) (session-for jvm sessions))
      (some-> (ling-by-ancestry jvm facts) :agent blank->nil)
      (blank->nil (get owners (:worktree jvm)))
      (named-agent (:worktree jvm) (:live-agents facts))
      (some-> (ling-by-card-branch jvm facts) :agent blank->nil)
      (some->> (spawns-in (:worktree jvm) spawns)
               (filter #(string? (:agent %)))
               (sort-by #(or (:spawned-at %) 0) >)
               first :agent)))

(defn judge
  "Every candidate of `jvms` with its :verdict, the orphans with their
   :owner-guess. Pure."
  [jvms facts]
  (mapv (fn [j] (let [v (verdict j facts)]
                  (cond-> (assoc j :verdict v)
                    (= :orphan v) (assoc :owner-guess (owner-guess j facts)))))
        jvms))

(defn newly-orphaned
  "The orphans of `judged` whose pid is not in `reported`, by pid. Pure."
  [judged reported]
  (->> judged
       (filter #(= :orphan (:verdict %)))
       (remove #(contains? reported (:pid %)))
       (sort-by :pid)
       vec))

(defn rss-mb [kb] (when (number? kb) (long (Math/round (/ (double kb) 1024.0)))))

(defn orphan-text
  "\"orphan-jvm nrepl pid 4242 (2512 MB) in /w/x, owner-guess ling-a, port 7933\". Pure."
  [{:keys [kind pid rss-kb cwd owner-guess port]}]
  (str "orphan-jvm " (some-> kind name) " pid " pid
       " (" (or (rss-mb rss-kb) "?") " MB) in " (or cwd "?")
       ", owner-guess " (or owner-guess "unknown")
       (when port (str ", port " port))))

(defn orphan-shout
  "The shout an orphan is perceived through. Pure."
  [{:keys [pid rss-kb cwd worktree owner-guess kind port] :as o} now]
  {:agent-id   agent-id
   :event-type event-type
   :shout-id   (str "orphan-jvm:" pid "@" (:started-ms o))
   :timestamp  now
   :message    (orphan-text o)
   :data       {:orphan-jvm
                (into {} (remove (comp nil? val))
                      {:pid pid :rss-mb (rss-mb rss-kb) :cwd cwd :worktree worktree
                       :owner-guess (or owner-guess "unknown")
                       :kind kind :port port})}})

;; =============================================================================
;; Pure: /proc texts
;; =============================================================================

(defn parse-listeners
  "{port #{inode}} of the LISTEN sockets (state 0A) on `ports` in the text
   of /proc/net/tcp or tcp6. Pure."
  [text ports]
  (if-not (string? text)
    {}
    (reduce (fn [m line]
              (let [cols (str/split (str/trim line) #"\s+")
                    [_ local _ st] cols
                    port (when-let [hex (some-> local (str/split #":") last)]
                           (try (Long/parseLong hex 16) (catch Exception _ nil)))
                    inode (get cols 9)]
                (if (and (= "0A" st) port (contains? ports port) inode)
                  (update m port (fnil conj #{}) inode)
                  m)))
            {}
            (rest (str/split-lines text)))))

(defn parse-start-ticks
  "Field 22 (starttime, clock ticks since boot) of /proc/<pid>/stat. Pure."
  [stat-text]
  (when (string? stat-text)
    (let [i (str/last-index-of stat-text ")")]
      (when i
        (some-> (get (str/split (str/trim (subs stat-text (inc i))) #"\s+") 19) parse-long)))))

(defn parse-btime
  "Boot time in epoch seconds from the text of /proc/stat. Pure."
  [text]
  (when (string? text) (some-> (re-find #"(?m)^btime\s+(\d+)" text) second parse-long)))

;; =============================================================================
;; Ports
;; =============================================================================

(defprotocol IProcessTable
  (processes [this]
    "Every java process now as [{:pid :ppid :rss-kb :cwd :argv :started-ms}]
     (:cwd nil when unreadable), or nil when the table cannot be read.")
  (listener-pids [this ports]
    "The set of pids listening on any of `ports`, or nil when unknown.")
  (parent-map [this]
    "The java processes' ancestry as {pid ppid} (the whole table, so an
     ancestor need not itself be a java process we listed), or nil when it
     cannot be read."))

(defprotocol ICiderSessions
  (sessions [this]
    "The CIDER sessions now as [{:name :port :agent-id :project-dir :status}],
     or nil when they cannot be read."))

(defprotocol ICardBranches
  (card-branches [this card-ids]
    "The branches each kanban card of `card-ids` names, as {card-id #{branch}},
     or nil when they cannot be read."))

(defn- slurp-quiet
  "The text of `path`, or nil. Files/readAllBytes, not slurp: on this host's
   JDK a stream read of a /proc file fails with \"Invalid argument\"."
  [path]
  (try (String. (Files/readAllBytes (Paths/get (str path) (make-array String 0))) "UTF-8")
       (catch Throwable _unreadable nil)))

(defn- read-link [path]
  (try (str (Files/readSymbolicLink (Paths/get (str path) (make-array String 0))))
       (catch Throwable _ nil)))

(def clock-ticks-per-s 100)

(defrecord ProcTable [root]
  IProcessTable
  (processes [_]
    (let [dirs (.listFiles (File. (str root)))]
      (when dirs
        (let [btime (parse-btime (slurp-quiet (str root "/stat")))]
          (into []
                (keep (fn [^File d]
                        (let [n (.getName d)]
                          (when (re-matches #"\d+" n)
                            (let [base (str root "/" n)]
                              (when (= "java" (some-> (slurp-quiet (str base "/comm")) str/trim))
                                (let [status (slurp-quiet (str base "/status"))
                                      kb     (fn [f] (some-> (re-find (re-pattern (str "(?m)^" f ":\\s+(\\d+)")) (str status))
                                                             second parse-long))
                                      ticks  (parse-start-ticks (slurp-quiet (str base "/stat")))]
                                  {:pid        (parse-long n)
                                   :ppid       (kb "PPid")
                                   :rss-kb     (kb "VmRSS")
                                   :cwd        (read-link (str base "/cwd"))
                                   :argv       (some-> (slurp-quiet (str base "/cmdline")) (str/split #"\u0000") vec)
                                   :started-ms (when (and btime ticks)
                                                 (+ (* 1000 btime) (quot (* 1000 ticks) clock-ticks-per-s)))})))))))
                dirs)))))
  (listener-pids [this ports]
    (let [ports  (set ports)
          inodes (into #{} (mapcat val)
                       (merge-with into
                                   (parse-listeners (slurp-quiet (str root "/net/tcp")) ports)
                                   (parse-listeners (slurp-quiet (str root "/net/tcp6")) ports)))]
      (if (empty? inodes)
        #{}
        (into #{}
              (keep (fn [{:keys [pid]}]
                      (let [fds (.listFiles (File. (str root "/" pid "/fd")))]
                        (when (some (fn [^File f]
                                      (when-let [l (read-link (.getPath f))]
                                        (some-> (re-find #"^socket:\[(\d+)\]$" l) second inodes)))
                                    fds)
                          pid))))
              (processes this)))))
  (parent-map [_]
    (let [dirs (.listFiles (File. (str root)))]
      (when dirs
        (into {}
              (keep (fn [^File d]
                      (let [n (.getName d)]
                        (when (re-matches #"\d+" n)
                          (let [st (slurp-quiet (str root "/" n "/status"))
                                pp (some-> (re-find #"(?m)^PPid:\s+(\d+)" (str st)) second parse-long)]
                            (when pp [(parse-long n) pp]))))))
              dirs)))))

(defn proc-table
  "The /proc adapter. No subprocess: file reads only."
  ([] (proc-table "/proc"))
  ([root] (->ProcTable root)))

(defn- soft [sym] (try (requiring-resolve sym) (catch Throwable _absent nil)))

(defrecord HiveEmacsSessions []
  ICiderSessions
  (sessions [_]
    (when-let [read-registry (soft 'hive-emacs.cider.spawn/read-registry)]
      (try (vec (vals (read-registry)))
           (catch Throwable t (log/debug t "[sixth-sense] cider registry unreadable") nil)))))

(defn hive-emacs-sessions [] (->HiveEmacsSessions))

(defrecord WorkingMemoryCardBranches []
  ICardBranches
  (card-branches [_ card-ids]
    (when-let [get-store (soft 'hive-spi.working-memory.registry/get-store)]
      (try
        (let [store (get-store)
              delta (soft 'hive-spi.working-memory.ports/delta-since*)]
          (when (and store delta)
            (into {}
                  (keep (fn [id]
                          (let [bs (into #{} (comp (keep :branch) (keep blank->nil))
                                         (:entries (delta store id nil)))]
                            (when (seq bs) [id bs]))))
                  card-ids)))
        (catch Throwable t
          (log/debug t "[sixth-sense] card branches unreadable")
          nil)))))

(defn card-branches-source
  "The working-memory adapter: each card's workspace entries' :branch."
  []
  (->WorkingMemoryCardBranches))

(defn worktree-root
  "The nearest directory at or above `dir` holding a .git entry, else `dir`
   itself. Reads the file system."
  [dir]
  (when-let [d (trim-slash dir)]
    (loop [^File f (File. d)]
      (cond (nil? f) d
            (.exists (File. f ".git")) (.getPath f)
            :else (recur (.getParentFile f))))))

(defn pulse-live-agents
  "The agents the process sensorium's pulse shows alive now (soft: a set,
   empty off-host)."
  []
  (try (let [sens  (requiring-resolve 'hive-agent.sixth-sense.state/default-sensorium)
             beats (requiring-resolve 'hive-agent.sixth-sense.state/beats)]
         (into #{} (keep #(get % "agent")) (beats (sens) {})))
       (catch Throwable t (log/debug t "[sixth-sense] pulse unreadable") #{})))

;; =============================================================================
;; Config
;; =============================================================================

(defn- positive-long [v]
  (cond (and (integer? v) (pos? v)) (long v)
        (string? v) (let [n (parse-long (str/trim v))] (when (and n (pos? n)) n))
        :else nil))

(defn read-config
  "{:enabled? :interval-ms :min-age-ms :exclude-ports} from the raw config
   map `m` (nil = none), defaults filled. Enabled unless :enabled? is false.
   Pure."
  [m]
  {:enabled?      (not (false? (:enabled? m)))
   :interval-ms   (or (positive-long (:interval-ms m)) default-interval-ms)
   :min-age-ms    (or (positive-long (:min-age-ms m)) default-min-age-ms)
   :exclude-ports (if (sequential? (:exclude-ports m))
                    (into #{} (keep positive-long) (:exclude-ports m))
                    default-exclude-ports)})

(defn configured
  "`read-config` of config.edn [:services :agent :sixth-sense :orphan-jvm]."
  []
  (read-config
   (try (when-let [getter (soft 'hive-mcp.config.core/get-in-config)]
          (let [m (getter [:services :agent :sixth-sense :orphan-jvm])] (when (map? m) m)))
        (catch Throwable _no-host-config nil))))

;; =============================================================================
;; Boundary: the source
;; =============================================================================

(defn- cached-worktrees!
  "{:owners {worktree-path owner} :branches {worktree-path branch}} through
   `lister`, reused for `owners-ttl-ms`."
  [{:keys [lister root owners*]} now]
  (let [{:keys [at owners branches]} @owners*]
    (if (and at (< (- now at) owners-ttl-ms))
      {:owners owners :branches branches}
      (let [wts (try (git-progress/list-worktrees lister {:root root})
                     (catch Throwable t (log/debug t "[sixth-sense] worktree owners unreadable") nil))
            owners   (into {} (keep (fn [w] (let [p (trim-slash (git-progress/wt w :path))
                                                   o (blank->nil (git-progress/wt w :owner))]
                                               (when (and p o) [p o]))))
                         wts)
            branches (into {} (keep (fn [w] (let [p (trim-slash (git-progress/wt w :path))
                                                   b (blank->nil (git-progress/wt w :branch))]
                                               (when (and p b) [p b]))))
                         wts)]
        (when (some? wts) (reset! owners* {:at now :owners owners :branches branches}))
        {:owners owners :branches branches}))))

(defn- orphaned?
  "Is any judged JVM of `judged` still an orphan? Pure."
  [judged]
  (boolean (some #(= :orphan (:verdict %)) judged)))

(defn- base-facts
  "The facts of one tick that need no git or store read: the process-only
   facts and the agents (pulse, registry spawns, CIDER sessions)."
  [{:keys [table cider spawn-source live-agents-fn min-age-ms exclude-ports]} now]
  (let [listen (or (when (seq exclude-ports) (listener-pids table exclude-ports)) #{})]
    {:now now :min-age-ms min-age-ms
     :exclude-pids (conj (set listen) (.pid (java.lang.ProcessHandle/current)))
     :live-agents (or (live-agents-fn) #{})
     :spawns (or (some-> spawn-source liveness/spawns) [])
     :sessions (or (some-> cider sessions) [])
     :procs (try (parent-map table) (catch Throwable _unreadable-ancestry-is-none nil))}))

(defn- judge-with-worktrees
  "`judged` again with the worktrees' recorded owners and branches, asked only
   while a JVM is still orphaned (a git call per repo). Answers [facts judged]."
  [{:keys [lister] :as src} jvms facts judged]
  (if-let [wts (when (and lister (orphaned? judged)) (cached-worktrees! src (:now facts)))]
    (let [f (assoc facts :owners (:owners wts) :wt-branches (:branches wts))]
      [f (judge jvms f)])
    [facts judged]))

(defn- live-card-ids
  "The kanban card ids of the spawns the pulse shows alive. Pure."
  [{:keys [live-agents spawns]}]
  (into #{} (comp (filter #(contains? live-agents (:agent %)))
                  (keep :kanban-task-id)
                  (filter string?))
        spawns))

(defn- judge-with-card-branches
  "`judged` again with the branches live lings' cards name, asked only while a
   JVM is still orphaned (a working-memory store read). An unreadable store
   leaves `judged` as it is."
  [src jvms facts judged]
  (let [cb-src (:card-branches src)
        ids    (when (and cb-src (orphaned? judged)) (live-card-ids facts))
        cb     (when (seq ids)
                 (try (card-branches cb-src ids)
                      (catch Throwable t
                        (log/debug t "[sixth-sense] card branches unreadable")
                        nil)))]
    (if (seq cb) (judge jvms (assoc facts :card-branches cb)) judged)))

(defn- judge-tick
  "Every candidate JVM of `procs` judged: process and agent facts first, then
   worktree owners and branches, then card branches, each pass only while an
   orphan is left."
  [{:keys [root-fn] :as src} procs now]
  (let [jvms        (into [] (comp (keep candidate)
                                   (map #(assoc % :worktree (some-> (:cwd %) root-fn))))
                          procs)
        facts       (base-facts src now)
        [facts2 j2] (judge-with-worktrees src jvms facts (judge jvms facts))]
    (judge-with-card-branches src jvms facts2 j2)))

(defn- report!
  "Push one shout per newly orphaned JVM of `judged` into the sink, remember
   the orphaned pids, and answer the shouts."
  [{:keys [reported* sink*]} judged now]
  (let [fresh  (newly-orphaned judged @reported*)
        shouts (mapv #(orphan-shout % now) fresh)]
    (reset! reported* (into #{} (comp (filter #(= :orphan (:verdict %))) (map :pid)) judged))
    (doseq [o fresh] (log/info "[sixth-sense]" (orphan-text o)))
    (when-let [sink @sink*] (doseq [s shouts] (sink s)))
    shouts))

(defn tick!
  "One judgement: read the java processes, judge the nREPL and test JVMs,
   push one shout per newly orphaned pid into the sink. Before the warm-up
   (:min-age-ms since attach) and when the table is unreadable nothing is
   judged. Returns the shouts pushed."
  [{:keys [table clock min-age-ms attached-at*] :as src}]
  (let [now (clock)]
    (if (and @attached-at* (< (- now @attached-at*) min-age-ms))
      []
      (if-let [procs (processes table)]
        (report! src (judge-tick src procs now) now)
        []))))

(defn- start-ticker! [source interval-ms]
  (let [ex (Executors/newSingleThreadScheduledExecutor
            (reify ThreadFactory
              (newThread [_ r] (doto (Thread. ^Runnable r "sixth-sense-orphan-jvm") (.setDaemon true)))))]
    (.scheduleWithFixedDelay ex
                             ^Runnable (fn [] (try (tick! source)
                                                   (catch Throwable t
                                                     (log/warn t "[sixth-sense] orphan jvm tick failed"))))
                             (long interval-ms) (long interval-ms) TimeUnit/MILLISECONDS)
    ex))

(defrecord OrphanJvmSource [table cider spawn-source live-agents-fn lister card-branches root root-fn clock
                            interval-ms min-age-ms exclude-ports
                            attached-at* reported* owners* sink* ticker*]
  collect/IShoutSource
  (attach! [this sink]
    (when-not @sink*
      (reset! sink* sink)
      (reset! attached-at* (clock))
      (when (and interval-ms (pos? interval-ms))
        (reset! ticker* (start-ticker! this interval-ms)))
      (log/info "[sixth-sense] orphan jvm watch started" {:interval-ms interval-ms :min-age-ms min-age-ms}))
    this)
  (detach! [this]
    (when-let [^ScheduledExecutorService ex @ticker*]
      (.shutdownNow ex)
      (reset! ticker* nil))
    (reset! sink* nil)
    this)
  collect/IAttachReport
  (source-id [_] :orphan-jvm)
  (attached? [_] (some? @sink*)))

(defn- given-or
  "`opts`' value at `k` when the key is present (nil included: an explicit
   nil turns the port off), else `(default-fn)`."
  [opts k default-fn]
  (if (contains? opts k) (get opts k) (default-fn)))

(defn orphan-jvm-source
  "An orphan JVM watch. Options (all optional): :table (IProcessTable,
   default /proc), :cider (ICiderSessions, default hive-emacs; nil = none),
   :spawn-source (liveness/ISpawnSource), :live-agents-fn (0-arity -> set,
   default the pulse), :lister (git-progress/IWorktreeLister; nil = no owner
   records), :card-branches (ICardBranches; nil = no card branches),
   :root, :root-fn (cwd -> worktree), :clock, :interval-ms (nil or
   0 = no ticker), :min-age-ms (also the warm-up), :exclude-ports."
  ([] (let [c (configured)] (orphan-jvm-source (select-keys c [:interval-ms :min-age-ms :exclude-ports]))))
  ([opts]
   (map->OrphanJvmSource
    {:table          (or (:table opts) (proc-table))
     :cider          (given-or opts :cider hive-emacs-sessions)
     :spawn-source   (given-or opts :spawn-source liveness/registry-spawn-source)
     :live-agents-fn (or (:live-agents-fn opts) pulse-live-agents)
     :lister         (given-or opts :lister git-progress/hive-git-lister)
     :card-branches  (given-or opts :card-branches card-branches-source)
     :root           (or (:root opts) git-progress/default-root)
     :root-fn        (or (:root-fn opts) worktree-root)
     :clock          (or (:clock opts) #(System/currentTimeMillis))
     :interval-ms    (given-or opts :interval-ms (constantly default-interval-ms))
     :min-age-ms     (or (:min-age-ms opts) default-min-age-ms)
     :exclude-ports  (set (or (:exclude-ports opts) default-exclude-ports))
     :attached-at*   (atom nil)
     :reported*      (atom #{})
     :owners*        (atom nil)
     :sink*          (atom nil)
     :ticker*        (atom nil)})))

(defn configured-sources
  "[the orphan JVM watch] unless config.edn disables it, else []."
  ([] (configured-sources (configured)))
  ([{:keys [enabled?] :as c}]
   (if enabled? [(orphan-jvm-source (select-keys c [:interval-ms :min-age-ms :exclude-ports]))] [])))
