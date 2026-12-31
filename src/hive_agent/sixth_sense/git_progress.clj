;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.git-progress
  "Git progress: a worktree whose branch head moved becomes ONE :sense/commit
   sense naming the repo, branch, short sha and subject, attributed to the
   ling that owns (or works in) the worktree.

   Pure      `heads`, `changed`, `attribute`, `commit-senses`,
             `commit-shout`. A worktree is the map hive-git's
             `ship worktree list all=true` answers (#:worktree{:repo :path
             :branch :head :owner ...}; bare keys are read too). The first
             poll only seeds: with no previous heads there is nothing to
             compare, so no sense.
   Ports     IWorktreeLister: every worktree of the fleet now. ICommitInfo:
             the subject of one commit. The live adapters reach hive-git by
             soft resolution (`requiring-resolve`); hive-agent never requires
             hive-git or hive-mcp at load time, and an absent hive-git lists
             nothing. Attribution reads the swarm registry through
             liveness/ISpawnSource.
   Boundary  GitProgressSource, a collect/IShoutSource: `attach!` starts a
             daemon ticker, `tick!` polls, promotes, and pushes one shout per
             sense into the sink (the same path liveness takes), `detach!`
             stops it.

   Config: config.edn [:services :agent :sixth-sense :git]
     {:enabled? false        ; opt-in: nothing is polled until true
      :interval-ms 30000     ; poll period
      :root \"~/PP/hive\"}    ; workspace whose repos are listed
   :sense/commit is an OPT-IN class (core/opt-in-classes): a receptor that
   names no classes does not admit it, so existing `ss drain` consumers see
   no new senses; name it (`ss drain classes=[\"commit\"]`) to hear it."
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.liveness :as liveness]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit]))

(def event-type :commit)
(def default-interval-ms 30000)
(def default-root (str (System/getProperty "user.home") "/PP/hive"))

;; =============================================================================
;; Pure: worktree reading
;; =============================================================================

(defn wt
  "Field `k` of worktree `w`, namespaced (:worktree/k) or bare. Pure."
  [w k]
  (let [v (get w (keyword "worktree" (name k)))]
    (if (some? v) v (get w (keyword (name k))))))

(defn- blank->nil [s] (when (and (string? s) (not (str/blank? s))) s))

(defn- trim-slash [p] (some-> (blank->nil p) (str/replace #"/+$" "")))

(defn heads
  "{path head} of the worktrees that have both. Pure."
  [worktrees]
  (into {} (keep (fn [w] (let [p (trim-slash (wt w :path)) h (blank->nil (wt w :head))]
                           (when (and p h) [p h]))))
        worktrees))

(defn changed
  "The worktrees of `cur` whose head differs from `prev-heads` (a new path
   counts), ordered by [repo path]. A nil `prev-heads` is the first poll:
   nothing changed. Pure."
  [prev-heads cur]
  (if (nil? prev-heads)
    []
    (->> cur
         (filter (fn [w] (let [p (trim-slash (wt w :path)) h (blank->nil (wt w :head))]
                           (and p h (not= h (get prev-heads p))))))
         (sort-by (juxt #(str (wt % :repo)) #(str (trim-slash (wt % :path)))))
         vec)))

(defn- inside?
  "Is directory `dir` the worktree `path` or below it? Pure."
  [path dir]
  (let [d (trim-slash dir)]
    (boolean (and path d (or (= path d) (str/starts-with? d (str path "/")))))))

(defn attribute
  "{:agent :parent} for worktree `w`: its recorded :owner first, else the
   first ling of `registry` ([{:agent :parent :cwd :worktree}], sorted by
   agent) whose cwd or kanban worktree is that path or inside it, else
   {:agent nil :parent nil}. An owner's parent is read from its registry
   entry. Pure."
  [w registry]
  (let [path  (trim-slash (wt w :path))
        reg   (sort-by #(str (:agent %)) (filter #(string? (:agent %)) registry))
        owner (blank->nil (wt w :owner))]
    (if owner
      {:agent owner :parent (some #(when (= owner (:agent %)) (:parent %)) reg)}
      (if-let [e (some #(when (or (inside? path (:cwd %)) (inside? path (:worktree %))) %) reg)]
        {:agent (:agent e) :parent (:parent e)}
        {:agent nil :parent nil}))))

(defn short-sha [h] (when (string? h) (subs h 0 (min 7 (count h)))))

(defn repo-name
  "The repository's directory name. Pure."
  [repo]
  (some-> (trim-slash repo) (str/split #"/") last))

(defn commit-senses
  "The commit senses between two polls. `prev-heads` {path head} (nil = first
   poll, which only seeds), `cur` the worktrees now, each optionally carrying
   :worktree/subject, `registry` the lings ([{:agent :parent :cwd
   :worktree}]). One sense per worktree whose head moved or which is new
   (:prev-head nil); a removed worktree yields nothing. Ordered by [repo
   path]. Pure.
   -> [{:class :commit :agent :parent :project :text :detail {:repo :branch
        :head :prev-head :path}}]"
  [prev-heads cur registry]
  (mapv (fn [w]
          (let [path   (trim-slash (wt w :path))
                head   (wt w :head)
                branch (or (blank->nil (wt w :branch)) "(detached)")
                {:keys [agent parent]} (attribute w registry)]
            {:class   :commit
             :agent   agent
             :parent  parent
             :project (repo-name (wt w :repo))
             :text    (str/trim (str branch " " (short-sha head) " " (or (wt w :subject) "")))
             :detail  {:repo (wt w :repo) :branch (blank->nil (wt w :branch)) :head head
                       :prev-head (get prev-heads path) :path path}}))
        (changed prev-heads cur)))

(defn commit-shout
  "The shout a commit sense is perceived through (event type :commit). An
   unattributed commit speaks as \"unknown\". Pure."
  [{:keys [agent parent project text detail]} now]
  {:agent-id   (or agent "unknown")
   :event-type event-type
   :shout-id   (str "commit:" (:path detail) "@" (:head detail))
   :parent-id  parent
   :project-id project
   :timestamp  now
   :message    text
   :data       {:commit (into {} (remove (comp nil? val)) detail)}})

;; =============================================================================
;; Ports
;; =============================================================================

(defprotocol IWorktreeLister
  (list-worktrees [this opts]
    "Every worktree now, as hive-git's worktree maps, or nil when they could
     not be listed. `opts` {:root workspace-dir}."))

(defprotocol ICommitInfo
  (subject [this repo head]
    "The subject line of commit `head` in `repo`, or nil."))

(defn- soft [sym] (try (requiring-resolve sym) (catch Throwable _absent nil)))

(defrecord HiveGitLister [timeout-ms]
  IWorktreeLister
  (list-worktrees [_ {:keys [root]}]
    (let [discover (soft 'hive-git.sweep/discover)
          all      (soft 'hive-git.worktree/all-worktrees)
          ->cli    (soft 'hive-git.adapter.cli/->cli)]
      (when (and discover all ->cli)
        (let [git (->cli {:timeout-ms timeout-ms})]
          (into []
                (comp (mapcat (fn [repo]
                                (try (map #(assoc % :worktree/repo repo) (all git repo))
                                     (catch Throwable t
                                       (log/debug t "[sixth-sense] worktree list failed" repo)
                                       nil))))
                      (remove #(or (wt % :prunable?) (wt % :bare?))))
                (discover (or root default-root))))))))

(defrecord HiveGitCommitInfo [timeout-ms]
  ICommitInfo
  (subject [_ repo head]
    (let [log-commits (soft 'hive-git.port/log-commits)
          ->cli       (soft 'hive-git.adapter.cli/->cli)]
      (when (and log-commits ->cli repo head)
        (try (:subject (first (log-commits (->cli {:timeout-ms timeout-ms}) repo head [] 1)))
             (catch Throwable _ nil))))))

(defn hive-git-lister ([] (hive-git-lister 30000)) ([ms] (->HiveGitLister ms)))
(defn hive-git-commit-info ([] (hive-git-commit-info 30000)) ([ms] (->HiveGitCommitInfo ms)))

;; =============================================================================
;; Config
;; =============================================================================

(defn- positive-long [v]
  (cond (and (integer? v) (pos? v)) (long v)
        (string? v) (let [n (parse-long (str/trim v))] (when (and n (pos? n)) n))
        :else nil))

(defn read-config
  "{:enabled? :interval-ms :root} from the raw config map `m` (nil = none),
   defaults filled. Pure."
  [m]
  {:enabled?    (true? (:enabled? m))
   :interval-ms (or (positive-long (:interval-ms m)) default-interval-ms)
   :root        (or (blank->nil (:root m)) default-root)})

(defn configured
  "`read-config` of config.edn [:services :agent :sixth-sense :git]."
  []
  (read-config
   (try (when-let [getter (soft 'hive-mcp.config.core/get-in-config)]
          (let [m (getter [:services :agent :sixth-sense :git])] (when (map? m) m)))
        (catch Throwable _no-host-config nil))))

;; =============================================================================
;; Boundary: the source
;; =============================================================================

(defn- with-subjects
  "`changed-wts` with :worktree/subject read through `info`."
  [info changed-wts]
  (mapv (fn [w] (if-let [s (when info
                             (try (subject info (wt w :repo) (wt w :head))
                                  (catch Throwable _ nil)))]
                  (assoc w :worktree/subject s)
                  w))
        changed-wts))

(defn tick!
  "One poll: list worktrees, read subjects of the moved heads only, push one
   commit shout per sense into the sink, remember the heads. An unlistable
   fleet changes nothing. Returns the shouts pushed."
  [{:keys [lister info spawn-source clock root heads* sink*]}]
  (if-let [cur (list-worktrees lister {:root root})]
    (let [prev   @heads*
          moved  (set (map #(trim-slash (wt % :path)) (changed prev cur)))
          cur    (if (seq moved)
                   (let [enriched (into {} (map (juxt #(trim-slash (wt % :path)) identity))
                                        (with-subjects info (filter #(moved (trim-slash (wt % :path))) cur)))]
                     (mapv #(get enriched (trim-slash (wt % :path)) %) cur))
                   cur)
          reg    (when (seq moved) (or (some-> spawn-source liveness/spawns) []))
          now    (clock)
          shouts (mapv #(commit-shout % now) (commit-senses prev cur reg))]
      (reset! heads* (heads cur))
      (when-let [sink @sink*] (doseq [s shouts] (sink s)))
      shouts)
    []))

(defn- start-ticker! [source interval-ms]
  (let [ex (Executors/newSingleThreadScheduledExecutor
            (reify ThreadFactory
              (newThread [_ r] (doto (Thread. ^Runnable r "sixth-sense-git-progress") (.setDaemon true)))))]
    (.scheduleWithFixedDelay ex
                             ^Runnable (fn [] (try (tick! source)
                                                   (catch Throwable t
                                                     (log/warn t "[sixth-sense] git progress tick failed"))))
                             0 (long interval-ms) TimeUnit/MILLISECONDS)
    ex))

(defrecord GitProgressSource [lister info spawn-source clock root interval-ms heads* sink* ticker*]
  collect/IShoutSource
  (attach! [this sink]
    (when-not @sink*
      (reset! sink* sink)
      (when (and interval-ms (pos? interval-ms))
        (reset! ticker* (start-ticker! this interval-ms)))
      (log/info "[sixth-sense] git progress watch started" {:interval-ms interval-ms :root root}))
    this)
  (detach! [this]
    (when-let [^ScheduledExecutorService ex @ticker*]
      (.shutdownNow ex)
      (reset! ticker* nil))
    (reset! sink* nil)
    this)
  collect/IAttachReport
  (source-id [_] :git-progress)
  (attached? [_] (some? @sink*)))

(defn git-progress-source
  "A commit watch. Options (all optional): :lister (IWorktreeLister),
   :info (ICommitInfo, nil = no subjects), :spawn-source
   (liveness/ISpawnSource, nil = owner attribution only), :clock, :root,
   :interval-ms (nil or 0 = no ticker; the caller drives `tick!`)."
  ([] (git-progress-source (let [c (configured)] {:root (:root c) :interval-ms (:interval-ms c)})))
  ([opts]
   (->GitProgressSource (or (:lister opts) (hive-git-lister))
                        (if (contains? opts :info) (:info opts) (hive-git-commit-info))
                        (if (contains? opts :spawn-source) (:spawn-source opts) (liveness/registry-spawn-source))
                        (or (:clock opts) #(System/currentTimeMillis))
                        (or (:root opts) default-root)
                        (if (contains? opts :interval-ms) (:interval-ms opts) default-interval-ms)
                        (atom nil) (atom nil) (atom nil))))

(defn configured-sources
  "[the git progress source] when config.edn enables it, else []."
  ([] (configured-sources (configured)))
  ([{:keys [enabled? root interval-ms]}]
   (if enabled? [(git-progress-source {:root root :interval-ms interval-ms})] [])))
