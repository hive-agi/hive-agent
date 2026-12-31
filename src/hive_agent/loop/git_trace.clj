;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.git-trace
  "Which work trees a shell command committed in, told by git and not by the
   words of the command.

   Every git process that inherits `env` appends to one trace file (trace2) the
   work tree it ran in and when it began and ended. What it did to the HEAD of
   that tree stands in the reflog (`head-moved`). How the shell got there, which
   verb committed and how the script ended make no difference.

   A git that does not inherit the environment (env -i, a sandbox, a server that
   was running already) leaves no trace. Its commit still shows in the reflog,
   without a word on who made it: `moved-since`."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.time Instant LocalDateTime ZoneOffset]
           [java.time.format DateTimeFormatter]))

(defn env
  "The environment that makes git append its trace to `file`. Pure."
  [file]
  {"GIT_TRACE2_EVENT"       (str file)
   "GIT_TRACE2_EVENT_BRIEF" "1"
   "GIT_TRACE2_ENV_VARS"    "GIT_DIR"})

;; =============================================================================
;; The trace: processes
;; =============================================================================

(def ^:private sid-time (DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss.SSSSSS'Z'"))

(defn- began-at
  "Epoch ms at which the process named by the session id `sid` began. Pure."
  [sid]
  (-> (LocalDateTime/parse (first (str/split sid #"-")) sid-time)
      (.toInstant ZoneOffset/UTC)
      .toEpochMilli))

(defn- event
  "The trace event of `line` when it is one `processes` reads, else nil."
  [line]
  (when (some #(str/includes? line %) ["\"def_repo\"" "\"def_param\"" "\"atexit\""])
    (try (json/read-str line :key-fn keyword)
         (catch Exception _half-written nil))))

(defn processes
  "The git processes of the trace `lines`, one {:worktree :git-dir :from :to} for
   each repository a process opened. :git-dir is the GIT_DIR it was given, nil
   without one. A process that another git started counts from the start of the
   first one to its end; :to is nil while that still runs. Pure."
  [lines]
  (let [events (vec (keep event lines))
        root   #(first (str/split (:sid %) #"/"))
        of     (fn [kind value] (into {} (for [e events :when (= kind (:event e))] [(:sid e) (value e)])))
        ended  (of "atexit" #(.toEpochMilli (Instant/parse (:time %))))
        given  (of "def_param" #(when (= "GIT_DIR" (:param %)) (:value %)))]
    (vec (distinct (for [{:keys [sid worktree repo] :as e} events :when worktree]
                     {:worktree worktree
                      :git-dir  (when (= 1 repo) (get given sid))
                      :from     (began-at (root e))
                      :to       (get ended (root e))})))))

;; =============================================================================
;; Repositories on disk
;; =============================================================================

(defn- in-dir ^File [dir path]
  (let [f (io/file path)] (if (.isAbsolute f) f (io/file dir path))))

(defn- pointed
  "The path that `file`, one line of git's own, names; nil without the file."
  [^File file]
  (when (.isFile file)
    (in-dir (.getParentFile file) (str/trim (str/replace-first (slurp file) "gitdir:" "")))))

(defn- git-dir-at
  "The git directory that `path` is or, as the .git file of a linked work tree,
   names; nil when it is neither."
  [^File path]
  (let [^File dir (if (.isDirectory path) path (pointed path))]
    (when (and dir (.isFile (io/file dir "HEAD"))) (.getCanonicalFile dir))))

(defn git-dir-above
  "The git directory of the work tree that holds the directory `dir`, or nil."
  [dir]
  (some #(git-dir-at (io/file % ".git"))
        (take-while some? (iterate #(.getParentFile ^File %) (.getAbsoluteFile (io/file dir))))))

(defn- tree-of
  "The top of the work tree whose git directory is `git-dir`; `otherwise` when
   the directory does not say."
  [^File git-dir otherwise]
  (let [^File back (or (pointed (io/file git-dir "gitdir"))
                       (when (= ".git" (.getName git-dir)) git-dir))]
    (some-> (if back (.getParentFile back) otherwise) io/file .getCanonicalPath)))

(defn- family
  "The git directories of all work trees of the repository `git-dir` is in."
  [git-dir]
  (let [^File common (.getCanonicalFile ^File (or (pointed (io/file git-dir "commondir")) git-dir))]
    (cons common (filter #(.isDirectory ^File %) (.listFiles (io/file common "worktrees"))))))

(defn- head-log ^File [git-dir]
  (io/file git-dir "logs" "HEAD"))

(defn head-sizes
  "Byte lengths of HEAD reflogs for the known repositories and linked trees."
  [dirs]
  (into {} (map (fn [dir] [dir (.length (head-log dir))]))
        (distinct (mapcat family dirs))))

;; =============================================================================
;; The reflog of a tree's HEAD
;; =============================================================================

(defn moves-only?
  "Whether the reflog `message` is of a HEAD that moved to a commit which was
   there already. Any message not known to be one counts as a new commit. Pure."
  [message]
  (let [[action what] (str/split message #": " 2)]
    (boolean (and (not (str/starts-with? action "commit"))
                  (or (#{"checkout" "reset" "clone"} action)
                      (some #(str/ends-with? action %) ["(start)" "(finish)" "(abort)"])
                      (= "Fast-forward" what))))))

(def ^:private clock-tick-ms 20)

(defn- appended-messages [log offset]
  (with-open [input (java.io.FileInputStream. ^File log)]
    (let [channel (.getChannel input)]
      (when (< (or offset 0) (.size channel))
        (.position channel (or offset 0))
        (let [lines (str/split-lines (slurp input :encoding "UTF-8"))
              selected (if (some? offset) lines (take-last 1 lines))]
          (map #(or (second (str/split % #"\t" 2)) "") selected))))))

(defn- head-moved
  "Classify the appended bytes once per reflog. The file clock must agree with
   at least one traced visit (not the committer's freely settable date). With
   no baseline, use the last entry only, not the rest of an unknown history."
  [git-dir offset visits]
  (let [log (head-log git-dir)
        written (.lastModified log)]
    (cond
      (not (.isFile log)) :move
      (some (fn [{:keys [from to]}]
              (<= (- from clock-tick-ms) written (+ to clock-tick-ms)))
            visits)
      (let [messages (appended-messages log offset)]
        (cond (not-every? moves-only? messages) :commit
              (seq messages) :move)))))

(defn- offset-of
  "A linked tree of a known repository that was absent at snapshot starts at
   zero; the reflog of a previously unknown repository has no such baseline."
  [sizes dir]
  (or (get sizes dir)
      (when-let [common (pointed (io/file dir "commondir"))]
        (when (contains? sizes (.getCanonicalFile ^File common)) 0))))

;; =============================================================================
;; Questions
;; =============================================================================

(defn read-trace
  "What trace `file` says at `now`, given the pre-call reflog `sizes`.
   A traced tree that cannot be placed on disk leaves :unplaced? true."
  [file now sizes]
  (with-open [in (io/reader file)]
    (let [opened (for [{:keys [worktree git-dir from to]} (processes (line-seq in))]
                   {:dir (when (.isDirectory (io/file worktree))
                           (if git-dir
                             (git-dir-at (in-dir worktree git-dir))
                             (git-dir-above worktree)))
                    :worktree worktree :from from :to (or to now)})
          by-dir (group-by :dir opened)
          found  (for [[dir visits] (dissoc by-dir nil)]
                   [(head-moved dir (offset-of sizes dir) visits)
                    (tree-of dir (:worktree (first visits)))])
          by-did (group-by first found)]
      {:committed (into #{} (keep second) (get by-did :commit))
       :moved (into #{} (keep second) (get by-did :move))
       :git-dirs (disj (set (keys by-dir)) nil)
       :unplaced? (contains? by-dir nil)})))

(defn moved-since
  "Work trees whose HEAD reflog grew during the call, whoever wrote it."
  [git-dirs sizes from to]
  (into #{}
        (comp (mapcat family) (distinct)
              (filter (fn [dir]
                        (let [log (head-log dir)]
                          (and (< (get sizes dir 0) (.length log))
                               (<= (- from clock-tick-ms) (.lastModified log) (+ to clock-tick-ms))))))
              (keep #(tree-of % nil)))
        git-dirs))
