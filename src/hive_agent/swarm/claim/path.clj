;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.claim.path
  "Where a claimed file REALLY is: one identity per file per repository.

   WHY THIS EXISTS
   ===============
   Claims used to key on the raw path string. `/repo/src/a.clj`,
   `/repo/.worktrees/x/src/a.clj` and `src/a.clj` were three unrelated claims,
   so two lings in two worktrees of one repo never saw each other, and a
   relative path never met the absolute path of the same file.

   The identity that survives all three spellings is
   {:repo <absolute git common dir> :rel <path relative to the worktree root>}.
   Every worktree of a repository shares one common dir, so :repo is the
   repository and not the checkout; :rel is the same string in every checkout.
   :worktree (the checkout root) travels beside it, so a caller can still tell
   'same file, same checkout' from 'same file, another checkout'.

   PURE CORE, INJECTED IO
   ======================
   `canonical` never touches the disk. What it needs from git arrives through a
   `resolver`: a fn from an absolute directory to
   {:common-dir abs :toplevel abs :prefix \"dir/relative/to/toplevel/\"}, or nil
   when the directory is in no repository. Tests pass a map-backed stub;
   `git-resolver` is the default adapter, shelling `git rev-parse` once per
   directory and caching the answer.

   :prefix rather than string-stripping :toplevel is deliberate: git reports
   the toplevel through realpath, so a path reached through a symlink would not
   start with it, while the prefix is already relative and needs no stripping.

   A path outside any repository falls back to its normalized absolute form in
   :rel, with :repo and :worktree nil. Two such paths are the same file exactly
   when those strings are equal, which is the old semantics made spelling-proof."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import [java.nio.file Path Paths]))

;; =============================================================================
;; Pure path algebra
;; =============================================================================

(defn- ->path ^Path [s]
  (Paths/get (str s) (make-array String 0)))

(defn normalize
  "Lexically normalized path string: `.` and `x/..` segments collapse, a
   trailing slash drops. No filesystem access, so symlinks are not followed.
   A relative path stays relative."
  [p]
  (let [s (str p)]
    (if (str/blank? s)
      s
      (str (.normalize (->path s))))))

(defn absolute?
  [p]
  (and (not (str/blank? (str p))) (.isAbsolute (->path p))))

(defn absolutize
  "`p` resolved against `cwd` when it is relative and a cwd is known, then
   normalized. An absolute `p` ignores `cwd`."
  [cwd p]
  (normalize
   (if (or (absolute? p) (str/blank? (str cwd)))
     (str p)
     (str (.resolve (->path cwd) (str p))))))

(defn- parent-and-name
  "[parent-dir file-name] of a normalized path; parent nil for a bare name."
  [p]
  (let [path (->path p)]
    [(some-> (.getParent path) str)
     (some-> (.getFileName path) str)]))

(defn- join-rel
  "Repo-relative path from git's :prefix (\"\" or \"a/b/\") and a file name."
  [prefix file-name]
  (normalize (str prefix file-name)))

(defn canonical
  "The repository identity of `path`.

   `resolver` is a fn of an absolute directory (see the ns doc); `cwd` anchors
   a relative `path` and may be nil. Returns
   {:repo <common dir or nil> :rel <repo-relative path, or the normalized
   absolute path when unresolved> :worktree <checkout root or nil>
   :abs <normalized absolute path>}.

   Pure: all IO lives in `resolver`."
  [resolver cwd path]
  (let [abs          (absolutize cwd path)
        [dir nm]     (parent-and-name abs)
        loc          (when (and resolver dir (absolute? abs))
                       (resolver dir))]
    (if (and loc (:common-dir loc) nm)
      {:repo     (normalize (:common-dir loc))
       :rel      (join-rel (or (:prefix loc) "") nm)
       :worktree (some-> (:toplevel loc) normalize)
       :abs      abs}
      {:repo nil :rel abs :worktree nil :abs abs})))

(defn same-file?
  "True when two canonical identities name one file of one repository,
   whichever checkout each was seen through."
  [a b]
  (and (= (:repo a) (:repo b))
       (= (:rel a) (:rel b))))

;; =============================================================================
;; Default adapter: git rev-parse, cached per directory
;; =============================================================================

(defn- nearest-existing
  "[existing-ancestor-dir missing-segments] for `dir`. A claim may name a
   file that does not exist yet, in a directory that does not either; git can
   only be asked about a directory that exists."
  [dir]
  (loop [f (io/file dir) missing ()]
    (cond
      (nil? f)          [nil missing]
      (.isDirectory f)  [(.getPath f) missing]
      :else             (recur (.getParentFile f) (cons (.getName f) missing)))))

(defn- rev-parse
  [dir]
  (let [{:keys [exit out]}
        (shell/sh "git" "-C" dir "rev-parse" "--path-format=absolute"
                  "--git-common-dir" "--show-toplevel" "--show-prefix")]
    (when (zero? exit)
      (let [[common top prefix] (str/split-lines out)]
        (when (and (not (str/blank? common)) (not (str/blank? top)))
          {:common-dir (.getCanonicalPath (io/file common))
           :toplevel   top
           :prefix     (or prefix "")})))))

(defn resolve-dir
  "The uncached default lookup for one absolute directory. Walks up to the
   nearest directory that exists and re-appends the missing segments to the
   prefix. nil outside any work tree, and on any git failure."
  [dir]
  (try
    (let [[existing missing] (nearest-existing dir)]
      (when existing
        (when-let [loc (rev-parse existing)]
          (update loc :prefix
                  #(str % (apply str (map (fn [s] (str s "/")) missing)))))))
    (catch Exception _ nil)))

(defn git-resolver
  "A resolver backed by `git rev-parse`, memoized per directory for the life
   of the returned fn. A directory's repository does not move under a running
   swarm; a `git worktree add` creates NEW directories, which miss the cache."
  []
  (let [cache (atom {})]
    (fn [dir]
      (let [hit (get @cache dir ::miss)]
        (if (identical? hit ::miss)
          (let [v (resolve-dir dir)]
            (swap! cache assoc dir v)
            v)
          hit)))))

(defonce ^{:doc "The process-wide default resolver, so its cache is shared."}
  default-resolver
  (git-resolver))
