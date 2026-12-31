;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.worked-trees
  "Work trees written by the active run of a ling. The bridge reports each
   finished tool call; completion consumes the set.

   A tool that names what it writes is taken at its word. What a shell command
   does its words do not say, so git is asked: it runs with a trace
   (hive-agent.loop.git-trace) that tells which trees it committed in. What is
   left in doubt is kept apart, `uncertain` and `unplaced?`."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-agent.loop.git-trace :as gt]
            [taoensso.timbre :as log]
            [hive-agent.loop.git-trace-files :as trace-files])
  (:import [java.io File]))

(defonce ^:private trees (atom {}))

(defonce ^:private unplaced (atom #{}))

(defn record!
  "Record the git top-level containing `path` for `agent-id`, if readable.
   Keep at most 32 distinct trees per active run; one more leaves it `unplaced?`."
  [agent-id path]
  (when (and agent-id (string? path) (not (str/blank? path)))
    (try
      (let [f    (File. ^String path)
            dir  (if (.isDirectory f) f (.getParentFile f))
            {:keys [exit out]} (sh/sh "git" "-C" (str dir) "rev-parse" "--show-toplevel")
            tree (str/trim out)
            add  #(if (< (count %) 32) (conj (or % #{}) tree) %)]
        (when (and (zero? exit)
                   (not (contains? (get (swap! trees update agent-id add) agent-id) tree)))
          (swap! unplaced conj agent-id)))
      (catch Throwable _ nil))))

(defn unplaced?
  "Whether this ling has a work tree that `current` does not hold: a command of
   it spoke of a commit and no git was seen, or it had too many trees to keep."
  [agent-id]
  (contains? @unplaced agent-id))

(defonce ^:private maybe (atom {}))

(defn uncertain
  "Work trees, not in `current`, whose HEAD moved while a command of this ling
   ran: it moved it to a commit that was there already, or a git moved it that
   nobody saw. A set of paths; nil when there is none."
  [agent-id]
  (not-empty (reduce disj (get @maybe agent-id #{}) (mapcat val @trees))))

;; agent-id -> {:dir Path :seen #{git-dir} :files {File {:sizes ... :read ...}}}
(defonce ^:private traces (atom {}))

(defn- new-trace!
  "Create a private file and register it before passing its path to the shell."
  [agent-id sizes]
  (locking traces
    (try
      (when-let [dir (or (get-in @traces [agent-id :dir]) (trace-files/agent-dir!))]
        (let [file (trace-files/new-trace! dir)]
          (swap! traces update agent-id #(-> % (assoc :dir dir) (assoc-in [:files file] {:sizes sizes})))
          file))
      (catch Exception e
        (log/debug e "[worked-trees] could not create a private trace")
        nil))))

(def ^:dynamic *shell*
  "The tool call that runs now: {:started <epoch ms> :trace <delay of its trace
   file>}. The delay is realized once a shell got the file."
  nil)

(defn watched
  "Call `f` and its `observe!` with the pre-call HEAD reflog sizes. With no
   explicit cwd, start from repositories already known to the run."
  ([agent-id f] (watched agent-id nil f))
  ([agent-id cwd f]
   (if agent-id
     (let [dirs (into (get-in @traces [agent-id :seen] #{})
                      (keep #(when % (gt/git-dir-above %)))
                      (cons cwd (get @trees agent-id)))
           sizes (gt/head-sizes dirs)]
       (binding [*shell* {:agent-id agent-id
                          :started (System/currentTimeMillis)
                          :sizes sizes
                          :trace (delay (new-trace! agent-id sizes))}]
         (f)))
     (f))))

(defn shell-env
  "The trace environment for this tool call, or nil if unavailable."
  []
  (some-> *shell* :trace deref gt/env))

(defn shell-argv
  "Wrap the shell in a lock held by the command and its descendants."
  [argv]
  (if-let [file (some-> *shell* :trace deref)]
    (if-let [wrapped (trace-files/shell-argv argv file)]
      (do (swap! traces assoc-in [(:agent-id *shell*) :files file :locked?] true)
          wrapped)
      argv)
    argv))

(defn- take-trace!
  "Read one changed trace and remember the writes and directories it shows."
  [agent-id ^File file size sizes]
  (try
    (let [{:keys [committed moved git-dirs unplaced?]} (gt/read-trace file (System/currentTimeMillis) sizes)]
      (when unplaced? (swap! unplaced conj agent-id))
      (run! #(record! agent-id %) committed)
      (swap! maybe update agent-id (fnil into #{}) moved)
      (swap! traces update agent-id (fn [run]
                                     (-> run
                                         (update :seen (fnil into #{}) git-dirs)
                                         (assoc-in [:files file :read] size)))))
    (catch Exception e
      (log/debug e "[worked-trees] git trace unreadable" {:agent-id agent-id})
      (swap! unplaced conj agent-id))))

(defn- drop-consumed! [agent-id file size]
  (when (and (or (zero? size) (= size (get-in @traces [agent-id :files file :read])))
             (io/delete-file file true))
    (swap! traces update-in [agent-id :files] dissoc file)))

(defn- look!
  "Read growing traces, and remove consumed files with no inherited lock."
  [agent-id]
  (locking traces
    (doseq [[^File file {:keys [sizes read finished? locked?]}] (get-in @traces [agent-id :files])]
      ;; Check liveness BEFORE size; a writer can add its final bytes and exit
      ;; between those two checks if done in reverse order.
      (let [idle? (and finished? locked? (trace-files/idle? file))
            size (.length file)]
        (when (and (pos? size) (not= read size))
          (take-trace! agent-id file size sizes))
        (when idle? (drop-consumed! agent-id file size))))
    (get-in @traces [agent-id :seen] #{})))

(def ^:private commit-text #"\bgit\b[\s\S]*\bcommit\b")

(def ^:private carto-writes
  "The carto verbs that change the file they name."
  #{"write-form" "insert-form" "delete-form" "create-file" "delete-file" "raw-splice" "find-replace"
    "ns-edit" "edn-edit" "coll-insert" "ensure-require" "carto_transform"})

(declare write-paths)

(defn- carto-paths
  "The files the carto call `verb` with `args` changes, for each op of a batch.
   Pure."
  [verb args]
  (case verb
    "refactor-tx" (map :file (filter map? (:ops args)))
    "multi"       (mapcat #(write-paths "carto" %) (filter map? (:ops args)))
    (when (contains? carto-writes verb)
      (list* (:file args) (:path args) (when (sequential? (:files args)) (:files args))))))

(defn- write-paths
  "The absolute paths the call `tool-name` with `args` writes to: the files it
   changes, or the repository it commits in. Pure."
  [tool-name args]
  (let [args    (merge (:extra_params args) args)
        command (str/trim (str (:command args)))
        carto   (second (re-matches #"carto (.+)" (str (when-not (str/starts-with? command "carto ") (str tool-name " ")) command)))]
    (->> (cond
           carto                     (carto-paths carto args)
           (or (#{"edit" "file_write"} tool-name)
               (= ["fs" "write"] [tool-name command])) [(:file_path args) (:file args)]
           (and (= tool-name "git")
                (re-matches #"(local )?(stage|commit|batch-commit)|ship land" command)) [(:directory args)])
         (filter string?)
         (filter #(.isAbsolute (java.io.File. ^String %)))
         distinct
         vec)))

(defn- refused?
  "Whether `result` says that the call did nothing: a native :error, an MCP
   error, or a text whose data says ok false. The host answers most calls as
   {:type \"text\" :text s}, which says nothing against a write. Pure."
  [result]
  (boolean (or (:error result) (:isError result)
               (false? (:ok? result)) (false? (:success result))
               (some->> (:text result) str (re-find #"^\s*\{\s*\"?:?(ok\??|success\??)\"?\s*:?\s*false")))))

(defn- finish-trace!
  "Make the finished trace eligible for deletion after its last writer ends."
  [agent-id file]
  (locking traces
    (when (get-in @traces [agent-id :files file])
      (swap! traces assoc-in [agent-id :files file :finished?] true))
    (look! agent-id)))

(defn- observe-shell!
  "Record the trees the shell committed in, alongside work we could not place."
  [agent-id command dir exit-code]
  (let [{:keys [started trace sizes]} *shell*]
    (cond
      (not (and trace (realized? trace))) (record! agent-id dir)
      (nil? @trace) (swap! unplaced conj agent-id)
      :else
      (let [^File file @trace
            empty-trace? (zero? (.length file))
            seen (finish-trace! agent-id file)
            dirs (into seen (keep gt/git-dir-above) (cons dir (get @trees agent-id)))
            others (reduce disj (gt/moved-since dirs sizes started (System/currentTimeMillis)) (mapcat val @trees))]
        (when (seq others) (swap! maybe update agent-id (fnil into #{}) others))
        (when (and (= 0 exit-code) (empty? others) empty-trace? (re-find commit-text command))
          (swap! unplaced conj agent-id))))))

(defn observe!
  "Record the trees a finished tool call wrote to: for a shell the ones git says
   it committed in, however it ended; for another tool the file it changed or the
   repository it committed in, by its arguments. There `result` only says whether
   the call was refused, since each host words its answer in its own way."
  [agent-id cwd tool-name args result]
  (when (and agent-id (map? args))
    (if (= tool-name "bash")
      (when-let [dir (and (string? (:command args)) (or (:working_directory args) cwd))]
        (observe-shell! agent-id (:command args) dir (:exit-code result)))
      (when-not (refused? result)
        (run! #(record! agent-id %) (write-paths tool-name args))))))

(defn current
  "This ling's work trees so far, without consuming them: a set of git
   top-level paths, or nil when none was recorded."
  [agent-id]
  (look! agent-id)
  (get @trees agent-id))

(defn forget!
  "Drop this ling's trace storage and in-memory evidence."
  [agent-id]
  (locking traces
    (when-let [dir (get-in @traces [agent-id :dir])]
      (try (trace-files/delete-tree! dir)
           (catch Exception e (log/debug e "[worked-trees] trace cleanup failed"))))
    (swap! traces dissoc agent-id)
    (swap! unplaced disj agent-id)
    (swap! maybe dissoc agent-id)
    (swap! trees dissoc agent-id)))

(defn take!
  "Consume this ling's work trees on its terminal completion."
  [agent-id]
  (let [before (current agent-id)]
    (forget! agent-id)
    before))
