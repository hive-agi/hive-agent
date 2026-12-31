;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.liveness-probe
  "The effectful evidence the spawn-liveness watch asks for, behind ports.

   pid-alive?        is a recorded pid running (ProcessHandle, no file read).
   IProcSource       the process table: a pid's children and its environ.
                     Default: /proc (<pid>/task/<tid>/children, <pid>/environ).
   IProcessEvidence  which pending agents a running process claims through
                     CLAUDE_SWARM_SLAVE_ID. Only RECORDED pids and their
                     descendants are read, never every /proc/*/environ
                     (measured 2026-10-21: 663 processes, 44 ms per tick).
   ISlaveChanges     the swarm registry says a slave row changed; the host
                     feed is hive-datascript.swarm.slave-index/subscribe!,
                     resolved softly (false off-host)."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log])
  (:import [java.lang ProcessHandle]))

;; =============================================================================
;; Recorded pid
;; =============================================================================

(defn ->pid
  "`pid` as a positive long, or nil. Pure."
  [pid]
  (let [n (cond (integer? pid) (long pid)
                (string? pid) (parse-long (str/trim pid))
                :else nil)]
    (when (and n (pos? n)) n)))

(defn pid-alive?
  "Is OS process `pid` running now? A non-numeric or unknown pid is not."
  [pid]
  (boolean
   (when-let [n (->pid pid)]
     (try (let [h (ProcessHandle/of n)]
            (and (.isPresent h) (.isAlive ^ProcessHandle (.get h))))
          (catch Throwable _ false)))))

;; =============================================================================
;; Port: the process table
;; =============================================================================

(defprotocol IProcSource
  (children [this pid]
    "The pids whose parent is `pid` (a seq; empty when unknown).")
  (environ [this pid]
    "The NUL-separated environment block of `pid`, or nil when unreadable."))

(defn- slurp-or-nil [^java.io.File f]
  (try (slurp f) (catch Throwable _unreadable nil)))

(defrecord ProcFs [root]
  IProcSource
  (children [_ pid]
    (into []
          (comp (keep #(slurp-or-nil (java.io.File. ^java.io.File % "children")))
                (mapcat #(str/split (str/trim %) #"\s+"))
                (keep ->pid))
          (.listFiles (java.io.File. (str root "/" pid "/task")))))
  (environ [_ pid]
    (slurp-or-nil (java.io.File. (str root "/" pid "/environ")))))

(defn proc-fs
  "The process table under `root` (default \"/proc\")."
  ([] (proc-fs "/proc"))
  ([root] (->ProcFs root)))

(def max-walk
  "Most processes one claim walk visits: recorded pids and their descendants
   are a handful, and a runaway tree must not become a full scan again."
  256)

(defn process-tree
  "`roots` and every descendant `proc` reports, breadth first, each once,
   at most `limit` pids."
  [proc roots limit]
  (loop [queue (into clojure.lang.PersistentQueue/EMPTY (keep ->pid) roots)
         seen  #{}
         out   []]
    (if (or (empty? queue) (>= (count out) limit))
      out
      (let [pid (peek queue)]
        (if (contains? seen pid)
          (recur (pop queue) seen out)
          (recur (into (pop queue)
                       (try (children proc pid)
                            (catch Throwable t
                              (log/debug t "[sixth-sense] children unreadable" {:pid pid})
                              [])))
                 (conj seen pid)
                 (conj out pid)))))))

;; =============================================================================
;; Port: which agents a running process claims
;; =============================================================================

(defprotocol IProcessEvidence
  (claimed [this agents roots]
    "The subset of `agents` (strings) some running process among `roots`
     (recorded pids) and their descendants claims as its identity, as a set;
     nil when nothing can be probed."))

(def slave-id-env "CLAUDE_SWARM_SLAVE_ID")

(defn environ-claim
  "The agent a NUL-separated environ block names in `slave-id-env`, or nil.
   Pure."
  [environ]
  (when (string? environ)
    (let [prefix (str slave-id-env "=")]
      (some (fn [kv]
              (when (str/starts-with? kv prefix)
                (let [v (subs kv (count prefix))]
                  (when-not (str/blank? v) v))))
            (str/split environ #"\u0000")))))

(defrecord ProcEnvironEvidence [proc extra-roots]
  IProcessEvidence
  (claimed [_ agents roots]
    (let [want  (set agents)
          roots (concat roots extra-roots)]
      (if (and (seq want) (seq roots))
        (into #{}
              (comp (keep #(environ-claim (environ proc %)))
                    (filter want))
              (process-tree proc roots max-walk))
        #{}))))

(defn proc-environ-evidence
  "Claims read from `proc` (IProcSource, or a root path string; default
   /proc) over the recorded pids handed to `claimed`, `extra-roots`
   (default none) and their descendants. Nothing else is read."
  ([] (proc-environ-evidence (proc-fs) []))
  ([proc] (proc-environ-evidence proc []))
  ([proc extra-roots]
   (->ProcEnvironEvidence (if (string? proc) (proc-fs proc) proc) (vec extra-roots))))

;; =============================================================================
;; Port: the registry says a slave changed
;; =============================================================================

(defprotocol ISlaveChanges
  (subscribe! [this key f]
    "Call `f` (no arguments, never blocking) whenever a slave row changes.
     Under `key`, so a repeat replaces. True once subscribed, false when the
     registry offers no change feed (yet).")
  (unsubscribe! [this key]
    "Drop the subscription under `key`. Idempotent."))

(defrecord HostSlaveChanges []
  ISlaveChanges
  (subscribe! [_ key f]
    (try
      (if-let [sub! (requiring-resolve 'hive-datascript.swarm.slave-index/subscribe!)]
        (do (sub! key f) true)
        false)
      (catch Throwable t
        (log/debug t "[sixth-sense] swarm registry has no change feed")
        false)))
  (unsubscribe! [_ key]
    (try (when-let [unsub! (requiring-resolve 'hive-datascript.swarm.slave-index/unsubscribe!)]
           (unsub! key))
         (catch Throwable _off-host nil))
    nil))

(defn host-slave-changes
  "The host swarm registry's change feed (hive-datascript slave index)."
  []
  (->HostSlaveChanges))
