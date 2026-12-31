;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.heavy-wait
  "Which lings are waiting on (or running in) a heavy-run slot right now.

   A ling inside a heavy run completes no turn while it waits for a slot, so
   the bb-ling stall watchdog would shout :blocked after its window (300 s).
   That ling is not stuck: it is QUEUED. Two writers say so here:

     - the in-process fence (hive-agent.sixth-sense.heavy-slot) `mark!`s the
       agent it runs for, and `clear!`s it when the run ends, each run under
       a key of its own (one turn can make several heavy calls);
     - the shell client ~/.local/bin/hive-heavy writes one MARKER FILE per
       wait, <queue-dir>/<agent>.<pid>, holding the word queued or running,
       and removes it on exit. Its agent is $HIVE_AGENT_ID (native bash sets
       it from the ling's tool context), else $CLAUDE_SWARM_SLAVE_ID.

   `waiting` reads both, `fence-wait` only the first: a wait is kept off a
   ling's time lease (hive-agent.loop.wait-clock) on the fence's word alone.
   The watchdog asks it before it shouts, and tells
   the `reporter` (set by hive-agent.sixth-sense.api) so the pulse shows the
   ling :queued-on-slot instead of silent.

   Stratum: no dependency on the loop or the sensorium; the registry is one
   atom, the marker dir is read through `marker-entries` (a dir listing)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def default-queue-dir "/tmp/hive-heavy.queue")

(def states #{:queued :running})

;; =============================================================================
;; Pure
;; =============================================================================

(defn parse-marker
  "{:agent :pid :state} from a marker file name `<agent>.<pid>` and its text,
   or nil when the name carries no pid. An unreadable or unknown text reads
   :queued. Pure."
  [file-name text]
  (when-let [[_ agent pid] (and (string? file-name) (re-matches #"(.+)\.(\d+)" file-name))]
    {:agent agent
     :pid   (parse-long pid)
     :state (if (= "running" (some-> text str/trim)) :running :queued)}))

(defn one-wait
  "The one wait that stands for the heavy runs `entries` of an agent, nil when
   there are none. A turn can hold several runs at once: the agent is :running
   while any of them runs, and :also-queued? then says that another one still
   waits for its slot. Pure."
  [entries]
  (let [running (first (filter (comp #{:running} :state) entries))
        queued  (first (filter (comp #{:queued} :state) entries))]
    (cond-> (or running queued)
      (and running queued) (assoc :also-queued? true))))

(defn queued?
  "Whether the agent whose wait is `entry` (nil: none) has a run waiting for a
   slot, also while another one runs. Pure."
  [entry]
  (boolean (or (= :queued (:state entry)) (:also-queued? entry))))

(defn entry-for
  "The wait of `agent` among the in-process `registry` value ({agent entry})
   and the parsed `markers` whose pid is `alive?`, or nil (`one-wait`). Of two
   in the same state the in-process entry wins (it knows the slot and the
   command). Pure over its inputs."
  [registry markers alive? agent]
  (one-wait
   (concat (when-let [e (get registry agent)] [e])
           (for [{m-agent :agent :keys [pid state]} markers
                 :when (and (= agent m-agent) (alive? pid))]
             {:agent agent :state state :pid pid :source :script}))))

;; =============================================================================
;; The in-process registry
;; =============================================================================

;; {agent {run entry}}: a turn that makes parallel heavy calls has several runs
(defonce ^:private runs* (atom {}))

(defn mark!
  "Record that heavy run `run` of `agent` is in `state` (:queued | :running),
   with extra facts `info` (:slot :slots :reason :cmd :since, and :run-id, the
   ling run it was called from). `run` is any value of the caller's own that
   tells its run from the agent's others.
   Returns nil."
  ([agent run state] (mark! agent run state {}))
  ([agent run state info]
   (when (and (string? agent) (contains? states state))
     (swap! runs* update-in [agent run]
            (fn [old] (merge {:since (System/currentTimeMillis)} (dissoc old :reason :slot)
                             info {:agent agent :state state :source :tool}))))
   nil))

(defn clear!
  "Forget heavy run `run` of `agent`; its other runs stay. Without `run` (a
   run that began before a hot reload brought the keys) forget them all.
   Returns nil."
  ([agent]
   (swap! runs* dissoc agent)
   nil)
  ([agent run]
   (swap! runs* (fn [m]
                  (let [left (dissoc (get m agent) run)]
                    (if (seq left) (assoc m agent left) (dissoc m agent)))))
   nil))

(defn runs
  "Every in-process heavy run, {[agent run] entry}."
  []
  (into {} (for [[agent by-run] @runs*, [run entry] by-run] [[agent run] entry])))

(defn registry
  "The in-process wait of each agent, {agent entry} (`one-wait`)."
  []
  (update-vals @runs* (comp one-wait vals)))

(defn fence-wait
  "The wait of run `run-id` of `agent` that the in-process fence itself
   recorded (`one-wait`), or nil. Marker files have no say here: anybody can
   write one."
  [agent run-id]
  (when run-id
    (one-wait (filter #(= run-id (:run-id %)) (vals (get @runs* agent))))))

;; =============================================================================
;; Marker files (the shell client)
;; =============================================================================

(defn marker-entries
  "Parsed marker files under `dir`; [] when the dir is absent. One dir
   listing plus one small read per marker: there is one per waiting run."
  ([] (marker-entries default-queue-dir))
  ([dir]
   (let [d (io/file dir)]
     (into [] (keep (fn [^java.io.File f]
                      (parse-marker (.getName f)
                                    (try (String. (java.nio.file.Files/readAllBytes (.toPath f)) "UTF-8")
                                         (catch Throwable _gone nil)))))
           (or (.listFiles d) [])))))

(defn pid-alive? [pid]
  (boolean (some-> (java.lang.ProcessHandle/of (long pid)) (.orElse nil) .isAlive)))

(defn waiting
  "`agent`'s heavy wait {:agent :state :since? :slot? :pid? :source} or nil.
   Options: :dir (marker dir), :alive? (pid -> bool)."
  ([agent] (waiting agent {}))
  ([agent {:keys [dir alive?] :or {dir default-queue-dir alive? pid-alive?}}]
   (when (string? agent)
     (entry-for (registry) (marker-entries dir) alive? agent))))

;; =============================================================================
;; Reporter: who hears that a ling is waiting
;; =============================================================================

(defonce ^:private reporter* (atom nil))

(defn set-reporter!
  "`f` is called (f agent entry) when the watchdog finds `agent` waiting."
  [f]
  (reset! reporter* f))

(defn report!
  "Tell the reporter, if any, that `agent` is in heavy wait `entry`. Never
   throws. Returns nil."
  [agent entry]
  (when-let [f @reporter*]
    (try (f agent entry) (catch Throwable _reporter-failed nil)))
  nil)
