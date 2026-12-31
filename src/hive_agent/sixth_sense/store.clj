;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.store
  "Where the sensorium's state outlives the JVM.

   `ISenseStore` is the port: load the last snapshot, save a new one. A
   SNAPSHOT is the whole durable state of a sensorium as one EDN value,
   {:log <sense log value> :cursors {consumer-id cursor}}, so a coordinator
   restart restores both what was heard and how far each consumer drained.
   The log value carries its :epoch, so a restored log keeps the epoch its
   cursors were taken under.
   The receptor is a reader's tuning, not history, and is not persisted.

   Adapters:
     EdnFileStore  one EDN file, replaced atomically (temp file + ATOMIC_MOVE),
                   so a crash mid-write leaves the previous snapshot intact.
     NullStore     remembers nothing (tests, a host that opts out).

   `default-path` resolves config.edn [:services :agent :sixth-sense :path] >
   AGENT_SIXTH_SENSE_PATH env > ~/.local/share/hive-agent/sixth-sense.edn."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string]
            [taoensso.timbre :as log])
  (:import [java.nio.file Files StandardCopyOption]))

(defprotocol ISenseStore
  (load-snapshot [this] "The last saved snapshot, or nil when none.")
  (save-snapshot! [this snapshot] "Persist `snapshot`, replacing the last one."))

;; =============================================================================
;; Pure: snapshot shape
;; =============================================================================

(defn- log-value?
  [l]
  (and (map? l)
       (pos-int? (:capacity l))
       (pos-int? (:next l))
       (vector? (:entries l))
       (every? #(and (vector? %) (= 2 (count %)) (pos-int? (first %)) (map? (second %)))
               (:entries l))))

(defn epoch-value?
  "A usable log epoch: a non-blank string."
  [e]
  (and (string? e) (not (clojure.string/blank? e))))

(defn- cursors-value?
  [cs]
  (and (map? cs) (every? (fn [[k v]] (and (string? k) (nat-int? v))) cs)))

(defn snapshot
  "The durable state of a sensorium as one value. Pure."
  [log cursors]
  {:log log :cursors cursors})

(defn restore
  "A loaded `snap` fitted to `capacity`: -> {:log l :cursors cs}, or nil
   when `snap` is absent or not a snapshot. A log saved under a larger
   capacity keeps its newest entries. An epoch that is not `epoch-value?`
   (absent in a snapshot from before epochs, or damaged) is dropped, so the
   caller keeps its own. Pure."
  [snap capacity]
  (when (and (map? snap) (log-value? (:log snap)))
    (let [{:keys [entries] :as l} (:log snap)
          cap  (max 1 (long capacity))
          over (- (count entries) cap)]
      {:log     (cond-> (assoc l :capacity cap :entries (if (pos? over) (subvec entries over) entries))
                  (not (epoch-value? (:epoch l))) (dissoc :epoch))
       :cursors (if (cursors-value? (:cursors snap)) (:cursors snap) {})})))

;; =============================================================================
;; Adapters
;; =============================================================================

(defrecord NullStore []
  ISenseStore
  (load-snapshot [_] nil)
  (save-snapshot! [_ _] nil))

(defn null-store [] (->NullStore))

(defrecord EdnFileStore [path]
  ISenseStore
  (load-snapshot [_]
    (let [f (io/file path)]
      (when (.exists f)
        (try
          (edn/read-string (slurp f))
          (catch Throwable t
            (log/warn t "[sixth-sense] unreadable snapshot; starting empty" {:path path})
            nil)))))
  (save-snapshot! [_ snap]
    (let [target (.toPath (io/file path))
          _      (some-> (.getParent target) (.toFile) (.mkdirs))
          tmp    (.resolveSibling target (str (.getFileName target) "." (System/nanoTime) ".tmp"))]
      (spit (.toFile tmp) (pr-str snap))
      (Files/move tmp target (into-array [StandardCopyOption/ATOMIC_MOVE
                                          StandardCopyOption/REPLACE_EXISTING]))
      nil)))

(defn edn-file-store [path] (->EdnFileStore (str path)))

(defn- config-path
  []
  (try
    (when-let [getter (requiring-resolve 'hive-mcp.config.core/get-in-config)]
      (let [v (getter [:services :agent :sixth-sense :path])]
        (when (string? v) v)))
    (catch Throwable _ nil)))

(defn default-path
  []
  (or (config-path)
      (System/getenv "AGENT_SIXTH_SENSE_PATH")
      (str (System/getProperty "user.home") "/.local/share/hive-agent/sixth-sense.edn")))

(defn default-store
  "The store a hosted hive-agent persists its sensorium to."
  []
  (edn-file-store (default-path)))
