;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.reaper
  "Effectful boundary for transcript-store retention (CPPB L2). Lists the
   real store dirs across the three backend roots, applies the pure policy
   in `hive-agent.loop.transcript.retention`, and deletes what the policy
   reaps.

   Follows the `cleanup-store!` seam (commit 89b690d): one store id owns a
   JSONL sidechain file plus its fork sidecars, a legacy datahike dir, and
   a datalevin LMDB dir — a store is reaped as a unit, all artifacts
   together.

   DRY RUN IS THE DEFAULT. `sweep-stores!` deletes nothing unless called
   with an explicit `:dry-run? false`. The periodic tick (`retention-tick!`,
   wired into the sweeper) additionally requires the operator to arm
   deletion via config.edn [:services :agent :transcript :retention-armed?]
   or AGENT_TRANSCRIPT_RETENTION_ARMED=true; unarmed it only logs the plan.

   DIP: `:list-stores-fn`, `:delete-fn` and `:now-ms-fn` are injectable so
   tests drive the boundary with fakes — tests MUST NOT touch live or
   shared store roots."
  (:require [hive-agent.config :as config]
            [hive-agent.loop.transcript.jsonl-writer :as jsonl]
            [hive-agent.loop.transcript.layout :as layout]
            [hive-agent.loop.transcript.retention :as retention]
            [clojure.string :as str]
            [taoensso.timbre :as log])
  (:import [java.io File]))

;; =============================================================================
;; L2 Boundary — filesystem listing (default port impl)
;; =============================================================================

(defn- ^File as-file [path] (File. ^String path))

(defn- child-dirs
  "Immediate subdirectories of `path`, [] when absent."
  [path]
  (let [d (as-file path)]
    (if (.isDirectory d)
      (filterv #(.isDirectory ^File %) (.listFiles d))
      [])))

(defn- jsonl-store-files
  "JSONL sidechain files as [id path mtime] triples. Fork sidecars
   (<id>.jsonl.fork-N) fold into the same store as <id>.jsonl."
  [jsonl-dir]
  (let [d (as-file jsonl-dir)]
    (if-not (.isDirectory d)
      []
      (into []
            (keep (fn [^File f]
                    (when-let [[_ id] (re-matches #"(.+)\.jsonl(\.fork-\d+|\.kanban-task-id)?" (.getName f))]
                      [id (.getAbsolutePath f) (.lastModified f)])))
            (.listFiles d)))))

(defn- fixture-path?
  "True when `path` lives under one of the declared fixture roots."
  [fixture-roots path]
  (boolean (some #(str/starts-with? path %) fixture-roots)))

(defn card-linked-path?
  "True when `path` is an artifact of a card-linked store: a store directory
   holding the card marker (`layout/card-marker-name`), a file store with its
   marker beside it (`<path>` + `layout/card-marker-file-suffix`), or that
   marker file itself. An entry naming a kanban card was appended to the
   store, so it is evidence whatever its id."
  [path]
  (let [f (as-file path)]
    (cond
      (.isDirectory f) (.isFile (File. f ^String layout/card-marker-name))
      (str/ends-with? (.getName f) layout/card-marker-file-suffix) (.isFile f)
      :else (.isFile (as-file (str path layout/card-marker-file-suffix))))))

(defn list-stores-on-disk
  "Enumerate transcript stores across the three backend roots and group
   their artifacts by store id. Pure listing — deletes nothing.

   opts:
     :datalevin-root — evidence root (default
                       `(config/resolve-transcript-datalevin-root)`).
     :jsonl-dir      — scratch/legacy root (default
                       `jsonl/transcript-dir`, holds *.jsonl and the legacy
                       datahike/ subtree).
     :fixture-roots  — path prefixes marking test fixtures; stores found
                       under them classify as scratch regardless of id.

   Returns a vector of StoreDescriptors (see retention/StoreDescriptor)."
  ([] (list-stores-on-disk {}))
  ([{:keys [datalevin-root jsonl-dir fixture-roots]
     :or   {fixture-roots []}}]
   (let [dl-root   (or datalevin-root (config/resolve-transcript-datalevin-root))
         jl-dir    (or jsonl-dir jsonl/transcript-dir)
         by-id     (atom {})]
     (letfn [(add! [id path mtime]
               (swap! by-id update id
                      (fn [e]
                        (-> (or e {:id id :paths [] :last-modified-ms 0 :fixture? false
                                   :card-linked? false})
                            (update :paths conj path)
                            (update :last-modified-ms max mtime)
                            (update :fixture? #(or % (fixture-path? fixture-roots path)))
                            (update :card-linked? #(or % (card-linked-path? path)))))))]
       ;; JSONL sidechain + fork sidecars (scratch root)
       (doseq [[id path mtime] (jsonl-store-files jl-dir)]
         (add! id path mtime))
       ;; Legacy datahike subtree
       (doseq [^File d (child-dirs (layout/legacy-root jl-dir))]
         (add! (.getName d) (.getAbsolutePath d) (.lastModified d)))
       ;; Datalevin partitions: <root>/<project-segment>/<store-id>
       (doseq [^File proj (child-dirs dl-root)
               ^File d    (child-dirs (.getAbsolutePath proj))]
         (add! (.getName d) (.getAbsolutePath d) (.lastModified d))))
     (mapv val @by-id))))

;; =============================================================================
;; L2 Boundary — deletion (default port impl)
;; =============================================================================

(defn- delete-recursively!
  [^File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-recursively! c)))
  (.delete f))

(defn delete-store!
  "Delete every artifact of one store descriptor. Returns the paths removed."
  [{:keys [paths]}]
  (doseq [p paths]
    (delete-recursively! (as-file p)))
  paths)

;; =============================================================================
;; Sweep
;; =============================================================================

(defn sweep-stores!
  "List stores, apply the retention policy, and delete the reaped ones.
   DRY RUN IS THE DEFAULT: pass an explicit `:dry-run? false` to delete.

   opts:
     :list-stores-fn — DIP fn [] -> seq of StoreDescriptors
                       (default `list-stores-on-disk`).
     :delete-fn      — DIP fn [StoreDescriptor] -> any
                       (default `delete-store!`).
     :now-ms-fn      — DIP fn [] -> epoch ms (default System/currentTimeMillis).
     :windows        — {:evidence-ms :scratch-ms} (default: the config
                       resolvers, which default to 30 days / 24 hours).
     :dry-run?       — when true (default) only report; nothing is deleted.

   Returns {:dry-run? bool :scanned n :kept n :reaped n :deleted n-or-nil
            :decisions [ReapDecision ...]} — :deleted is nil on dry runs so a
   caller cannot mistake a report for a deletion."
  [{:keys [list-stores-fn delete-fn now-ms-fn windows dry-run?]
    :or   {dry-run? true}}]
  (let [list!    (or list-stores-fn list-stores-on-disk)
        delete!  (or delete-fn delete-store!)
        now!     (or now-ms-fn #(System/currentTimeMillis))
        windows  (or windows
                     {:evidence-ms (config/resolve-transcript-retention-evidence-ms)
                      :scratch-ms  (config/resolve-transcript-retention-scratch-ms)})
        stores   (vec (list!))
        decisions (retention/reap-decisions stores (now!) windows)
        reaped   (filterv #(= :reap (:action %)) decisions)]
    (when-not dry-run?
      (doseq [d reaped]
        (try
          (delete! d)
          (catch Throwable t
            (log/warn "[transcript-reaper] delete failed"
                      {:id (:id d) :err (.getMessage t)})))))
    {:dry-run?  dry-run?
     :scanned   (count decisions)
     :kept      (count (filter #(= :keep (:action %)) decisions))
     :reaped    (count reaped)
     :deleted   (when-not dry-run? (count reaped))
     :decisions decisions}))

;; =============================================================================
;; Periodic tick — wired into the transcript sweeper's lifecycle seam
;; =============================================================================

(defonce ^:private last-tick-ms (atom 0))

(defn reset-tick-clock!
  "Test hook: forget the last tick so the next `retention-tick!` runs."
  []
  (reset! last-tick-ms 0))

(defn retention-tick!
  "Interval-gated retention pass for the periodic sweeper. Runs at most
   once per `interval-ms` (default
   `(config/resolve-transcript-retention-interval-ms)`); earlier calls
   return {:skipped :within-interval} and touch nothing.

   Deletion is armed ONLY by an explicit `:armed? true` (default: the
   `:retention-armed?` config resolver, itself defaulting false). Unarmed
   ticks run `sweep-stores!` as a dry run and log the plan — the wired
   reaper can never delete until an operator opts in.

   opts are forwarded to `sweep-stores!` (minus :armed?/:interval-ms), so
   tests inject fakes here too."
  [{:keys [interval-ms armed?] :as opts}]
  (let [now-fn   (or (:now-ms-fn opts) #(System/currentTimeMillis))
        interval (long (or interval-ms (config/resolve-transcript-retention-interval-ms)))
        now      (now-fn)]
    (if (< (- now @last-tick-ms) interval)
      {:skipped :within-interval}
      (do
        (reset! last-tick-ms now)
        (let [armed  (if (some? armed?) armed? (config/resolve-transcript-retention-armed?))
              result (sweep-stores! (-> opts
                                        (dissoc :armed? :interval-ms)
                                        (assoc :dry-run? (not armed))))]
          (log/info "[transcript-reaper] retention pass"
                    {:armed?  armed
                     :scanned (:scanned result)
                     :kept    (:kept result)
                     :reaped  (:reaped result)
                     :deleted (:deleted result)})
          result)))))
