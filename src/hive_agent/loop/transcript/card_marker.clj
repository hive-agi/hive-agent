;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.card-marker
  "The card marker, for every store kind that has a location on disk.

   A store an entry naming a kanban card was appended to carries a marker
   whose body is the card id, so the retention listing
   (`reaper/list-stores-on-disk`) can keep it as evidence without opening it.

   Where the marker goes depends only on where the store lives:
     directory store (Datalevin LMDB dir, Datahike file store)
       -> <dir>/`layout/card-marker-name`
     file store (the JSONL fallback, <id>.jsonl)
       -> <path>`layout/card-marker-file-suffix`, beside the file, so the
          reaper groups it with the store's other artifacts
     split store -> its structural half
     anything else (in-memory, qdrant only) -> no marker, nil.

   The one writer is `mark!`, called from the one append path every recorded
   entry takes (`handlers/handle-transcript-append!`). One stat per carded
   append, no process cache. Never throws: a marker that cannot be written
   costs retention class, never the append."
  (:require [hive-agent.loop.transcript.datahike-store :as datahike]
            [hive-agent.loop.transcript.datalevin-store :as datalevin]
            [hive-agent.loop.transcript.jsonl-writer :as jsonl]
            [hive-agent.loop.transcript.layout :as layout]
            [hive-agent.loop.transcript.split-store :as split]
            [taoensso.timbre :as log])
  (:import [java.io File]))

(def marker-name
  "Marker file name inside a directory store."
  layout/card-marker-name)

(def file-marker-suffix
  "Suffix appended to a file store's path to name its marker."
  layout/card-marker-file-suffix)

(defprotocol IStoreLocation
  (store-location [store]
    "Where `store` lives on disk: {:kind :dir|:file :path string}, or nil
     when it has no location a marker can sit beside."))

(defn- located [kind path]
  (when (and (string? path) (seq path)) {:kind kind :path path}))

(extend-protocol IStoreLocation
  hive_agent.loop.transcript.datalevin_store.DatalevinTranscriptStore
  (store-location [s] (located :dir (:dir s)))

  hive_agent.loop.transcript.datahike_store.DatahikeTranscriptStore
  (store-location [s]
    (let [{:keys [backend path]} (get-in s [:cfg :store])]
      (when (= :file backend) (located :dir path))))

  hive_agent.loop.transcript.jsonl_writer.JsonlTranscriptStore
  (store-location [s] (located :file (:path s)))

  hive_agent.loop.transcript.split_store.SplitTranscriptStore
  (store-location [s] (some-> (:structural s) store-location))

  Object
  (store-location [_] nil)

  nil
  (store-location [_] nil))

(defn marker-file
  "The marker File for a location, or nil."
  ^File [{:keys [kind path]}]
  (case kind
    :dir  (File. ^String path ^String marker-name)
    :file (File. (str path file-marker-suffix))
    nil))

(defn- write-marker!
  "Write `card` to the marker of `location` when it is absent. Returns the
   File written or already present; throws on an I/O failure."
  [location card]
  (when-let [f (marker-file location)]
    (when-not (.exists f) (spit f card))
    f))

(defonce ^:private warned
  ;; Marker paths whose write failed and was already logged.
  (atom #{}))

(defn reset-warned!
  "Forget which failed marker paths were logged. Test hook."
  []
  (reset! warned #{})
  nil)

(defn- warn-once!
  "Log a failed marker write at warn, once per marker path per process. The
   log names the path and the error, never the card body."
  [^File f ^Throwable t]
  (let [path (.getPath f)
        [before _] (swap-vals! warned conj path)]
    (when-not (contains? before path)
      (log/warn "[transcript] card marker could not be written; the store stays scratch for retention until a later carded append succeeds"
                {:marker path :error (.getMessage t) :class (.getName (class t))}))))

(defn mark!
  "Write the card marker for `store` when `card` is a non-blank string and the
   store has a location. Never throws; a failure is logged once at warn per
   marker path (a later success needs no log). Returns nil."
  [store card]
  (when (and (string? card) (seq card))
    (when-let [loc (store-location store)]
      (when-let [f (marker-file loc)]
        (try
          (write-marker! loc card)
          (swap! warned disj (.getPath f))
          (catch Throwable t (warn-once! f t))))))
  nil)
