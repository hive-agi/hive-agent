;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.test-support
  "Shared on-disk cleanup helpers for tests that create real transcript
   stores under the shared transcript dir."
  (:require [hive-agent.loop.transcript.jsonl-writer :as jsonl]))

(defn delete-recursively!
  "rm -rf for a java.io.File."
  [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-recursively! c)))
  (.delete f))

(defn cleanup-store!
  "Delete every on-disk artifact backing `agent-id` across the backend roots:
   the JSONL sidechain file plus its fork sidecars, the datahike store dir, and
   the datalevin LMDB dir. Tests must leave no residue in the shared
   transcript dir."
  [agent-id]
  (when agent-id
    (try
      (let [root (java.io.File. jsonl/transcript-dir)]
        (when (.exists root)
          (doseq [f (.listFiles root)
                  :when (.startsWith (.getName f) (str agent-id ".jsonl"))]
            (.delete f))
          (doseq [sub [(str "datahike/" agent-id)]]
            (let [d (java.io.File. root sub)]
              (when (.exists d) (delete-recursively! d))))
          ;; Datalevin transcripts do NOT live under jsonl/transcript-dir: the
          ;; root comes from config and the shape is <root>/<project-id>/<agent-id>.
          ;; Deleting the old /tmp path silently left every LMDB dir behind.
          (let [dl-root (try ((requiring-resolve 'hive-agent.config/resolve-transcript-datalevin-root))
                             (catch Throwable _ nil))]
            (when dl-root
              (let [d (java.io.File. (str dl-root "/global/" agent-id))]
                (when (.exists d) (delete-recursively! d)))))))
      (catch Throwable _ nil))))
