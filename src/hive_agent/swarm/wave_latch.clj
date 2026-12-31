;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wave-latch
  "JetStream wave-latch for the ling-wave: provision the per-run counting
   consumer and read its completion latch — the countable primitive behind the
   zero-token wave watcher.

   Stream HIVE_WAVE captures hive.v1.wave.>. A durable pull consumer named
   wave-<run-id> filters hive.v1.wave.<run-id>.completed.> ; nothing pulls it, so
   its num_pending == completion events observed for the run.

   Lives in the hive-agent addon (owner of the ling-wave surface) and reaches the
   host live NATS Connection through `hive-agent.host.ports`, which the host
   injects at addon init — this namespace names no hive-mcp namespace and loads
   in a JVM that has none. Every op takes an explicit io.nats.client.Connection;
   the live paths default to the host connection."
  (:require [hive-agent.host.ports :as host])
  (:import [io.nats.client Connection]
           [io.nats.client.api StreamConfiguration StorageType RetentionPolicy
                               ConsumerConfiguration AckPolicy]))

(def stream-name "HIVE_WAVE")
(def wave-subjects "hive.v1.wave.>")

(defn live-conn
  "The host process live NATS Connection, or nil when disconnected.

   Read through `hive-agent.host.ports`, not through a hive-mcp namespace: the
   host injects itself at addon init, so this file compiles and tests without
   hive-mcp on the classpath."
  ^Connection []
  (host/live-nats-connection))

(defn consumer-name [run-id] (str "wave-" run-id))

(defn ensure-stream!
  "Idempotently ensure the HIVE_WAVE file/limits stream exists. Returns :ok."
  [^Connection conn]
  (let [jsm (.jetStreamManagement conn)]
    (try
      (.addStream jsm (-> (StreamConfiguration/builder)
                          (.name stream-name)
                          (.subjects (into-array String [wave-subjects]))
                          (.storageType StorageType/File)
                          (.retentionPolicy RetentionPolicy/Limits)
                          (.build)))
      (catch Exception _ nil))
    :ok))

(defn ensure-consumer!
  "Idempotently ensure the per-run counting consumer wave-<run-id> exists,
   filtering hive.v1.wave.<run-id>.completed.> . Returns the consumer name."
  [^Connection conn run-id]
  (let [jsm   (.jetStreamManagement conn)
        cname (consumer-name run-id)]
    (.addOrUpdateConsumer jsm stream-name
      (-> (ConsumerConfiguration/builder)
          (.durable cname)
          (.filterSubject (str "hive.v1.wave." run-id ".completed.>"))
          (.ackPolicy AckPolicy/Explicit)
          (.build)))
    cname))

(defn latch-state
  "Read the completion latch for run-id. Returns
   {:run-id :consumer :done :expected :pending :complete?}.
   :done = consumer num_pending; :pending = max(0, expected-done)."
  [^Connection conn run-id expected]
  (let [jsm   (.jetStreamManagement conn)
        cname (consumer-name run-id)
        done  (try (.getNumPending (.getConsumerInfo jsm stream-name cname))
                   (catch Exception _ 0))
        exp   (long (or expected 0))]
    {:run-id run-id :consumer cname :done done
     :expected exp :pending (max 0 (- exp done)) :complete? (>= done exp)}))

(defn provision!
  "Ensure stream + per-run consumer, then return the initial latch-state.
   Call at wave DISPATCH time (expected = member count) so the consumer exists
   before completions arrive. 2-arity uses the host connection."
  ([run-id expected] (provision! (live-conn) run-id expected))
  ([^Connection conn run-id expected]
   (when (nil? conn) (throw (ex-info "no NATS connection" {:run-id run-id})))
   (ensure-stream! conn)
   (ensure-consumer! conn run-id)
   (latch-state conn run-id expected)))

(defn watch
  "One-shot latch read over the host connection.
   nil connection -> {:run-id run-id :error :no-connection}."
  [run-id expected]
  (if-let [c (live-conn)]
    (latch-state c run-id expected)
    {:run-id run-id :error :no-connection}))
