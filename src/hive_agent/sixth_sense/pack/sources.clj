;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.pack.sources
  "Reading the sources of `ss pack`, all at once and for a bounded time.

   A source is {:name words :read 0-arity}. It has failed when it throws,
   answers nil, or takes longer than the bound; an empty answer is an answer. A
   failed source is named, so nobody takes silence for \"there is nothing\"."
  (:require [clojure.string :as str]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.pleas :as pleas]
            [hive-agent.swarm.wip-queue :as wip-queue]
            [hive-agent.swarm.wip-queue.host :as host]
            [hive-dsl.resolve :refer [try-resolve]]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def timeout-ms
  "How long the sources have to answer, all together."
  1000)

;; =============================================================================
;; The sources
;; =============================================================================

(defn registry-rows
  "Every row of the host swarm registry, the dead and stale ones too: they still
   name a parent. nil when there is no registry."
  []
  (when-let [all (try-resolve 'hive-mcp.swarm.datascript.queries/get-all-slaves)]
    (vec (all :include-stale? true))))

(defn- wave-roots
  "The ids of `rows` that are roots of live waves. A host that never loaded the
   waves has none, and asking would load them, which takes seconds."
  [rows]
  (if (find-ns 'hive-agent.swarm.ling-wave)
    (into #{} (comp (map :slave/id) (filter host/wave-root?)) rows)
    #{}))

(defn- registry []
  (when-let [rows (registry-rows)]
    {:rows rows :wave-roots (wave-roots rows)}))

(defn- open-asks
  "The asks the host still holds open. A pending ask that is a plea is read from
   the lease."
  []
  (when-let [asks (collect/host-pending-asks)]
    (into []
          (keep (fn [[id {:keys [kind agent-id question] :as ask}]]
                  (when (and agent-id (not= pleas/plea-kind kind))
                    {:id (str id) :agent (str agent-id) :question (some-> question str)
                     :at (api/ask-time ask)})))
          @asks)))

(defn- queue
  "The spawns that wait for a place, or start from the line. The line itself is
   read only when there is one."
  []
  (let [asked (wip-queue/asked-children)
        place (when (seq asked)
                (into {} (map (juxt :name identity)) (wip-queue/waiting-rows (wip-queue/default-port))))]
    (mapv #(merge % (select-keys (get place (:id %)) [:place :waiting-s])) asked)))

(defn default-sources []
  {:registry {:name "the swarm registry" :read registry}
   :leases   {:name "the turn leases" :read ledger/entries}
   :beats    {:name "the pulse" :read api/raw-beats}
   :senses   {:name "the sense log" :read #(api/recent {:limit Integer/MAX_VALUE :receptor {}})}
   :runs     {:name "the finished runs" :read finished/all}
   :spawners {:name "the record of spawns" :read finished/parent-links}
   :asks     {:name "the open asks" :read open-asks}
   :queue    {:name "the spawn queue" :read queue}})

;; =============================================================================
;; Reading them
;; =============================================================================

(defn- attempt
  "{:value v} or {:failed why} of one source."
  [{:keys [name read]}]
  (try
    (if-some [value (read)] {:value value} {:failed (str name " cannot be read")})
    (catch Throwable t
      (log/warn t "[pack] a source cannot be read:" name)
      {:failed (str name " cannot be read")})))

(defonce ^:private in-flight
  ;; source name -> {:answer promise :since nanos :thread Thread}, from the start
  ;; of a reading until its thread has really ended.
  (atom {}))

(defn- start!
  "Read `source` on a thread of its own, which `reading` describes."
  [{:keys [name] :as source} {:keys [answer thread]}]
  (deliver thread
           (doto (Thread. ^Runnable (bound-fn []
                                      (try (deliver answer (attempt source))
                                           (finally (swap! in-flight dissoc name))))
                          (str "pack-source " name))
             (.setDaemon true)
             (.start))))

(defn- reading-of
  "The reading of `source` in flight, started now when there is none: one that
   hangs costs one thread, however often it is asked for."
  [{:keys [name] :as source}]
  (let [fresh   {:answer (promise) :thread (promise) :since (System/nanoTime)}
        reading (get (swap! in-flight #(if (contains? % name) % (assoc % name fresh))) name)]
    (when (identical? fresh reading) (start! source reading))
    reading))

(defn- await-answer
  "The answer of `reading`, or that `source` was too slow. A slow one is told to
   stop; it holds nobody up. One that was late for an earlier call is late at
   once, for what it answers now could be old."
  [{:keys [name]} {:keys [answer thread since]} {:keys [asked deadline limit]}]
  (let [left (max 0 (- deadline (System/nanoTime)))
        got  (if (< limit (- asked since))
               ::late
               (deref answer (long (Math/ceil (/ left 1e6))) ::late))]
    (if (= ::late got)
      (do (.interrupt ^Thread @thread)
          {:failed (str name " did not answer in time")})
      got)))

(defn read-all
  "{:values {source-key value} :failed [words]} of `sources`, read at once within
   `limit-ms`. Two calls at the same time share a reading (`reading-of`)."
  ([sources] (read-all sources timeout-ms))
  ([sources limit-ms]
   (let [limit    (* 1000000 (long limit-ms))
         asked    (System/nanoTime)
         clock    {:asked asked :limit limit :deadline (+ asked limit)}
         readings (mapv (fn [[k source]] [k source (reading-of source)]) sources)
         answers  (mapv (fn [[k source reading]] [k (await-answer source reading clock)]) readings)]
     {:values (into {} (keep (fn [[k {:keys [value]}]] (when (some? value) [k value]))) answers)
      :failed (into [] (keep (comp :failed second)) answers)})))

(def Source [:map [:name [:and :string [:fn (complement str/blank?)]]] [:read ifn?]])

(m/=> read-all [:function
                [:=> [:cat [:map-of :keyword Source]] :map]
                [:=> [:cat [:map-of :keyword Source] :int] :map]])
