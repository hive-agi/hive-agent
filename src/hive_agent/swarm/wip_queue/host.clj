;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip-queue.host
  "What the line of waiting spawns (hive-agent.swarm.wip-queue) needs of the
   hosting hive-mcp. Every host var is resolved late, so this loads without one.
   Effects only; no rule of the line is decided here."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.events.shout-filters :as sf]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.sixth-sense.host-pressure :as host-pressure]
            [hive-agent.swarm.card-claims :as claims]
            [hive-agent.tools.caller :as caller]
            [hive-dsl.resolve :refer [try-resolve]]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-agent.loop.park-owner :as park-owner]
            [hive-agent.swarm.kinship :as kinship]))

(def config-key [:services :agent :swarm :admission])

(defn config
  "The raw config of the line, nil when there is none."
  []
  (try (when-let [get-in-config (try-resolve 'hive-mcp.config.core/get-in-config)]
         (get-in-config config-key))
       (catch Throwable _no-config nil)))

(defn snapshot
  "The last reading of the host: nil when the reader says nothing, :no-reader
   when none is configured."
  []
  (or (host-pressure/current)
      (when-not (:enabled? (host-pressure/configured)) :no-reader)))

(defn rows
  "The live registry rows, or nil when they cannot be read."
  []
  (try (when-let [all (try-resolve 'hive-mcp.swarm.datascript/get-all-slaves)] (vec (all)))
       (catch Throwable t (log/warn t "[wip-queue] the swarm registry cannot be read") nil)))

(defn wave-root?
  "Is `id` the registry row of a wave, which is no ling?"
  [id]
  (boolean (when-let [wave-of (try-resolve 'hive-agent.swarm.ling-wave/registered-wave-id)]
             (= id (wave-of id)))))

(defn- last-run
  "The id under which the ling `id` ran last: when its run parked, that of the
   latest successor that has begun since."
  [id]
  (or (when (= :parked (:termination (finished/lookup id)))
        (last (filter #(park-owner/resumed-from? id %) (finished/begun-after id))))
      id))

(defn ended
  "How the last run of the ling `id` ended: :killed, :ended, or nil while it
   runs. A parked run is not over: its successor goes on under another name, and
   the end of that one is the end of the ling. Runs are recorded under the plain
   name, so an instance name (`lead:123`) is read as that."
  [id]
  (when-let [id (if (finished/lookup id) id (kinship/canonical-id id))]
    (case (:termination (finished/lookup (last-run id)))
      (nil :parked) nil
      :aborted      :killed
      :ended)))

(defn card-taken
  "Why the card of a waiting `request` is not its own any more, or nil: it is
   done, or a live agent outside its lineage claims it. A card that cannot be
   read holds nobody back, because the host claims it again at the start."
  [{:keys [id card parent spawner ancestors]}]
  (when card
    (try
      (when-let [{:keys [read-card holder-live? same-session?]} (claims/host-ports)]
        (let [{:keys [status holder]} (read-card card)
              own?  (fn [who] (some #(or (= who %) (same-session? who %))
                                    (remove nil? (into [id parent spawner] ancestors))))]
          (cond
            (= "done" status)
            (str "the card " card " is done")

            (and holder (not (own? holder)) (holder-live? holder))
            (str "the card " card " is claimed by " holder))))
      (catch Exception e (log/warn e "[wip-queue] the card cannot be read") nil))))

(defn priority
  "The priority of the kanban card `card-id`, or nil."
  [card-id]
  (try (some-> (when-let [get-task (try-resolve 'hive-spi.kanban.registry/get-task)] (get-task card-id))
               :priority name keyword)
       (catch Throwable _unreadable nil)))

(def ^:private request-ctx-var 'hive-mcp.context.request/*request-ctx*)

(defn context
  "Who asks, as the host bound it to this call."
  []
  {:request (some-> (try-resolve request-ctx-var) deref)
   :ling-id caller/*ling-id*})

(defn spawner
  "Who asks for the spawn `params`, by the host's own reading: the id it records
   as :slave/spawned-by. nil when it knows nobody."
  [params]
  (when-let [spawner (try-resolve 'hive-mcp.tools.agent.spawn/spawner)]
    (not-empty (spawner params))))

(defn caller
  "Who makes this call, or nil: the ling whose tool call runs, else the host's
   reading, which believes a verified id before the one in `params`."
  [params]
  (or caller/*ling-id* (spawner params)))

(defn authority
  "What a ling that `asker` (nil: nobody known) spawns with `params` may do, by
   the rule the host itself spawns by: {:grant wire-or-nil :depth n} or
   {:refused why}. A host that cannot say refuses."
  [asker params]
  (try
    (if-let [decide (try-resolve 'hive-mcp.tools.agent.spawn/spawn-grant)]
      (select-keys (decide (or asker "") (:parent params) (:grant params)) [:grant :depth :refused])
      {:refused "this host cannot say what the new ling may do"})
    (catch Throwable t
      {:refused (str "what the new ling may do cannot be read: " (ex-message t))})))

(defn- json-map
  "The JSON object `text` holds, or nil."
  [text]
  (try (let [body (json/read-str (str text) :key-fn keyword)]
         (when (map? body) body))
       (catch Exception _not-json nil)))

(defn read-answer
  "The host's answer to a spawn: {:ok? true}, {:error s :retry-ms n :hold :heap}
   when the JVM heap is full, else {:error s}. Pure."
  [{:keys [isError text]}]
  (let [{:keys [success reason message error retry_after_s] :or {retry_after_s 60}} (json-map text)
        why (str (or message error text "the host gave no answer"))]
    (cond
      (and (true? success) (not isError)) {:ok? true}
      (= "heap-pressure" reason)          {:error why :retry-ms (* 1000 retry_after_s) :hold :heap}
      :else                               {:error why})))

(defn- rate-limit-hold
  "`answer` with the time to try again when the spawn gate refused `params`
   because the subscription is rate-limited."
  [{:keys [error] :as answer} params]
  (let [verdict (when (and error (str/includes? error "rate-limited"))
                  (when-let [judge (try-resolve 'hive-agent.swarm.spawn-gate/rate-limit-verdict)]
                    (judge :spawn params (ledger/snapshot) (ledger/*now*))))]
    (if-let [s (:retry-after-s verdict)]
      (assoc answer :retry-ms (* 1000 (long s)) :hold :rate-limit)
      answer)))

(def ^:dynamic *ticket*
  "The ticket of the queued spawn whose start runs on this thread, or nil. The
   line lets the spawn pass by it when the gate asks for a place once more."
  nil)

(defn ticket [] *ticket*)

(defn start!
  "Start a queued spawn as the call that queued it."
  [{:keys [params context ticket]}]
  (if-let [spawn! (try-resolve 'hive-mcp.tools.consolidated.agent/handle-gated-spawn)]
    (binding [caller/*ling-id* (:ling-id context)
              *ticket*         ticket]
      (with-bindings (if-let [v (try-resolve request-ctx-var)] {v (:request context)} {})
        (rate-limit-hold (read-answer (spawn! params)) params)))
    {:error "the host has no spawn path"}))

(defn shout! [{:keys [agent-id event-type] :as shout}]
  (sf/shout! shout
             (fn [_]
               (when-let [shout! (try-resolve 'hive-mcp.hivemind.core/shout!)]
                 (shout! agent-id event-type (dissoc shout :agent-id :event-type))))))

(m/=> read-answer [:=> [:cat [:maybe :map]]
                   [:map [:ok? {:optional true} :boolean] [:error {:optional true} :string]
                    [:retry-ms {:optional true} :int]
                    [:hold {:optional true} [:enum :heap :rate-limit]]]])
