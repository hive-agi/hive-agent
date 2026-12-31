;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.transcript.handlers
  "Transcript event handlers + effects — re-frame style, owned by hive-agent.

   Moved here from hive-mcp.events.handlers.transcript on 2026-05-08
   (DIP: hive-mcp must not own hive-agent's domain events). Auto-
   registers on namespace load via the bottom-of-file defonce, so any
   code path that requires the transcript sweeper / split-store /
   datalevin-store transitively wires the handlers — no manual call
   required from hive-mcp.

   ## Events handled

   - :transcript/entry-recorded   loop/core record-turn → append entry
   - :transcript/session-started  agent session begin → ensure store
   - :transcript/session-ended    agent session end → close store
   - :transcript/embed-pending    drain (multi handler at
                                  hive-agent.events.handlers does the
                                  real work via dispatch-multi; the
                                  re-frame drain just consumes the
                                  router's bounded chan so pending-puts
                                  can't accumulate — see incident
                                  an earlier report)
   - :transcript/embed-ready      drain (same rationale)
   - :transcript/embed-failed     drain (same rationale)

   ## Effects

   - :transcript-append!        append entry to ITranscriptStore
   - :transcript-ensure-store!  construct + register configured store
   - :transcript-close!         deregister + close store

   ## Why the store-registry lives here

   Earlier the registry lived in hive-mcp; hive-agent reached back via
   `requiring-resolve` from sweeper / fx / mcp_tools — a DIP inversion.
   Now the registry is owned by hive-agent and hive-mcp consumes only
   public surface (if needed) via requiring-resolve in the opposite
   direction (which is fine — hive-mcp depends on hive-agent already)."
  (:require [hive.events :as ev]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-agent.loop.transcript.decorators :as decorators]))

;; =============================================================================
;; Store Registry (agent-id → ITranscriptStore atom)
;; =============================================================================

(defonce ^:private store-registry (atom {}))

(defn get-store
  "Look up active transcript store for agent-id. Returns nil if none."
  [agent-id]
  (:store (get @store-registry agent-id)))

(defn register-store!
  "Register an ITranscriptStore for an agent-id. Stamps registration + activity
   time so the orphan-store sweep can reclaim stores whose session-ended event
   was lost (crash/abort)."
  [agent-id store]
  (let [now (System/currentTimeMillis)]
    (swap! store-registry assoc agent-id
           {:store store :registered-at now :last-activity now}))
  store)

(defn deregister-store!
  "Remove and return the store for agent-id."
  [agent-id]
  (let [store (:store (get @store-registry agent-id))]
    (swap! store-registry dissoc agent-id)
    store))

(defn store-registry-snapshot
  "Return [[agent-id store] ...] snapshot of currently registered transcript
   stores (stores unwrapped from their activity-tracking envelope). Used by the
   SplitTranscriptStore sweeper to enumerate stores without coupling to the
   private registry atom."
  []
  (mapv (fn [[agent-id entry]] [agent-id (:store entry)]) @store-registry))

(defn touch-store!
  "Refresh the activity timestamp for agent-id's store. Called on each append so
   an actively-recording session is never seen as orphaned. No-op when no store
   is registered."
  [agent-id]
  (swap! store-registry
         (fn [reg]
           (if (contains? reg agent-id)
             (assoc-in reg [agent-id :last-activity] (System/currentTimeMillis))
             reg)))
  nil)

;; =============================================================================
;; Handlers (re-frame style)
;; =============================================================================

(defn handle-entry-recorded
  "Append one transcript entry, creating the store lazily if the session-started
   event was missed or its store was swept.

   Event data:
   {:agent-id   string
    :project-id string (optional) — the ling's project scope
    :turn       int
    :role       keyword
    :content    string
    :cost-usd   double
    :tool-calls vec (optional)}

   Produces effects:
   - :transcript-append! — Write to ITranscriptStore

   The lazy path forwards :project-id, so a store re-created here lands in the
   SAME partition as one created by :transcript/session-started. Forwarding
   only :agent-id would file the agent under `default-project-id` whenever the
   lazy path won the race, which is a store whose location depends on timing.

   An agent whose store a decorator refused produces NO effect: the entry is
   dropped (logged without content), never lazily re-created."
  [_coeffects [_ {:keys [agent-id project-id] :as entry-data}]]
  (cond
    (decorators/refused? agent-id)
    {:log {:level :debug
           :message (format "[transcript] Dropping turn %s for %s: store refused"
                            (:turn entry-data) agent-id)}}

    (get-store agent-id)
    {:transcript-append! entry-data
     :log {:level :debug
           :message (format "[transcript] Recording turn %s for %s"
                            (:turn entry-data) agent-id)}}

    :else
    ;; No store registered — create one lazily then re-dispatch
    {:transcript-ensure-store! {:agent-id agent-id :project-id project-id}
     :dispatch [:transcript/entry-recorded entry-data]
     :log {:level :info
           :message (format "[transcript] Lazy-creating transcript store for %s" agent-id)}}))

(defn handle-session-started
  "Create and register the configured transcript store for a new agent session.

   Event data:
   {:agent-id string
    :model    string
    :task     string (first 200 chars)}

   Produces effects:
   - :transcript-ensure-store! — Create/connect the configured store"
  [_coeffects [_ {:keys [agent-id] :as session-data}]]
  {:transcript-ensure-store! session-data
   :log {:level :info
         :message (format "[transcript] Session started for %s (model=%s)"
                          agent-id (:model session-data))}})

(defn handle-session-ended
  "Close and deregister transcript store for ended agent session.

   Event data:
   {:agent-id string
    :turns    int
    :outcome  keyword (:outcome/completed etc)}

   Produces effects:
   - :transcript-close! — Close ITranscriptStore, release resources"
  [_coeffects [_ {:keys [agent-id turns outcome]}]]
  {:transcript-close! {:agent-id agent-id}
   :log {:level :info
         :message (format "[transcript] Session ended for %s (%d turns, %s)"
                          agent-id (or turns 0) (or outcome :unknown))}})

(defn- handle-noop-drain
  "Drain handler for re-frame `dispatch` of :transcript/embed-{pending,
   ready,failed}. The actual processing lives in
   hive-agent.events.handlers (multi-dispatch path); this drain exists
   only because the sweeper uses re-frame `dispatch` instead of
   `dispatch-multi`, and registering a re-frame handler keeps the
   bounded event-queue from accumulating pending-puts (incident
   an earlier report)."
  [_coeffects [event-id _payload]]
  (log/trace "transcript: drained re-frame event" event-id)
  {})

;; =============================================================================
;; Effects
;; =============================================================================

(defn- make-fallback-store
  "Last-resort store when the configured backend could not be constructed:
   Datalevin, then JSONL.

   The terminal arm MUST be a DIFFERENT backend from the configured one. It
   used to retry Datahike here, which was the last thing keeping Datahike
   reachable after the switch to Datalevin; but a chain that merely retries
   the backend that just failed returns nil, `handle-transcript-ensure-store!`
   then registers nothing, and the turn is silently unrecorded. JSONL is the
   arm that cannot fail for the same reason the first one did."
  [agent-id]
  (letfn [(construct [sym]
            (r/rescue nil
              (let [make-fn (requiring-resolve sym)
                    res     (make-fn {:agent-id agent-id})]
                (if (and (map? res) (contains? res :ok))
                  (:ok res)
                  (do (log/warn "[transcript] fallback store creation returned non-ok"
                                {:backend sym :result res})
                      nil)))))]
    (or (construct 'hive-agent.loop.transcript.datalevin-store/make-store)
        (do (log/warn "[transcript] Datalevin fallback failed, falling back to jsonl")
            (construct 'hive-agent.loop.transcript.jsonl-writer/make-store)))))

(defn handle-transcript-append!
  "Effect: append entry to ITranscriptStore."
  [{:keys [agent-id turn role content cost-usd tool-calls] :as data}]
  (when-let [store (get-store agent-id)]
    (touch-store! agent-id)
    (r/rescue nil
      (let [normalize-fn (requiring-resolve 'hive-agent.loop.transcript.store/normalize-entry)
            append-fn    (requiring-resolve 'hive-agent.loop.transcript.store/append-entry!)
            entry        (normalize-fn (merge {:role       (name (or role :unknown))
                                               :content    (or content "")
                                               :tool_calls (or tool-calls [])}
                                              (select-keys data [:thinking :tool-call-id :tool-name
                                                                 :ok? :duration-ms :kanban-task-id]))
                                       {:agent-id agent-id
                                        :turn     (or turn 0)
                                        ;; nil = unpriced: kept nil so the
                                        ;; entry carries no cost, never 0.0.
                                        :cost-usd (if (contains? data :cost-usd) cost-usd 0.0)})
            res          (append-fn store entry)]
        ;; The one place the card marker is written, for every store kind
        ;; with a location on disk (card-marker/store-location).
        (when (and (r/ok? res) (:transcript/kanban-task-id entry))
          (let [mark! (requiring-resolve 'hive-agent.loop.transcript.card-marker/mark!)]
            (mark! store (:transcript/kanban-task-id entry))))
        res))))

(defn- transcript-embed-fn
  "Build the `:embed-fn` callback fed to QdrantTranscriptStore.
   Soft-deps `hive-mcp.embeddings.service` so this ns stays importable
   without it (returns nil → SplitTranscriptStore never picks split path).
   Reaching INTO hive-mcp here is intentional and DIP-allowed — hive-mcp
   provides embedding as infrastructure that hive-agent's split store
   may consume."
  []
  (when-let [emb (try (requiring-resolve 'hive-mcp.embeddings.service/embed-for-collection)
                       (catch Throwable _ nil))]
    (let [coll-fn (try (requiring-resolve 'hive-agent.config/resolve-transcript-embedding-collection)
                       (catch Throwable _ nil))
          coll    (or (when coll-fn (coll-fn)) "hive_mcp_memory")]
      (fn embed [text] (emb coll (str text))))))

(defn- make-store-from-config
  "Resolve the backend per config.edn / env, construct via the canonical
   tstore/make-store factory, and inject :embed-fn for the split path.

   `project-id` partitions the store directory ABOVE the per-agent partition
   (<root>/<project-id>/<agent-id>/). nil collapses to layout's
   `default-project-id`, which is the pre-partition behaviour.

   Falls back to the Datalevin→JSONL chain on any Result/err so a deployment
   never loses persistence just because the preferred backend is unavailable."
  ([agent-id] (make-store-from-config agent-id nil))
  ([agent-id project-id]
   (let [resolve-backend! (try (requiring-resolve 'hive-agent.config/resolve-transcript-backend)
                               (catch Throwable _ nil))
         make-fn          (try (requiring-resolve 'hive-agent.loop.transcript.store/make-store)
                               (catch Throwable _ nil))
         resolve-coll!    (try (requiring-resolve 'hive-agent.config/resolve-transcript-qdrant-collection)
                               (catch Throwable _ nil))
         backend          (when resolve-backend! (resolve-backend! :datalevin))
         opts             (cond-> {:agent-id agent-id}
                            project-id (assoc :project-id project-id)

                            (= backend :split-qdrant-datalevin)
                            (assoc :embed-fn        (transcript-embed-fn)
                                   :collection-name (when resolve-coll! (resolve-coll!))))
         attempt          (when (and make-fn backend) (make-fn backend opts))]
     (cond
       (and (map? attempt) (contains? attempt :ok)) (:ok attempt)
       :else
       (do (log/warn "[transcript] configured backend unavailable — falling back to datalevin→jsonl"
                     {:backend backend
                      :error   (when (map? attempt) (:error attempt))})
           (make-fallback-store agent-id))))))

(defn decorate-store
  "Run the registered store decorators (hive-agent.loop.transcript.decorators)
   over a freshly constructed `store`. Returns (r/ok store') or the refusal
   Result. On refusal the plain store is closed, the agent is marked refused
   and the refusal is logged by decorator id and agent id only, never entry
   content. `decorators` defaults to the registry."
  ([agent-id project-id store]
   (decorate-store (decorators/store-decorators) agent-id project-id store))
  ([decs agent-id project-id store]
   (let [res (decorators/apply-store-decorators
              decs {:agent-id agent-id :project-id project-id :store store})]
     (when (r/err? res)
       (decorators/mark-refused! agent-id)
       (r/rescue nil
         (let [close-fn (requiring-resolve 'hive-agent.loop.transcript.store/close!)]
           (close-fn store)))
       (log/warn "[transcript] store refused by decorator; agent's exchange will not be persisted"
                 {:agent-id agent-id :decorator (:decorator res) :cause (:cause res)}))
     res)))

(defn handle-transcript-ensure-store!
  "Effect: construct the configured ITranscriptStore (per
   `hive-agent.config/resolve-transcript-backend`), pass it through the
   registered store decorators, and register the result.

   `:project-id` on the effect map partitions the store directory
   (<root>/<project-id>/<agent-id>/). Absent, the agent files under
   layout's `default-project-id`.

   Honors :split-qdrant-datalevin (injects :embed-fn from hive-mcp's
   embedding service). Falls back to Datalevin→JSONL on any Result/err so
   existing deployments stay working.

   Fail closed: when a decorator refuses, NO store is registered and the agent
   is marked refused (decorators/refused?); an already-refused agent is never
   constructed a store again."
  [{:keys [agent-id project-id]}]
  (when (and agent-id
             (not (get-store agent-id))
             (not (decorators/refused? agent-id)))
    (when-let [store (make-store-from-config agent-id project-id)]
      (let [res (decorate-store agent-id project-id store)]
        (when (r/ok? res)
          (let [store' (:ok res)]
            (register-store! agent-id store')
            (log/info "[transcript] store registered" {:agent-id   agent-id
                                                       :project-id project-id
                                                       :store      (some-> store' class .getName)})))))))

(defn handle-transcript-close!
  "Effect: close and deregister store, and forget a decorator refusal for the
   agent (a later lazy create re-runs the decorators, so this stays closed)."
  [{:keys [agent-id]}]
  (decorators/clear-refused! agent-id)
  (when-let [store (deregister-store! agent-id)]
    (r/rescue nil
      (let [close-fn (requiring-resolve 'hive-agent.loop.transcript.store/close!)]
        (close-fn store)))))

(defn orphaned-agent-ids
  "Agent-ids whose transcript store should be reclaimed. By default an agent is
   orphaned when idle (no append) longer than `:age-ms` (default 1h) — generous
   because a false positive self-heals: the next :transcript/entry-recorded
   lazily re-creates the store from its on-disk DB with no data loss. Inject
   `:live?-fn` (agent-id -> bool) to plug a real session-liveness signal instead
   of the idle heuristic (DIP/OCP seam)."
  ([] (orphaned-agent-ids {}))
  ([{:keys [age-ms now-ms live?-fn]
     :or   {age-ms 3600000}}]
   (let [now (or now-ms (System/currentTimeMillis))]
     (into []
           (comp (remove (fn [[agent-id entry]]
                           (if live?-fn
                             (live?-fn agent-id)
                             (< (- now (or (:last-activity entry)
                                           (:registered-at entry)
                                           now))
                                age-ms))))
                 (map key))
           @store-registry))))

(defn sweep-orphan-stores!
  "Fallback reclamation for transcript stores whose `:transcript/session-ended`
   event was never delivered (crash/abort) and so leaked in the registry with an
   open Datahike/Datalevin/Qdrant handle. Reuses `handle-transcript-close!`
   (idempotent deregister + close!) so the resource is released, not merely
   GC-dropped. Race-safe vs a real session-ended (dissoc is atomic; the loser
   closes nothing). Returns {:closed n :remaining n}."
  ([] (sweep-orphan-stores! {}))
  ([opts]
   (let [orphans (orphaned-agent-ids opts)]
     (doseq [agent-id orphans]
       (r/rescue nil (handle-transcript-close! {:agent-id agent-id})))
     (let [remaining (count @store-registry)]
       (when (seq orphans)
         (log/info "[transcript] orphan-store sweep reclaimed leaked stores"
                   {:closed (count orphans) :remaining remaining}))
       {:closed (count orphans) :remaining remaining}))))

;; =============================================================================
;; Auto-registration
;;
;; defonce ensures registration happens exactly once, on first load of this
;; namespace. Any code path that requires the transcript pipeline (sweeper,
;; split-store, datalevin-store, mcp_tools, events.fx) wires the handlers
;; transitively — no manual init step from hive-mcp.
;; =============================================================================

(defn register!
  "Register transcript event handlers and effects with hive.events.
   Idempotent via the surrounding defonce; tests that need a fresh
   registration call this directly after `(reset! ...)`-ing handler
   registry."
  []
  (ev/reg-event-fx :transcript/entry-recorded  handle-entry-recorded)
  (ev/reg-event-fx :transcript/session-started handle-session-started)
  (ev/reg-event-fx :transcript/session-ended   handle-session-ended)

  (ev/reg-event-fx :transcript/embed-pending handle-noop-drain)
  (ev/reg-event-fx :transcript/embed-ready   handle-noop-drain)
  (ev/reg-event-fx :transcript/embed-failed  handle-noop-drain)

  (ev/reg-fx :transcript-append!       handle-transcript-append!)
  (ev/reg-fx :transcript-ensure-store! handle-transcript-ensure-store!)
  (ev/reg-fx :transcript-close!        handle-transcript-close!))

;; Deliberately NOT `(defonce registered (register!))`.
;;
;; `reg-fx` and `reg-event-fx` capture the function VALUE, so the registry
;; holds the closure that existed when this form ran. clj-reload preserves
;; `defonce`, which means a guarded registration never re-runs: the namespace
;; reloads, the vars carry the new code, and the registry keeps invoking the
;; old closure. Every signal reports success and the behaviour does not change.
;; Measured 2026-09-16.
;;
;; A bare call re-runs on every load, and both registrations are last-writer-
;; wins, so re-registering is the whole fix. `hive.events/stale-registrations`
;; is the detector for the sites that cannot do this.
(register!)