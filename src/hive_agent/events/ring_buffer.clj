(ns hive-agent.events.ring-buffer
  "In-memory bounded circular buffer for hive-agent events, keyed by agent-id.

   Storage shape:
     {agent-id {:capacity N
                :dropped  N
                :entries  PersistentQueue<entry>}}

   where each entry is `[event-id payload]` with `:event/recorded-at` injected
   into payload at append time.

   API:
   - (append! agent-id event-v) — push, drop oldest when full.
   - (tail agent-id n)          — last n entries (default 50).
   - (dump agent-id)            — full buffer copy (vector).
   - (stats agent-id)           — {:size :capacity :dropped :first-ts :last-ts}.
   - (clear! agent-id)          — reset one agent's buffer.
   - (clear-all!)               — reset everything (for tests).

   Capacity defaults to 1024 entries per agent and is overridable via
   `HIVE_AGENT_EVENT_BUFFER_SIZE` env var. Thread-safe via swap! over a
   single defonce'd atom — concurrent appends/agents cost one CAS per op.

   The buffer is observability infrastructure: it must not throw on
   degenerate input (nil agent-id, nil event-v, etc). Callers from the
   `hive-agent.events.observers` ns are wrapped by hive-events emit!,
   which itself catches throwables, but we keep this ns defensive too."
  (:import (clojure.lang PersistentQueue)
           (java.time Instant))
  (:require [hive-dsl.bounded-atom :as ba]))

;; =============================================================================
;; Capacity resolution
;; =============================================================================

(def ^:private default-capacity 1024)

(defn- env-capacity
  "Resolve buffer capacity from `HIVE_AGENT_EVENT_BUFFER_SIZE` env var, falling
   back to `default-capacity` when unset, blank, or non-positive."
  []
  (let [raw (System/getenv "HIVE_AGENT_EVENT_BUFFER_SIZE")]
    (or (when (and raw (not (.isBlank ^String raw)))
          (try
            (let [n (Long/parseLong (.trim ^String raw))]
              (when (pos? n) n))
            (catch NumberFormatException _ nil)))
        default-capacity)))

(defn capacity
  "Currently effective capacity (resolved from env or default)."
  []
  (env-capacity))

;; =============================================================================
;; Storage
;; =============================================================================

(defonce ^:private buffers
  ;; Bounded outer map: agent-id -> {:data buffer :created-at T :last-accessed T}.
  ;; Per-agent buffers were always bounded (a PersistentQueue capped at :capacity);
  ;; the UNbounded growth was the agent-id KEY SET — `clear!` is event-driven and
  ;; leaks one buffer per agent on crash/abandonment. LRU + idle-TTL caps the key
  ;; set: `append!` stamps :created-at = now, so TTL measures idle-since-last-event.
  ;; enforce-capacity evicts expired buffers on every append (eager); the global
  ;; sweep scheduler reclaims fully-idle ones (see kanban HEAP-SWEEP-SCHEDULER).
  (let [env-long (fn [k d]
                   (let [raw (System/getenv k)]
                     (or (when (and raw (not (.isBlank ^String raw)))
                           (try (let [n (Long/parseLong (.trim ^String raw))]
                                  (when (pos? n) n))
                                (catch NumberFormatException _ nil)))
                         d)))]
    (doto (ba/bounded-atom
            {:max-entries     (env-long "HIVE_AGENT_EVENT_MAX_AGENTS" 256)
             :ttl-ms          (env-long "HIVE_AGENT_EVENT_IDLE_TTL_MS" 1800000)
             :eviction-policy :lru
             :name            "agent-event-buffers"})
      (ba/register-sweepable! :hive-agent/event-buffers))))

(defn- empty-buffer
  [cap]
  {:capacity cap
   :dropped  0
   :entries  PersistentQueue/EMPTY})

;; =============================================================================
;; Append
;; =============================================================================

(defn- stamp-event
  "Wrap the event's payload with `:event/recorded-at`. Pure."
  [event-v]
  (let [event-id (first event-v)
        payload  (second event-v)
        stamped  (cond
                   (map? payload) (assoc payload :event/recorded-at (Instant/now))
                   (nil? payload) {:event/recorded-at (Instant/now)}
                   :else          {:event/payload payload
                                   :event/recorded-at (Instant/now)})]
    [event-id stamped]))

(defn- append-entry
  "Pure update on a single buffer slot. Drops oldest when full."
  [{:keys [capacity dropped entries] :as buf} entry]
  (if (>= (count entries) capacity)
    {:capacity capacity
     :dropped  (inc dropped)
     :entries  (conj (pop entries) entry)}
    (assoc buf :entries (conj entries entry))))

(defn append!
  "Append a `[event-id payload]` vector to `agent-id`'s buffer.
   Returns the stamped entry. Returns nil for invalid input.

   Atomic per-agent via a single `bounded-swap!`: the outer map is LRU+TTL
   bounded, and :created-at is restamped each append so an idle (dead) agent's
   buffer ages out while an active one stays live."
  [agent-id event-v]
  (when (and agent-id (vector? event-v) (seq event-v))
    (let [cap     (capacity)
          stamped (stamp-event event-v)]
      (ba/bounded-swap!
       buffers
       (fn [m]
         (let [buf (or (:data (get m agent-id)) (empty-buffer cap))
               now (System/currentTimeMillis)]
           (assoc m agent-id {:data          (append-entry buf stamped)
                              :created-at    now
                              :last-accessed now}))))
      stamped)))

;; =============================================================================
;; Read
;; =============================================================================

(defn dump
  "Full ordered copy of `agent-id`'s buffer as a vector. Empty when missing."
  [agent-id]
  (vec (:entries (ba/bget buffers agent-id) PersistentQueue/EMPTY)))

(defn tail
  "Last `n` entries for `agent-id` (default 50). Returns a vector."
  ([agent-id] (tail agent-id 50))
  ([agent-id n]
   (let [all (dump agent-id)
         n   (max 0 (long (or n 50)))]
     (if (>= n (count all))
       all
       (vec (take-last n all))))))

(defn- recorded-at
  [entry]
  (some-> entry second :event/recorded-at))

(defn stats
  "Return `{:size :capacity :dropped :first-ts :last-ts}` for `agent-id`,
   or nil when no buffer exists."
  [agent-id]
  (when-let [buf (ba/bget buffers agent-id)]
    (let [{:keys [capacity dropped entries]} buf
          v (vec entries)]
      {:size     (count v)
       :capacity capacity
       :dropped  dropped
       :first-ts (recorded-at (first v))
       :last-ts  (recorded-at (peek v))})))

;; =============================================================================
;; Reset
;; =============================================================================

(defn clear!
  "Drop the buffer for `agent-id`."
  [agent-id]
  (ba/bounded-swap! buffers dissoc agent-id)
  nil)

(defn clear-all!
  "Drop every buffer. Test-only."
  []
  (ba/bclear! buffers)
  nil)

(defn known-agents
  "Set of agent-ids currently tracked. Useful for stats sweeps."
  []
  (set (ba/bkeys buffers)))
