(ns hive-agent.crdts.presence
  "T8 Presence registry — ORMap-backed announce/discover.

   A presence registry tracks live peers in the swarm. Each peer announces
   itself with `{:peer-id :persona-id :capabilities :timestamp}` metadata.
   Other peers discover via `peers` (point-in-time snapshot) and
   `subscribe-changes!` (push notifications).

   ## Convergence

   State is stored in `hive-agent.crdts.ormap`. Concurrent
   announce/depart from disjoint peers commute: ORMap's tag-based
   observed-remove semantics guarantee an `assoc` from peer-A is not
   tombstoned by a `dissoc` peer-B issued before observing A. Convergence
   per VISION axiom tight-before-composed:
   ORMap merge tested standalone (`crdts/ormap_property_test.clj`); this
   ns wires events on top.

   ## Event emission

   Local `announce!` and `depart!` emit `:presence/announced` and
   `:presence/departed` immediately (the local peer always observes its
   own change). Remote merges arriving via `merge-remote!` diff the
   pre/post snapshots and emit one event per appearance/disappearance.

   ## Wire seam

   Replication is left to a transport layer (see
   `hive-agent.crdts.transport`). Per tight-before-composed: this ns is
   transport-agnostic; tests drive merge directly. T9+ will wire
   `IPeerTransport` subscribers to forward state diffs."
  (:require [hive-agent.crdts.ormap         :as ormap]
            [hive-agent.events.dispatch     :as dispatch]
            [hive-agent.events.builders     :as builders]
            [hive-dsl.result                :as r]))

;; -----------------------------------------------------------------------------
;; Protocol
;; -----------------------------------------------------------------------------

(defprotocol IPresenceRegistry
  "Pluggable presence registry. Backed by ORMap today; future impls may use
   a CRDT-backed datalog index or a learned coordination policy."
  (announce!         [this peer-id metadata]
    "Add (peer-id, metadata) to the registry. Emits :presence/announced.")
  (depart!           [this peer-id reason]
    "Remove peer-id. Emits :presence/departed.")
  (peers             [this]
    "Point-in-time snapshot: `{peer-id metadata}`.")
  (subscribe-changes! [this cb]
    "Register `cb` invoked on every change with
     `[event-id payload]` (the event-vector). Returns the cb token.")
  (merge-remote!     [this remote-state]
    "Merge a remote ORMap state. Emits announce/depart events for the
     diff. Used by transport adapters."))

;; -----------------------------------------------------------------------------
;; Helpers
;; -----------------------------------------------------------------------------

(defn- ok!
  "Unwrap a Result, throwing on err. Mirrors ormap-property-test helper."
  [res]
  (if (r/ok? res)
    (:ok res)
    (throw (ex-info "presence registry op failed" res))))

(defn- emit-and-fanout!
  "Emit `event-v` through hive-events and fan-out to local subscribers.
   Local subs see the event even when no global handler is registered —
   this is the discover path used by tests + transport adapters."
  [subscribers-atom event-v]
  (dispatch/emit! event-v)
  (doseq [cb @subscribers-atom]
    (try (cb event-v) (catch Throwable _ nil))))

(defn- diff-keys
  "Return [appeared disappeared] sets from old/new snapshot maps."
  [old-snap new-snap]
  (let [old-ks (set (keys old-snap))
        new-ks (set (keys new-snap))]
    [(clojure.set/difference new-ks old-ks)
     (clojure.set/difference old-ks new-ks)]))

;; -----------------------------------------------------------------------------
;; ORMap-backed implementation
;; -----------------------------------------------------------------------------

(defrecord ORMapPresence
  [state-atom        ;; atom of ormap state
   subscribers       ;; atom of vector cb fns
   self-peer-id]     ;; string/keyword — owning peer

  IPresenceRegistry
  (announce! [_ peer-id metadata]
    (let [event-v (builders/presence-announced
                   (assoc metadata :peer-id peer-id))]
      (swap! state-atom
             (fn [orm] (ok! (ormap/assoc orm peer-id metadata))))
      (emit-and-fanout! subscribers event-v)
      event-v))

  (depart! [_ peer-id reason]
    (let [event-v (builders/presence-departed
                   {:peer-id peer-id :reason reason})]
      (swap! state-atom
             (fn [orm] (ok! (ormap/dissoc orm peer-id))))
      (emit-and-fanout! subscribers event-v)
      event-v))

  (peers [_]
    (ok! (ormap/snapshot @state-atom)))

  (subscribe-changes! [_ cb]
    (swap! subscribers conj cb)
    cb)

  (merge-remote! [this remote-state]
    (let [old-snap (peers this)
          merged   (ok! (ormap/merge-states @state-atom remote-state))
          _        (reset! state-atom merged)
          new-snap (peers this)
          [appeared disappeared] (diff-keys old-snap new-snap)]
      ;; Emit announce for each newly-visible peer, departed for each
      ;; tombstoned-out peer. Order is deterministic (sorted) for test
      ;; reproducibility — readers care about set membership, not order.
      (doseq [pid (sort-by str appeared)]
        (let [md (get new-snap pid)
              event-v (builders/presence-announced
                       (assoc md :peer-id pid))]
          (emit-and-fanout! subscribers event-v)))
      (doseq [pid (sort-by str disappeared)]
        (let [event-v (builders/presence-departed
                       {:peer-id pid :reason :remote-removed})]
          (emit-and-fanout! subscribers event-v)))
      merged)))

(defn new-presence
  "Construct a fresh ORMap-backed presence registry owned by `self-peer-id`."
  [self-peer-id]
  (->ORMapPresence (atom (ormap/new-ormap))
                   (atom [])
                   self-peer-id))

(defn raw-state
  "Escape hatch for transport adapters that need to ship the underlying
   ORMap state on the wire. Returns the *current* ormap value (a plain
   Clojure map). Tests use this to drive `merge-remote!` between two
   registries without a transport in the loop."
  [^ORMapPresence registry]
  @(:state-atom registry))
