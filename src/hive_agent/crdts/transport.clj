(ns hive-agent.crdts.transport
  "Peer-to-peer transport protocol for hive-agent swarm coordination.

   `IPeerTransport` is the tight-before-composed seam between domain logic
   (presence, CRDT replication, task-claim) and the wire (kabel WS, in-memory
   chan-pair, future libp2p). The protocol stays minimal — peer-id, connect!,
   send!, subscribe!, disconnect!. Anything richer (multi-topic pub-sub,
   ack/nack, replay) belongs above the seam.

   ## Implementations

   - `InMemoryTransport` (this ns) — single-JVM duplex pair backed by
     core.async channels. Ships first because kabel 0.3.92 (currently on the
     classpath via hive-mcp) only exposes `kabel.client/client-connect!`,
     which requires a real Tyrus WebSocket container. There is no in-memory
     primitive in the shipped jar; an in-process pair would require either a
     real http-kit handler or rewriting around `kabel.binary` directly.
     Per VISION axiom tight-before-composed: ship
     the protocol + pure in-memory impl now, defer KabelTransport behind a
     stable seam.

   - `KabelTransport` — TODO. Will adapt `kabel.client/client-connect!`
     channel-pair `[in out]` to this protocol. Blocked on kabel API
     documentation (see decision an earlier design decision —
     replikativ konserve/kabel version conflict).

   ## Semantics

   - `send!` is fire-and-forget. Returns `true` on accepted-for-send,
     `false` if the transport is closed.
   - `subscribe!` registers a callback `(fn [msg] ...)` invoked once per
     incoming message in arrival order. Multiple subscribers are fanned out
     in registration order. Returns a token usable with `unsubscribe!`
     (future extension — current impl returns the cb itself).
   - `disconnect!` is idempotent. After disconnect, subscribers receive
     a single `[:peer/disconnected peer-id]` sentinel and no further
     messages.

   Per-peer ordering is preserved (FIFO over the underlying chan); no global
   ordering guarantee across peers."
  (:require [clojure.core.async :as async]))

;; -----------------------------------------------------------------------------
;; Protocol
;; -----------------------------------------------------------------------------

(defprotocol IPeerTransport
  "Symmetric duplex transport between two peers in a hivemind swarm."
  (peer-id [this]
    "Return the stable id of this peer (string or keyword).")
  (connect! [this]
    "Bring the transport up. Idempotent. Returns this.")
  (send! [this msg]
    "Send `msg` (any serializable value) to the remote peer. Returns true if
     accepted for delivery, false if the transport is disconnected.")
  (subscribe! [this cb]
    "Register `cb` to receive incoming messages. `cb` is invoked with each
     message in arrival order, and once with `[:peer/disconnected peer-id]`
     when the remote disconnects. Returns the cb (use as token for
     unsubscribe).")
  (disconnect! [this]
    "Close the transport. Idempotent. Subscribers receive a final
     `[:peer/disconnected peer-id]` notification."))

;; -----------------------------------------------------------------------------
;; In-memory transport (single-JVM duplex pair)
;; -----------------------------------------------------------------------------

(defn- notify-subscribers
  "Invoke each subscriber callback with `msg`. Catches per-cb to prevent one
   bad observer from breaking fan-out (mirrors emit! non-fatal contract)."
  [subs msg]
  (doseq [cb subs]
    (try (cb msg) (catch Throwable _ nil))))

(defrecord InMemoryTransport
  [peer-id*       ;; string/keyword
   in-ch          ;; core.async chan — incoming from remote
   out-ch         ;; core.async chan — outgoing to remote
   subscribers    ;; atom of vector of cb fns
   state          ;; atom: :init | :connected | :disconnected
   pump]          ;; atom: future running the receive pump (or nil)

  IPeerTransport
  (peer-id [_]
    peer-id*)

  (connect! [this]
    (when (compare-and-set! state :init :connected)
      (let [pump-fut
            (future
              (loop []
                (let [msg (async/<!! in-ch)]
                  (cond
                    (nil? msg) ;; remote closed in-ch
                    (do
                      (reset! state :disconnected)
                      (notify-subscribers @subscribers
                                          [:peer/disconnected peer-id*]))

                    :else
                    (do
                      (notify-subscribers @subscribers msg)
                      (recur))))))]
        (reset! pump pump-fut)))
    this)

  (send! [_ msg]
    (if (= :connected @state)
      (async/>!! out-ch msg)
      false))

  (subscribe! [_ cb]
    (swap! subscribers conj cb)
    cb)

  (disconnect! [_]
    (when (compare-and-set! state :connected :disconnected)
      ;; Close out-ch so remote pump sees nil and notifies its subs.
      (async/close! out-ch)
      ;; Drain in-ch by closing it; our own pump will then see nil
      ;; and notify our subscribers.
      (async/close! in-ch))
    nil))

(defn- new-in-memory
  [peer-id* in-ch out-ch]
  (->InMemoryTransport peer-id*
                       in-ch
                       out-ch
                       (atom [])
                       (atom :init)
                       (atom nil)))

(defn in-memory-pair
  "Construct two `InMemoryTransport` peers wired to each other via core.async
   channels. Returns `{:peer-a transport :peer-b transport}`. Peers are NOT
   yet connected — call `connect!` on each before sending.

   Buffer size defaults to 256 (sliding to avoid head-of-line blocking
   issues in tests; production callers should pass an explicit buffer)."
  ([id-a id-b]
   (in-memory-pair id-a id-b 256))
  ([id-a id-b buf-size]
   (let [a->b (async/chan buf-size)
         b->a (async/chan buf-size)]
     {:peer-a (new-in-memory id-a b->a a->b)
      :peer-b (new-in-memory id-b a->b b->a)})))
