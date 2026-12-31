(ns hive-agent.ports.broker
  "Broker port — pub/sub topic messaging between personas.

   Thin wrapper around a pub/sub substrate (kabel, core.async, etc.).
   Only personas that communicate asynchronously across the swarm need
   this port.

   TODO(T1): kabel-backed implementation will `extend-type` against this
   protocol once the dispatch substrate is in place."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def Topic
  "Topic identifier — keyword (preferred) or string."
  [:or keyword? string?])

(def Msg
  "Opaque message payload. Implementations may serialize per transport."
  any?)

(def SubId
  "Subscription handle returned from subscribe; passed to unsubscribe."
  any?)

(def Handler
  "Message handler — called by the broker with (handler msg)."
  fn?)

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol Broker
  "Publish/subscribe messaging port.

   Delivery semantics (at-least-once, at-most-once, ordering) are
   implementation-defined; personas that care must pin a specific impl
   in their required-ports manifest."

  (publish [this topic msg]
    "Send a message to all subscribers of topic.

     Preconditions:
       - topic satisfies Topic schema
       - msg is serializable by the chosen transport

     Returns Result<ack>.")

  (subscribe [this topic handler]
    "Register a handler to be invoked for each msg published to topic.

     Preconditions:
       - topic satisfies Topic schema
       - handler is a 1-arg fn; exceptions inside are impl-defined

     Returns Result<sub-id>. sub-id is opaque; only (unsubscribe) reads it.")

  (unsubscribe [this sub-id]
    "Remove a subscription previously registered via (subscribe).

     Returns Result<nil>. Unknown sub-id is not an error — idempotent."))
