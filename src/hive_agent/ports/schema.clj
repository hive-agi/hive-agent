(ns hive-agent.ports.schema
  "Malli schemas for persona ↔ port manifests.

   Keeps validation data-driven so T5 (persona spawn) can reuse these
   without redefining the shape. No protocol defs live here — this is
   purely a vocabulary for 'which ports does this persona need'."
  (:require [malli.core :as m]
            [hive-agent.ports :as ports]))

;; =============================================================================
;; Primitives
;; =============================================================================

(def PortKey
  "One of the canonical port keys registered in hive-agent.ports/port-keys."
  (into [:enum] (sort ports/port-keys)))

(def RequiredPorts
  "Set of port keys a persona declares it needs."
  [:set PortKey])

;; =============================================================================
;; Persona manifest
;; =============================================================================

(def PersonaPortsSchema
  "Top-level schema: map of persona-id -> required port set.

   Used by the swarm registry to answer 'what does persona X need?'.
   T5 validates that every spawned persona's impl bag satisfies this set."
  [:map-of :keyword RequiredPorts])

(defn validate-persona-ports
  "Validate a persona-ports map against PersonaPortsSchema.
   Returns nil on success, or an explanation map on failure."
  [persona-ports]
  (m/explain PersonaPortsSchema persona-ports))
