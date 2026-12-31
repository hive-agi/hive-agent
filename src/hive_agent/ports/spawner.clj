(ns hive-agent.ports.spawner
  "Spawner port — fork a child persona from a parent template.

   Used by personas that split work across sub-personas (scout spawning
   critics, reviewer spawning checkers, etc.). Personas that never fork
   do not compose this port.

   TODO(T5): spawn-time port-verification runs against the returned
   child persona to guarantee it satisfies its declared required-ports."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def Persona
  "A persona record — at minimum carries :persona/id and :persona/ports."
  [:map
   [:persona/id keyword?]
   [:persona/ports [:set keyword?]]])

(def TemplateOverrides
  "Map of overrides applied to the parent template when deriving child."
  [:map])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol Spawner
  "Fork-child capability.

   Implementations decide how/where children run (local, remote, pool).
   The contract is purely declarative: parent + overrides -> child persona."

  (fork-child [this parent-persona template-overrides]
    "Derive a child persona from the parent plus overrides.

     Preconditions:
       - parent-persona satisfies Persona schema
       - template-overrides is a map (possibly empty)

     Returns Result<child-persona>:
       ok  -> a new Persona map, distinct :persona/id from parent
       err -> :spawn/denied, :spawn/budget-exhausted, etc."))
