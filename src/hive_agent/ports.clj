(ns hive-agent.ports
  "Bundle ns — re-exports every agent capability protocol so personas can:

     (:require [hive-agent.ports :as p])
     (satisfies? p/Executor impl)

   Every port lives in its own ns (hive-agent.ports.<name>) to keep the
   Interface Segregation Principle honest: depending on this bundle is
   ergonomic for composition, but implementations SHOULD :require the
   specific port ns(es) they satisfy — the bundle is not load-bearing.

   No protocol is defined here; this ns only re-exports vars from the
   port nses and exposes a :required-ports registry keyword for T5."
  (:require [hive-agent.ports.executor :as executor]
            [hive-agent.ports.spawner  :as spawner]
            [hive-agent.ports.reporter :as reporter]
            [hive-agent.ports.merger   :as merger]
            [hive-agent.ports.broker   :as broker]
            [hive-agent.ports.claimer  :as claimer]
            [hive-agent.ports.judge    :as judge]))

;; =============================================================================
;; Re-exports — protocol vars
;; =============================================================================

(def Executor executor/Executor)
(def Spawner  spawner/Spawner)
(def Reporter reporter/Reporter)
(def Merger   merger/Merger)
(def Broker   broker/Broker)
(def Claimer  claimer/Claimer)
(def Judge    judge/Judge)

;; =============================================================================
;; Port keys — stable keyword names used in persona :required-ports sets
;; =============================================================================

(def port-key->protocol
  "Registry mapping the keyword a persona uses in :persona/required-ports
   to the protocol var that the provided impl must `satisfies?`.

   T5 will walk this map during persona spawn to validate that every
   declared required port has a concrete impl."
  {:executor executor/Executor
   :spawner  spawner/Spawner
   :reporter reporter/Reporter
   :merger   merger/Merger
   :broker   broker/Broker
   :claimer  claimer/Claimer
   :judge    judge/Judge})

(def port-keys
  "Stable set of all port keys. Persona manifests MUST draw from this set."
  (into #{} (keys port-key->protocol)))
