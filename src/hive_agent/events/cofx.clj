(ns hive-agent.events.cofx
  "Coeffect handlers for hive-agent.

   Coeffects pull ambient runtime state into pure event handlers without
   forcing handlers to deref atoms or reach into adapter records directly.
   This keeps CPPB Boundary discipline: side-effecting reads happen exactly
   once, at the cofx injection seam, then flow through coeffects.

   Registered coeffects (use with `(inject-cofx :cofx-id arg)` interceptor):
   - :hive-agent/cost-snapshot     — one-shot snapshot of a cost-atom
   - :hive-agent/transcript-path   — one-shot snapshot of a sidechain's
                                     transcript path

   Both accept the live resource as the second arg, dereference once, and
   yield nil when the input is nil so handlers can branch on `(:cost-snapshot
   coeffects)` truthiness.

   Loading this ns auto-registers all cofx handlers via top-level reg-cofx
   calls (idempotent: re-registration replaces prior handler, see
   hive.events.cofx)."
  (:require [hive.events :as ev]
            [hive-contracts.agent.ports :as agentic-proto]))

(ev/reg-cofx
 :hive-agent/cost-snapshot
 (fn [coeffects cost-atom]
   (assoc coeffects :cost-snapshot (when cost-atom @cost-atom))))

(ev/reg-cofx
 :hive-agent/transcript-path
 (fn [coeffects sidechain]
   (assoc coeffects :transcript-path
          (when sidechain (agentic-proto/transcript-path sidechain)))))
