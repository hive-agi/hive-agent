;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.door-routes
  "Boundary: the process-level store of the single-ling door's routes.

   One store per process, so every door built over it (the mount's, a
   rewire's, a remount's) dispatches a ling on the route its spawn took,
   whichever door spawned it.")

(defonce ^{:doc "Atom {ling-id routed-ctx}: the routed ctx each live ling's spawn took.
   An entry is written on spawn and dispatch and removed on kill. defonce'd,
   so it survives an addon remount and a reload of this namespace."}
  store
  (atom {}))
