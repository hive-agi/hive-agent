;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.session-registries
  "Process-wide session registries, one per backend id, so a backend rebuilt
   by a hive.agent remount still reaches every loop its predecessor started.
   Reuse keeps the bounded store and takes the caller's teardown fns."
  (:require [hive-agent.loop.session-registry :as sreg]))

(defonce ^:private registries (atom {}))

(def ^:private teardown-keys [:terminal?-fn :abort-fn :release-fn])

(defn shared-session-registry
  "The registry for BACKEND-ID: the one already held, with the teardown fns
   of OPTS, else a new `sreg/make-session-registry` built from OPTS."
  [backend-id opts]
  (locking registries
    (let [fns  (select-keys opts teardown-keys)
          held (get @registries backend-id)
          reg  (if held (merge held fns) (sreg/make-session-registry opts))]
      (swap! registries assoc backend-id reg)
      reg)))

(defn forget!
  "Drop the shared registry of BACKEND-ID; the next call builds a new one."
  [backend-id]
  (swap! registries dissoc backend-id)
  nil)
