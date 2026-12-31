;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.rate-limit-wait
  "The one place a model call sleeps because its provider said 'too many
   requests', whichever layer retries it (the HTTP lifecycle in
   hive-agent.llm.request-fsm, the recovery railway in
   hive-agent.llm.resilience). A run binds `*around*` to know how long that
   was.")

(def ^:dynamic *around*
  "(fn [sleep!]) that must call the 0-arity `sleep!` exactly once. Bound by the
   loop around each model call; the default only sleeps."
  (fn [sleep!] (sleep!)))

(defn sleep!
  "Run the 0-arity `sleep-thunk`, through `*around*` when `rate-limited?`."
  [rate-limited? sleep-thunk]
  (if rate-limited? (*around* sleep-thunk) (sleep-thunk)))
