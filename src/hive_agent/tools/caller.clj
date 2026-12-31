;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.tools.caller
  "Who is calling a hive tool handler from inside this JVM.

   The tool bridge (hive-agent.tools.bridge) binds `*ling-id*` to the ling's
   agent id around every call it delegates to a hive-mcp handler, so a
   handler can tell a ling's call from a coordinator's. The binding is
   needed because a ling's loop may run in a future started inside the
   coordinator's spawn request, and Clojure conveys that request's bindings
   (hive-mcp.context.request/*request-ctx*, whose :caller-id is then the
   COORDINATOR's) to the ling. The request context alone cannot tell them
   apart; this var can. Requiring this namespace has no side effects.")

(def ^:dynamic *ling-id*
  "The agent id of the ling whose delegated tool call is running, or nil."
  nil)

(defn ling-call?
  "True while a ling's delegated tool call is running on this thread."
  []
  (some? *ling-id*))
