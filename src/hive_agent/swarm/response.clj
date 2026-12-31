;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.response
  "MCP response envelopes for the swarm tool handlers.

   The host builds its envelopes in hive-mcp.tools.core, which the swarm may
   not require. These are the two the moved handlers use, reduced to their
   host-free core:

   - mcp-error omits the host's operator recovery hint (hive-mcp enriches a
     protocol-class-poisoning message through tools.diagnostics).
   - mcp-json omits piggyback instruction attachment, which the host only
     performs when given an :agent-id; no swarm handler passes one."
  (:require [clojure.data.json :as json]))

(defn mcp-error
  "An error MCP response carrying MESSAGE."
  [message]
  {:type "text" :text message :isError true})

(defn mcp-json
  "A successful MCP response carrying DATA as JSON."
  [data]
  {:type "text" :text (json/write-str data)})
