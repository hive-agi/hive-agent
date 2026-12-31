;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.tools.call-trace
  "The trace context of one tool call, handed to what the call reaches, so a
   span made there (an eval in a project nREPL, a nested spawn) is a child of
   the call's execute_tool span.

   Two carriers: the `traceparent` argument, for an addon command that declares
   one, and the host's request context, whose :trace hive-mcp reads for child
   lings and NATS messages. A call that carries no W3C ids (no tracer runs)
   hands on nothing."
  (:require [hive-agent.loop.observe :as observe]
            [hive-agent.tools.catalog :as catalog]
            [hive-ttracking.trace.context :as w3c]
            [malli.core :as m]))

(defn with-call
  "CTX for the call whose start facts are CALL
   (hive-agent.tools.observation/start-call): it knows the call's span. PURE."
  [ctx call]
  (assoc ctx ::span (observe/trace-ids call)))

(defn arguments
  "ARGS of a delegated TOOL-NAME call, naming the call's span as :traceparent
   when the command declares that param. A traceparent the model wrote is
   replaced: it cannot know the span."
  [ctx tool-name args]
  (let [span (::span ctx)]
    (cond-> args
      (and span (catalog/command-accepts? tool-name (:command args) "traceparent"))
      (assoc :traceparent (w3c/traceparent span)))))

(defn request-context
  "What the host's request context gains for the call: {:trace <W3C context
   naming the call's span as parent>}, or nil without a span. PURE."
  [ctx]
  (when-let [{:keys [trace-id span-id]} (::span ctx)]
    {:trace {:version "00" :trace-id trace-id :parent-id span-id :flags "01"}}))

(m/=> with-call [:=> [:cat [:maybe :map] [:maybe :map]] :map])
(m/=> arguments [:=> [:cat [:maybe :map] :string [:maybe :map]] [:maybe :map]])
(m/=> request-context [:=> [:cat [:maybe :map]] [:maybe [:map [:trace :map]]]])
