;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.finish
  "The canonical `finish_reason` vocabulary a provider reply may carry, and its
   projection onto the ACP v1 StopReason table of `propolis.core.lifecycle`."
  (:require [malli.core :as m]
            [propolis.core.lifecycle :as lifecycle]))

(def stop-reasons
  "Canonical `finish_reason` -> the ACP StopReason that ends the turn, for the
   reasons that end one."
  {"stop"           "end_turn"
   "length"         "max_tokens"
   "content_filter" "refusal"})

(def FinishReason
  "A canonical `finish_reason`: one that ends the turn, or `tool_calls`, which
   hands the turn to the tool loop."
  (into [:enum "tool_calls"] (keys stop-reasons)))

(defn stop-reason
  "The ACP StopReason for canonical FINISH-REASON, or nil when it ends no turn
   (`tool_calls`, nil, or a value outside `FinishReason`). Pure."
  [finish-reason]
  (get stop-reasons finish-reason))

(m/=> stop-reason [:=> [:cat :any] [:maybe lifecycle/StopReason]])
