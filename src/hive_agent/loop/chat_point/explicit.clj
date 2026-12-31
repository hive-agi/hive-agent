;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.chat-point.explicit
  "Chat-point recording for a spawn with an explicit :llm-fn.

   A provider-built llm-fn (bb-provider/provider->llm-fn) owns its history
   and hands it to the chat-point recorder through :on-history. An explicit
   llm-fn is opaque: it owns no history this side can read. What it can
   leave is the request it sent, as ::bb-provider/request metadata on the
   response, and the results of the tool calls it ran
   (repeat-break/with-tool-results). From those the history after the call
   is rebuilt: the request's messages, the assistant turn, the tool results.

   A response without the request metadata records nothing. Resume is not
   supported for an explicit llm-fn: a seed history cannot be injected into
   an opaque fn, so its runs are recorded but cannot be continued."
  (:require [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.repeat-break :as rb]))

(defn exchange-history
  "The history after the call that answered RESPONSE, or nil when RESPONSE
   carries no ::bb-provider/request metadata. Pure."
  [response]
  (or (::bb-provider/recorded-history (meta response))
      (when-let [request (and (map? response) (::bb-provider/request (meta response)))]
        (-> (vec (:messages request))
            (bb-provider/extend-history response)
            (into (rb/tool-results response))))))

(defn record-explicit
  "LLM-FN, recording each call's history through RECORDER
   (`(fn [history turn])`, the chat-point recorder) when the response carries
   its request metadata. The response is returned unchanged. A nil RECORDER
   returns LLM-FN itself."
  [llm-fn recorder]
  (if-not recorder
    llm-fn
    (fn recorded-llm [ctx state]
      (let [response (llm-fn ctx state)]
        (when-let [history (exchange-history response)]
          (recorder history (or (::bb-provider/recorded-turn (meta response))
                                (:turn (::bb-provider/request (meta response))))))
        response))))
