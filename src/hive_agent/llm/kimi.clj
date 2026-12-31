;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.llm.kimi
  "Kimi Code OAuth over the shared OpenAI-compatible HTTP boundary.

   A request presents the Kimi Code CLI's client identity (User-Agent plus the
   X-Msh-* headers): the API answers 401 to a valid OAuth token sent without
   it. The headers are shaped by the pure `hive-agent.llm.kimi.identity` from
   the facts an injected host-facts function reads."
  (:require [clojure.string :as str]
            [hive-agent.auth.kimi :as auth]
            [hive-agent.llm.kimi.host :as host]
            [hive-agent.llm.kimi.identity :as identity]
            [hive-agent.llm.openrouter :as compat]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.provider.vendors :as vendors]))

(def model-prefixes
  "Routing prefixes a Kimi model id may arrive wearing; none is part of the id.
   The vendor table's :moonshot `model-prefixes`."
  (vendors/model-prefixes vendors/seed-table :moonshot))

(defn model-id
  "The model id the Kimi API takes for MODEL: every leading `model-prefixes`
   entry stripped, \"kimi-for-coding\" when MODEL is nil. Idempotent."
  [model]
  (vendors/strip-prefixes model-prefixes (str (or model "kimi-for-coding"))))

(defn request-params
  "PARAMS addressed to Kimi with ACCESS {:token :base-url}, carrying
   CLIENT-HEADERS over any :extra-headers the caller set. Pure."
  [params access client-headers]
  (-> params
      (assoc :provider :kimi :model (model-id (:model params))
             :api-key (:token access)
             :kimi/api-url (str (:base-url access) "/chat/completions"))
      (update :extra-headers merge client-headers)))

(defn- with-refresh-retry
  "SEND the request, re-reading the credential once on a 401."
  [{:keys [host-facts location access]} params send]
  (let [loc (location)
        headers (identity/client-headers (host-facts loc))
        call (fn [force?]
               (send (request-params params (access loc force?) headers)))]
    (try (call false)
         (catch clojure.lang.ExceptionInfo e
           (if (= 401 (:status (ex-data e)))
             (call true)
             (throw e))))))

;; host-facts : (fn [location] facts-map)          — hive-agent.llm.kimi.host/host-facts
;; location   : (fn [] location-map)               — auth/location
;; access     : (fn [location force?] {:token :base-url}) — auth/access!
;; complete / stream : (fn [params] ...)            — the compat transport
(defrecord KimiProvider [host-facts location access complete stream]
  proto/ILLMProvider
  (chat-completion [this params]
    (with-refresh-retry this params complete))
  (chat-completion-stream [this params]
    (with-refresh-retry this params stream)))

(defn make-provider
  "The Kimi provider over the real host, credential store and transport.
   OVERRIDES replaces any port by key (see KimiProvider). The defaults are
   vars, so they resolve at call time."
  ([] (make-provider {}))
  ([overrides]
   (map->KimiProvider
     (merge {:host-facts #'host/host-facts
             :location #'auth/location
             :access #'auth/access!
             :complete #'compat/chat-completion
             :stream #'compat/chat-completion-stream}
            overrides))))
