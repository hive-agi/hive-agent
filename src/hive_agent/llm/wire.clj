;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.wire
  "Railway boundary over the Anthropic body codec.

   `hive-agent.llm.codec.anthropic-body/build-request-body` is the pure
   builder and signals its two refusals by throwing. This namespace is the
   stratum above it: it turns those refusals into typed hive-dsl Results, and
   adds the check the throwing path cannot perform on itself — validating the
   built body against `schema/AnthropicBody` before it reaches a socket.

   Layering: wire -> codec -> format -> message -> schema. Nothing below here
   knows about Result, so the pure codec stays usable (and testable) on its own.

   Error categories, registered into the hive-dsl taxonomy at load:
     :llm.wire/unroutable-role   a message declared a role the API cannot carry
     :llm.wire/empty-messages    every message was dropped for empty content
     :llm.wire/schema-violation  the built body does not conform to AnthropicBody
     :llm.wire/build-failed      any other throw out of the builder"
  (:require [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.schema :as schema]
            [hive-dsl.result :as r]
            [hive-dsl.result.taxonomy :as tax]
            [malli.core :as m]
            [malli.error :as me]))

(def error-categories
  "Result categories this boundary can produce."
  #{:llm.wire/unroutable-role
    :llm.wire/empty-messages
    :llm.wire/schema-violation
    :llm.wire/build-failed})

(tax/register! error-categories)

(def ^:private reason->category
  "The builder's ex-info reasons, mapped onto Result categories. A reason with
   no entry falls back to :llm.wire/build-failed."
  {:messages/unroutable-role        :llm.wire/unroutable-role
   :messages/empty-after-conversion :llm.wire/empty-messages})

(defn- throwable->err
  "Project a throw out of the builder into a typed err Result."
  [^Throwable t]
  (let [data (ex-data t)]
    (r/err (get reason->category (:reason data) :llm.wire/build-failed)
           (assoc (dissoc data :reason)
                  :message (ex-message t)
                  :reason  (:reason data)))))

(defn validate-body
  "ok body | err :llm.wire/schema-violation with a humanized explanation.
   Pure — the gate a caller can run on a body it built some other way."
  [body]
  (if (m/validate schema/AnthropicBody body)
    (r/ok body)
    (r/err :llm.wire/schema-violation
           {:explanation (me/humanize (m/explain schema/AnthropicBody body))})))

(defn build-request
  "Build an Anthropic Messages API body from OpenRouter-format `params`,
   as a Result.

   ok  — a body conforming to `schema/AnthropicBody`
   err — :llm.wire/unroutable-role | :llm.wire/empty-messages |
         :llm.wire/schema-violation | :llm.wire/build-failed

   Total: every input either yields a conforming body or a typed error. It
   never throws."
  [params]
  (let [built (try
                (r/ok (codec/build-request-body params))
                (catch Throwable t (throwable->err t)))]
    (if (r/err? built)
      built
      (validate-body (:ok built)))))

;; =============================================================================
;; Contracts — inert data until a scoped malli.instrument enables them
;; =============================================================================

(m/=> validate-body [:=> [:cat :any] :map])
(m/=> build-request [:=> [:cat :map] :map])
