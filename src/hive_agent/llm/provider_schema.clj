;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.provider-schema
  "Value objects for the PROVIDER seam: which provider a request resolves to,
   where it is sent, and what comes back.

   `hive-agent.llm.schema` types the message vocabulary the providers share.
   This namespace types the vocabulary they do NOT share — the registry entry,
   the resolution result, the parsed response — so openrouter, vertex and
   bedrock can be held to one contract instead of three conventions.

   PERMISSIVE INBOUND / TIGHT OUTBOUND, the convention this repo already runs
   on: what a provider HANDS BACK is modelled open (a vendor adds fields
   whenever it likes), what this code CONSTRUCTS is modelled closed.

   Registered under `:hive-agent.llm.provider/*` in the hive-spi composite
   registry so the codec, the tests and any projection name one schema."
  (:require [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; The registry entry — how a provider is described
;; =============================================================================

(def UrlTemplate
  "Interpolation spec for providers whose URL carries request-specific segments
   (Azure deployments). :vars names the request keys spliced into {placeholders}."
  [:map
   [:path-extra {:optional true} :string]
   [:vars {:optional true} [:set :keyword]]])

(def RegistryEntry
  "One provider's description. OPEN: entries carry provider-specific keys
   (:response-extras-fn, :headers-fn, …) that no shared schema should enumerate."
  [:map
   [:api-url {:optional true} :string]
   [:api-key-env {:optional true} [:maybe :string]]
   [:default-model {:optional true} :string]
   [:url-template {:optional true} UrlTemplate]])

(def ProviderKey
  "The keyword a provider is registered under."
  :keyword)

;; =============================================================================
;; Resolution — model string in, provider + clean model out
;; =============================================================================

(def ModelPrefix
  "What a `<provider>:<model>` string decomposes into. :provider is nil when the
   prefix names no registered provider — the whole string is then the model,
   because a colon is legal inside a model name."
  [:map
   [:provider [:maybe ProviderKey]]
   [:model [:maybe :string]]])

(def ResolvedProvider
  "The effective provider for a request, with its entry and cleaned model."
  [:map
   [:provider ProviderKey]
   [:registry RegistryEntry]
   [:model [:maybe :string]]])

(def RequestParams
  "What a caller hands the provider layer. OPEN — every provider reads its own
   extra keys off this map."
  [:map
   [:provider {:optional true} [:maybe [:or :keyword :string]]]
   [:model {:optional true} [:maybe :string]]])

;; =============================================================================
;; Response — what comes back
;; =============================================================================

(def ParsedResponse
  "A non-streaming completion, normalized. OPEN: providers decorate it.
   nil is a legitimate value at the call site (a body with no choices), so the
   contract is [:maybe ParsedResponse], never ParsedResponse."
  [:map
   [:content {:optional true} [:maybe :string]]
   [:tool-calls {:optional true} [:maybe [:sequential :any]]]
   [:usage {:optional true} [:maybe :map]]
   [:model {:optional true} [:maybe :string]]])

(def ResponseExtras
  "Provider-specific fields lifted out of a raw body (Perplexity citations and
   friends). Always a map, empty when the body carried none."
  [:map])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  "Qualified-keyword names for the schemas of the provider seam."
  {:hive-agent.llm.provider/url-template     UrlTemplate
   :hive-agent.llm.provider/registry-entry   RegistryEntry
   :hive-agent.llm.provider/provider-key     ProviderKey
   :hive-agent.llm.provider/model-prefix     ModelPrefix
   :hive-agent.llm.provider/resolved         ResolvedProvider
   :hive-agent.llm.provider/request-params   RequestParams
   :hive-agent.llm.provider/parsed-response  ParsedResponse
   :hive-agent.llm.provider/response-extras  ResponseExtras})

(reg/register-all! registered)
