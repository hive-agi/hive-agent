;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.schema
  "Malli value schemas the hive-agent.auth contracts share.

   Values only: no protocol, no auth namespace is required here, so every
   auth namespace (including the port owners) may depend on this one.
   Port predicates (listener, browser, exchanger, store, source) live
   beside the protocol they describe.

   Every schema generates (mg/generate), predicate schemas through a
   :gen/* property, so hive-schemas.test can derive cases from them.")

(def Fn
  "Any callable: fns, keywords, sets and maps are all ifn?."
  [:fn {:gen/return identity} ifn?])

(def Err
  "A hive-dsl.result err: {:error kw ...extra-data}."
  [:map [:error :keyword]])

(def AnyResult
  "Some hive-dsl.result, ok or err."
  [:or [:map [:ok :any]] Err])

(def B64Url
  "RFC 4648 §5 base64url text without padding (possibly empty)."
  [:re {:gen/schema [:vector [:enum \a \Z \0 \9 \- \_]]
        :gen/fmap   #(apply str %)}
   #"^[A-Za-z0-9_-]*$"])

(def B64Url43
  "43 base64url characters: 32 bytes (a PKCE verifier, state or S256
   challenge) without padding."
  [:re {:gen/schema [:vector {:min 43 :max 43} [:enum \a \Z \0 \9 \- \_]]
        :gen/fmap   #(apply str %)}
   #"^[A-Za-z0-9_-]{43}$"])

(def Hex64
  "Lower-case hex SHA-256 digest."
  [:re {:gen/schema [:vector {:min 64 :max 64} [:enum \0 \7 \a \f]]
        :gen/fmap   #(apply str %)}
   #"^[0-9a-f]{64}$"])

(def File
  "A java.io.File."
  [:fn {:gen/return (java.io.File. "auth.json")} #(instance? java.io.File %)])

(def FileLike
  "What clojure.java.io/file accepts in these namespaces: a path or a File."
  [:or :string File])

(def Credentials
  "The :claudeAiOauth credential map, as credential-store's ::credentials
   spec validates it: :accessToken required, every other field optional and
   nilable. Maps are open; the file may carry more keys."
  [:map
   [:accessToken :string]
   [:refreshToken {:optional true} [:maybe :string]]
   [:expiresAt {:optional true} [:maybe :int]]
   [:scopes {:optional true} [:maybe [:sequential :string]]]
   [:subscriptionType {:optional true} [:maybe :string]]
   [:rateLimitTier {:optional true} [:maybe :string]]
   [:hasExtraUsageEnabled {:optional true} [:maybe :boolean]]
   [:organizationUuid {:optional true} [:maybe :string]]
   [:accountUuid {:optional true} [:maybe :string]]
   [:emailAddress {:optional true} [:maybe :string]]])

(def StoredCredentials
  "Credentials as READ back from a file another tool may have written: no
   key is guaranteed. Reads never validate (only save! does)."
  [:map-of :keyword :any])

(def McpContent
  "One MCP tool-result content item: text, flagged :isError on failure."
  [:map
   [:type [:= "text"]]
   [:text :string]
   [:isError {:optional true} [:= true]]])
