;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.pkce
  "PKCE (RFC 7636) primitives + authorize-URL builder.

   A facade over hive-providers.oauth.pkce, the portable implementation
   this namespace was extracted into. hive-agent keeps this surface (the
   login FSM, its cofx and the tests name it) and supplies the one host
   input the pure layer does not own: random bytes, from SecureRandom via
   hive-providers.host.jvm.

   Stratified Design: still the bottom of the auth stack. It depends on the
   hive-providers pure layer only, never on another hive-agent auth ns."
  (:require [hive-providers.codec.base64 :as b64]
            [hive-providers.host.jvm :as host]
            [hive-providers.oauth.pkce :as hp]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]))

;; =============================================================================
;; Random + base64url
;; =============================================================================

(defn- random-bytes
  "N fresh bytes (0..255) from SecureRandom: the host input to the pure PKCE
   layer."
  [n]
  (host/random-bytes n))

(defn base64url
  "Encode `bytes` (a byte array or a seq of byte values) as RFC 4648 §5
   base64url WITHOUT trailing '=' padding."
  ^String [bs]
  (b64/encode-url (mapv #(bit-and (long %) 0xFF) bs)))

(m/=> base64url [:=> [:cat [:or bytes? [:sequential :int]]] as/B64Url])

;; =============================================================================
;; SHA-256
;; =============================================================================

;; =============================================================================
;; PKCE primitives
;; =============================================================================

(defn generate-verifier
  "Generate a fresh PKCE code-verifier per RFC 7636 §4.1: 43 base64url
   characters from 32 random bytes."
  ^String []
  (hp/verifier (random-bytes 32)))

(m/=> generate-verifier [:=> [:cat] as/B64Url43])

(defn challenge-s256
  "Compute the S256 code-challenge for `verifier` per RFC 7636 §4.2:
   base64url-no-pad(sha256(verifier))."
  ^String [^String verifier]
  (hp/challenge verifier))

(m/=> challenge-s256 [:=> [:cat :string] as/B64Url43])

(defn generate-state
  "Generate a fresh CSRF `state` parameter: 32 random bytes, base64url.
   Distinct from the verifier so a leaked verifier does not reveal state."
  ^String []
  (b64/encode-url (random-bytes 32)))

(m/=> generate-state [:=> [:cat] as/B64Url43])

;; =============================================================================
;; Authorize-URL builder
;; =============================================================================

(defn loopback-redirect-uri
  "The loopback redirect URI of the local callback listener, path
   `/callback` (the convention every reference client uses)."
  ^String [^long port]
  (hp/loopback-redirect-uri port "/callback"))

(m/=> loopback-redirect-uri [:=> [:cat :int] :string])

(defn build-authorize-url
  "Construct the authorize URL for the OAuth flow.

   Required keys: :authorize-url :client-id :redirect-uri :scopes :state
   :code-challenge. Optional :extra-params, a map of further query params,
   appended after the standard ones, which they cannot override."
  ^String [{:keys [authorize-url client-id redirect-uri scopes state
                   code-challenge extra-params]}]
  (hp/authorize-url {:authorize-url authorize-url :client-id client-id}
                    {:redirect-uri redirect-uri
                     :scopes       scopes
                     :state        state
                     :challenge    code-challenge
                     :extra        (map (fn [[k v]] [(name k) (str v)]) extra-params)}))

(m/=> build-authorize-url
  [:=> [:cat [:map
              [:authorize-url :string]
              [:client-id :string]
              [:redirect-uri :string]
              [:scopes [:maybe [:sequential :string]]]
              [:state [:maybe :string]]
              [:code-challenge :string]
              [:extra-params {:optional true} [:maybe [:map-of [:or :keyword :string] :any]]]]]
   :string])

;; =============================================================================
;; Bundle helpers — convenience for the FSM cofx
;; =============================================================================

(defn fresh-pkce-bundle
  "A fresh {:verifier :challenge :state} in one call, the `:auth/pkce` cofx
   the FSM's pure handlers ask for."
  []
  (hp/bundle (random-bytes 32) (random-bytes 32)))

(m/=> fresh-pkce-bundle
  [:=> [:cat] [:map [:verifier as/B64Url43] [:challenge as/B64Url43] [:state as/B64Url43]]])
