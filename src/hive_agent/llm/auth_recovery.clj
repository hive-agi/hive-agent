;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.auth-recovery
  "Pure calculations of the auth-recovery rail (hive-agent.llm.resilience).

   Measured 2026-10-08: after an account switch the credentials file held a
   new account's token while the process still served the old one, and every
   ling died on 429 seven_day although a fresh token was one re-read away.

   The rail, before the existing rails give up on an OAuth provider's 4xx:
     1. `action`     status + body -> :reload or :none
     2. the effect   invalidate the in-memory token, reload it from its
                     source (refresh when expired) — the ICredentialSource
                     port in hive-agent.auth.credential-source
     3. `decide`     fingerprint before vs after -> :retry or :fall-through

   A fingerprint names a credential without carrying it: a short SHA-256
   prefix of the access token, its expiry and its account id. Nothing here
   ever sees, logs or returns a token value.

   CPPB: calculations only. No IO, no clock, no atoms."
  (:require [hive-agent.auth.credential-store :as cs]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def auth-or-quota-patterns
  "Words in a 4xx body that name an auth or quota cause. Deliberately not a
   bare \"token\": a 400 about max_tokens or a prompt too long is a request
   defect, not a credential one."
  [#"(?i)authenticat" #"(?i)unauthori[sz]ed" #"(?i)forbidden"
   #"(?i)access.?token" #"(?i)oauth" #"(?i)credential" #"(?i)invalid.?(api.?)?key"
   #"(?i)token (has )?(been )?(revoked|expired)" #"(?i)\bexpired\b"
   #"(?i)permission" #"(?i)quota" #"(?i)usage.?limit" #"(?i)rate.?limit"
   #"(?i)seven_day" #"(?i)five_hour" #"(?i)subscription"])

(def auth-provider-error-types
  "Provider `error.type` values that name an auth or quota cause."
  #{"authentication_error" "permission_error" "rate_limit_error"})

(def token-hash-chars
  "How much of the token's SHA-256 a fingerprint keeps: enough to tell two
   tokens apart in a log, nowhere near enough to recover one."
  12)

;; =============================================================================
;; Pure: classify a failure into an action
;; =============================================================================

(defn- texts [err]
  (filter string? [(:body err) (:message err) (get-in err [:evidence :message])
                   (some-> (:claim err) name)]))

(defn- names-auth-or-quota? [err]
  (boolean (some (fn [t] (some #(re-find % t) auth-or-quota-patterns)) (texts err))))

(defn action
  "The auth-recovery action for a failed call's Err detail. Pure and total.

     :reload  401 and 403 always; 429 with or without a quota claim; any
              other 4xx whose provider error.type or body names an auth or
              quota cause.
     :none    everything else: 5xx, connection faults, no status, and a 4xx
              that names no such cause (a bad request never reloads)."
  [err]
  (let [err    (if (map? err) err {})
        status (or (:status err) (get-in err [:evidence :status]))
        ptype  (or (:provider-error-type err) (get-in err [:evidence :provider-error-type]))]
    (cond
      (not (integer? status))            :none
      (not (<= 400 status 499))          :none
      (#{401 403 429} status)            :reload
      (auth-provider-error-types ptype)  :reload
      (names-auth-or-quota? err)         :reload
      :else                              :none)))

;; =============================================================================
;; Pure: fingerprints
;; =============================================================================

(defn token-hash
  "A short SHA-256 prefix of `token`, or nil. Safe to log."
  [token]
  (when (and (string? token) (seq token))
    (subs (cs/content-hash token) 0 token-hash-chars)))

(defn fingerprint
  "A credential's fingerprint {:token-hash :expires-at :account}, or nil when
   there is no token. Pure; the token itself never leaves this function."
  [{:keys [token expires-at account]}]
  (when-let [h (token-hash token)]
    {:token-hash h :expires-at expires-at :account account}))

(defn changed?
  "True when `after` names a usable credential other than `before`: another
   token hash, expiry or account."
  [before after]
  (boolean (and after (not= before after))))

(defn decide
  "What the rail does once the reload has run. Pure.

     :retry         the credential changed to one this call has not yet
                    retried with: ask again at once
     :fall-through  nothing changed (or this credential was already tried):
                    today's rails decide (backoff, fail fast, terminal)

   `tried` is the set of fingerprints this call has already retried with, so
   \"at most once per change\" holds and the rail can never loop."
  [before after tried]
  (if (and (changed? before after) (not (contains? tried after)))
    :retry
    :fall-through))

(defn progress-line
  "The hivemind progress line for one recovery. Hashes, never tokens."
  [{:keys [provider status before after verdict]}]
  (str "auth-recovery " (if provider (name provider) "?") " " status ": "
       (or (:token-hash before) "none") " -> " (or (:token-hash after) "none")
       (when (and after before (not= (:account before) (:account after))) " (account changed)")
       (if (= :retry verdict)
         ", retrying once"
         ", unchanged: falling through to the usual rail")))
