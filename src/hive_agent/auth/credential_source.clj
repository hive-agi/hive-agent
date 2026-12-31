;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.credential-source
  "ICredentialSource: one OAuth subscription's credential, as the
   auth-recovery rail (hive-agent.llm.resilience) needs to see it.

   Each subscription keeps its login in its own place:
     :anthropic  ~/.claude/.credentials.json (per profile), cached in memory
                 by the token authority (hive-agent.auth.oauth)
     :chatgpt    $CODEX_HOME/auth.json, the codex CLI's login
     :kimi       the Kimi Code CLI's credentials file

   The rail asks two things of a source:
     current   the credential the process would use right now
     reload!   invalidate any in-memory copy, read the source of truth again
               and refresh when the token there is expired; return the result

   Both answer {:token :expires-at :account} (or nil when there is no login).
   The token is handed straight to hive-agent.llm.auth-recovery/fingerprint,
   which keeps only a hash prefix; a source never logs or throws one.

   Every adapter takes its effects as injected fns, so tests drive the rail
   with in-memory sources and never touch a file."
  (:require [hive-agent.auth.chatgpt :as chatgpt]
            [hive-agent.auth.kimi :as kimi]
            [hive-agent.auth.oauth :as oauth]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]
            [hive-agent.auth.gemini :as gemini]
            [clojure.java.io :as io]))

(defprotocol ICredentialSource
  (current [this]
    "{:token :expires-at :account} the process would use now, or nil.")
  (reload! [this]
    "Drop any in-memory credential, re-read the source of truth (refreshing
     an expired token), and return the now-current credential, or nil."))

(defn- quietly
  "Run `f`; on failure log the exception class only (a credential error's
   message may quote the file) and return nil."
  [label f]
  (try (f)
       (catch Exception e
         (log/warn {:event :credential-source/failed :source label
                    :exception (.getName (class e)) :error (:error (ex-data e))})
         nil)))

(m/=> quietly [:=> [:cat :keyword as/Fn] :any])

;; =============================================================================
;; Anthropic — the token authority over the credentials file
;; =============================================================================

(defn anthropic-credential
  "The rail's view of a claudeAiOauth map. Pure."
  [creds]
  (when-let [t (:accessToken creds)]
    {:token t :expires-at (:expiresAt creds)
     :account (or (:accountUuid creds) (:emailAddress creds))}))

(def RailCredential
  "The rail's view of one subscription's credential. :expires-at and
   :account are copied from the source, so their type is the source's."
  [:maybe [:map [:token :any] [:expires-at :any] [:account :any]]])

(m/=> anthropic-credential [:=> [:cat [:maybe :map]] RailCredential])

;; read-fn   : profile -> claudeAiOauth map or nil   (oauth/read-credentials)
;; reread-fn : profile -> token or nil; drops the cache, re-reads the file and
;;             refreshes an expired token, single-flighted (oauth/reread)
(defrecord AnthropicSource [profile read-fn reread-fn]
  ICredentialSource
  (current [_] (quietly :anthropic #(anthropic-credential (read-fn profile))))
  (reload! [_]
    (quietly :anthropic #(do (reread-fn profile)
                             (anthropic-credential (read-fn profile))))))

(defn anthropic-source
  ([profile] (anthropic-source profile {}))
  ([profile {:keys [read-fn reread-fn authority]}]
   (->AnthropicSource profile
                      (or read-fn oauth/read-credentials)
                      (or reread-fn #(oauth/reread (or authority (oauth/token-authority)) %)))))

(def Source
  "An ICredentialSource implementation."
  [:fn {:gen/schema :nil
        :gen/fmap   (fn [_] (->AnthropicSource "default" (constantly nil) (constantly nil)))}
   #(satisfies? ICredentialSource %)])

(def SourceSeams
  "Injected effects; every one defaults to the real file/refresh path."
  [:map-of :keyword :any])

(m/=> anthropic-source
  [:function
   [:=> [:cat [:maybe :string]] Source]
   [:=> [:cat [:maybe :string] SourceSeams] Source]])

;; =============================================================================
;; ChatGPT — the codex CLI's auth.json
;; =============================================================================

(defn chatgpt-credential
  "The rail's view of an auth.json map. Pure."
  [auth]
  (when-let [t (get-in auth [:tokens :access_token])]
    {:token t :expires-at (chatgpt/expires-at-ms t)
     :account (or (get-in auth [:tokens :account_id]) (chatgpt/account-id t))}))

(m/=> chatgpt-credential [:=> [:cat [:maybe :map]] RailCredential])

;; read-fn    : () -> auth.json map or nil
;; refresh-fn : () -> refreshed auth map (locks, re-reads, refreshes if due)
;; now-fn     : () -> epoch ms
(defrecord ChatGPTSource [read-fn refresh-fn now-fn]
  ICredentialSource
  (current [_] (quietly :chatgpt #(chatgpt-credential (read-fn))))
  (reload! [_]
    ;; No in-memory copy to drop: every call reads the file. Refresh only
    ;; when the token on disk is due.
    (quietly :chatgpt
             #(let [auth (read-fn)]
                (chatgpt-credential
                 (if (and auth (chatgpt/needs-refresh? (get-in auth [:tokens :access_token]) (now-fn)))
                   (refresh-fn)
                   auth))))))

(defn chatgpt-source
  ([] (chatgpt-source {}))
  ([{:keys [read-fn refresh-fn now-fn]}]
   (->ChatGPTSource (or read-fn #(chatgpt/read-auth (chatgpt/auth-file)))
                    (or refresh-fn #(chatgpt/refresh! (chatgpt/auth-file) false))
                    (or now-fn #(System/currentTimeMillis)))))

(m/=> chatgpt-source
  [:function
   [:=> [:cat] Source]
   [:=> [:cat SourceSeams] Source]])

;; =============================================================================
;; Kimi — the Kimi Code CLI's credentials file
;; =============================================================================

(defn kimi-credential
  "The rail's view of a Kimi credentials map. Pure."
  [auth]
  (when-let [t (:access_token auth)]
    {:token t
     :expires-at (when (number? (:expires_at auth)) (long (* 1000 (:expires_at auth))))
     :account nil}))

(m/=> kimi-credential
  [:=> [:cat [:maybe :map]]
   [:maybe [:map [:token :any] [:expires-at [:maybe :int]] [:account :nil]]]])

;; read-fn    : () -> credentials map or nil
;; refresh-fn : (previous) -> refreshed map (CLI-locked; reuses a CLI rotation)
;; now-fn     : () -> epoch SECONDS
(defrecord KimiSource [read-fn refresh-fn now-fn]
  ICredentialSource
  (current [_] (quietly :kimi #(kimi-credential (read-fn))))
  (reload! [_]
    (quietly :kimi
             #(let [auth (read-fn)]
                (kimi-credential
                 (if (and auth (kimi/needs-refresh? auth (now-fn)))
                   (refresh-fn auth)
                   auth))))))

(defn kimi-source
  ([] (kimi-source {}))
  ([{:keys [read-fn refresh-fn now-fn]}]
   (->KimiSource (or read-fn #(kimi/read-auth (:file (kimi/location))))
                 (or refresh-fn #(kimi/refresh! (kimi/location) false %))
                 (or now-fn #(quot (System/currentTimeMillis) 1000)))))

;; =============================================================================
;; Gemini — Gemini CLI's oauth_creds.json
;; =============================================================================

(defn gemini-credential
  "The rail's view of a Gemini oauth_creds.json map. Pure."
  [auth]
  (when-let [t (:access_token auth)]
    (when-not (empty? t)
      {:token      t
       :expires-at (gemini/expires-at-ms auth)
       :account    (:email auth)})))

(m/=> gemini-credential
  [:=> [:cat [:maybe :map]]
   [:maybe [:map [:token :any] [:expires-at [:maybe :int]] [:account :any]]]])

(defrecord GeminiSource [read-fn refresh-fn now-fn]
  ICredentialSource
  (current [_] (quietly :gemini #(gemini-credential (read-fn))))
  (reload! [_]
    (quietly :gemini
             #(let [auth (read-fn)]
                (gemini-credential
                 (if (and auth (gemini/needs-refresh? auth (now-fn)))
                   (refresh-fn)
                   auth))))))

(defn gemini-login?
  "True when Gemini CLI left a credentials file behind. A Gemini request in
   API-key mode has none, and `source-for` returns nil for it so the
   auth-recovery rail never reloads a file that does not exist."
  []
  (.isFile (io/file (:file (gemini/location)))))

(m/=> gemini-login? [:=> [:cat] :boolean])

(defn gemini-source
  ([] (gemini-source {}))
  ([{:keys [read-fn refresh-fn now-fn]}]
   (->GeminiSource (or read-fn #(gemini/read-auth (:file (gemini/location))))
                   (or refresh-fn #(gemini/refresh! (gemini/location) false))
                   (or now-fn #(System/currentTimeMillis)))))

(m/=> gemini-source
  [:function
   [:=> [:cat] Source]
   [:=> [:cat SourceSeams] Source]])

(m/=> kimi-source
  [:function
   [:=> [:cat] Source]
   [:=> [:cat SourceSeams] Source]])

;; =============================================================================
;; Selection
;; =============================================================================

(defn oauth-provider-key
  "The OAuth subscription a request's `params` is served by — :anthropic,
   :chatgpt, :kimi or :gemini — or nil (an API-key provider, or Anthropic with
   an explicit :api-key). Mirrors hive-agent.llm.router/resolve-provider-key
   for the subscription families. Pure."
  [{:keys [provider model api-key]}]
  (let [p (some-> provider keyword)
        k (cond
            (#{:anthropic} p)                                  :anthropic
            (#{:chatgpt :codex} p)                             :chatgpt
            (#{:kimi} p)                                       :kimi
            (#{:gemini :google} p)                             :gemini
            (some? p)                                          nil
            (and (string? model) (re-find #"^(claude-|anthropic/)" model)) :anthropic
            (and (string? model) (re-find #"^(chatgpt|codex)[:/]" model))  :chatgpt
            (and (string? model) (re-find #"^kimi[:/]" model))            :kimi
            (and (string? model) (re-find #"^(gemini|google)[:/]" model))  :gemini
            :else nil)]
    (when-not (and (= :anthropic k) (string? api-key) (seq api-key))
      k)))

(def RequestParams
  "The request keys oauth-provider-key reads. :provider is anything
   `keyword` accepts."
  [:map
   [:provider {:optional true} [:maybe [:or :keyword :string :symbol]]]
   [:model {:optional true} :any]
   [:api-key {:optional true} :any]])

(m/=> oauth-provider-key
  [:=> [:cat RequestParams] [:maybe [:enum :anthropic :chatgpt :kimi :gemini]]])

(defn source-for
  "The credential source behind a request's `params`, or nil when the request
   is not served by an OAuth subscription. Anthropic with ANTHROPIC_API_KEY in
   the environment is an API-key request (oauth/resolve-auth prefers it), and
   Gemini is one when no login file exists: `hive-agent.llm.gemini` then bills
   GEMINI_API_KEY / GOOGLE_API_KEY through the OpenAI-compatible shim, so the
   rail would have nothing to reload."
  [params]
  (case (oauth-provider-key params)
    :anthropic (when-not (seq (System/getenv "ANTHROPIC_API_KEY"))
                 (anthropic-source (:profile params)))
    :chatgpt   (chatgpt-source)
    :kimi      (kimi-source)
    :gemini    (when (gemini-login?) (gemini-source))
    nil))

(m/=> source-for
  [:=> [:cat [:and RequestParams [:map [:profile {:optional true} [:maybe :string]]]]]
   [:maybe Source]])
