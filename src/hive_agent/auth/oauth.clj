;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.oauth
  "OAuth token management for Claude AI (Max/Pro) billing.

   Reads credentials from ~/.claude/.credentials.json (same file CC uses).
   Auto-refreshes tokens before expiry. Thread-safe.

   Disk IO, atomic POSIX permissions, and spec-validated caching are
   delegated to hive-agent.auth.credential-store (see smell #7 in
   plans/drone-refactor-2026-04-13.edn). This namespace now only owns:
     - the refresh-token! HTTP call
     - expiry arithmetic
     - the public get-access-token / auth-header / clear-cache! facade

   Token shape in credentials file:
     {:claudeAiOauth {:accessToken  \"ey...\"
                      :refreshToken \"rt-...\"
                      :expiresAt    1775343827004
                      :scopes       [\"user:inference\" ...]
                      :subscriptionType \"max\"}}

   Refresh endpoint: POST https://platform.claude.com/v1/oauth/token
   Client ID: 9d1c250a-e61b-44d9-88ed-5944d1962f5e (CC's public client ID)"
  (:require [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.profile :as profile]
            [hive-agent.auth.profile-fetch :as pfetch]
            [hive-agent.auth.token-exchanger :as tx]
            [hive-agent.auth.well-known :as wk]
            [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :as r]
            [hive-agent.auth.choice :as choice]
            [hive-agent.reload-safe :as reload-safe]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]))

;; =============================================================================
;; AuthType ADT — closed sum of supported Anthropic auth strategies
;; =============================================================================

(defadt AuthType
  "Supported Anthropic authentication strategies.

   Variants:
     :auth/oauth    — OAuth access token from ~/.claude/.credentials.json
     :auth/api-key  — ANTHROPIC_API_KEY (pay-as-you-go)"
  [:auth/oauth   {:token string?}]
  [:auth/api-key {:key   string?}])

;; =============================================================================
;; Constants — wire constants moved to hive-agent.auth.well-known
;; =============================================================================

(def ^:private grace-period-ms (* 5 60 1000)) ;; 5 minutes

(defn- claude-ai-flow-config
  "Resolve the :claude-ai flow config (the existing refresh path).
   Throws ex-info if well-known has been corrupted; the legacy
   refresh API never had to handle a missing flow because the URL
   and client-id were hardcoded."
  []
  (let [res (wk/flow-config :claude-ai)]
    (when (r/err? res)
      (throw (ex-info "Cannot resolve :claude-ai flow"
                      {:result res})))
    (:ok res)))

(m/=> claude-ai-flow-config
  [:=> [:cat] [:map [:token-url :string] [:client-id :string] [:authorize-url :string]]])

;; =============================================================================
;; Credentials File — delegated to credential-store
;; =============================================================================

(defn- store-for
  "Resolve the credential store for the given profile (nil = active)."
  [profile-name]
  (if profile-name
    (profile/store-for-profile profile-name)
    (profile/active-store)))

(m/=> store-for [:=> [:cat [:maybe :string]] cs/Store])

(defn read-credentials
  "Read claudeAiOauth from the credentials file for the active profile.
   Single-arity preserves legacy shape; pass a profile-name to read
   a specific account. Returns the credentials map or nil."
  ([] (read-credentials nil))
  ([profile-name]
   (let [res (cs/read (store-for profile-name))]
     (when (r/ok? res) (:ok res)))))

(def QuotaAccountId
  "A provider account UUID in the lower-case form the ledger is keyed by."
  [:re {:gen/schema :uuid :gen/fmap str}
   #"^[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}$"])

(defn quota-account-id
  "Provider account UUID for a usable credentials snapshot, never its token,
   email, or profile alias. A legacy or unenriched login is unattributed."
  [{:keys [accountUuid accessToken]}]
  (when (and (string? accessToken) (seq accessToken)
             (string? accountUuid)
             (re-matches #"(?i)[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}" accountUuid))
    (.toLowerCase ^String accountUuid java.util.Locale/ROOT)))

(m/=> quota-account-id
  [:=> [:cat [:maybe as/StoredCredentials]] [:maybe QuotaAccountId]])

(defn request-quota-account-id
  "Attribute the OAuth token actually selected for a request. If a new login
   or refresh raced that selection, the mismatched snapshot is unknown."
  [profile token]
  (when (and (string? token) (seq token))
    (try (let [creds (read-credentials profile)]
           (when (= token (:accessToken creds)) (quota-account-id creds)))
         (catch Exception _ nil))))

(m/=> request-quota-account-id
  [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe QuotaAccountId]])

(m/=> read-credentials
  [:function
   [:=> [:cat] [:maybe as/StoredCredentials]]
   [:=> [:cat [:maybe :string]] [:maybe as/StoredCredentials]]])

;; =============================================================================
;; Token Expiry
;; =============================================================================

(defn token-expired?
  "True if token is expired or within grace period."
  [creds]
  (let [expires-at (:expiresAt creds)]
    (or (nil? expires-at)
        (< expires-at (+ (System/currentTimeMillis) grace-period-ms)))))

(def ExpiryCreds
  "The credential key token-expired? reads; a missing or nil expiry counts
   as expired."
  [:maybe [:map [:expiresAt {:optional true} [:maybe :int]]]])

(m/=> token-expired? [:=> [:cat ExpiryCreds] :boolean])

;; =============================================================================
;; Token Refresh — delegates to hive-agent.auth.token-exchanger
;; =============================================================================

(defn refresh-token!
  "Refresh the OAuth token. Returns new credentials map on success
   or nil on failure (preserving the legacy nullable API used by
   `try-refresh` below).

   Implementation delegates to ClaudeAiTokenExchanger so the wire
   format and parse path are shared with the new authorization-code
   flow in hive-agent.auth.login."
  [refresh-token-str]
  (let [{:keys [token-url client-id]} (claude-ai-flow-config)
        exchanger (tx/default-exchanger token-url)
        result    (tx/refresh! exchanger
                               {:refresh-token refresh-token-str
                                :client-id     client-id
                                :now-millis    (System/currentTimeMillis)})]
    (when (r/ok? result)
      (:ok result))))

(m/=> refresh-token! [:=> [:cat [:maybe :string]] [:maybe tx/TokenCredentials]])

;; =============================================================================
;; Token Cache Facade — delegates to credential-store
;; =============================================================================

(defn- enrich-credentials!
  "Conditionally fetch `/api/oauth/profile` and merge into `creds`.
   Persists the enriched creds via `store`. Returns the (possibly
   enriched) creds map. Network failures are swallowed — the caller
   still gets a usable token even if enrichment fails."
  [creds store]
  (if-not (pfetch/needs-enrichment? creds)
    creds
    (let [token (:accessToken creds)
          res   (when (and token (seq token)) (pfetch/fetch! token))]
      (if (and res (r/ok? res))
        (let [enriched (merge creds (:ok res))]
          (cs/save! store enriched)
          enriched)
        creds))))

(m/=> enrich-credentials! [:=> [:cat :map cs/Store] :map])

(defn- try-refresh
  "Attempt token refresh, persist to the given store. Returns access
   token or nil. Disk failures surface in the store's Result but are
   collapsed here so callers still receive a token if refresh succeeded
   in memory."
  [creds store]
  (when-let [refreshed (when (:refreshToken creds)
                         (refresh-token! (:refreshToken creds)))]
    ;; save! writes to supervised IO pool; a write Err does not mask the
    ;; in-memory refresh — we still return the new access token.
    (let [refreshed (merge (select-keys creds [:accountUuid]) refreshed)]
      (cs/save! store refreshed)
      ;; Enrichment may update account metadata, but a failed profile lookup
      ;; must not erase the stable ID across a refresh of this same login.
      (enrich-credentials! refreshed store)
      (:accessToken refreshed))))

(m/=> try-refresh [:=> [:cat :map cs/Store] [:maybe :string]])

;; =============================================================================
;; Token Authority — ITokenAuthority protocol + single-flight record
;;
;; Anthropic rotates the refresh token on each use (see token-exchanger). N
;; concurrent lings on ONE account each firing an independent refresh means the
;; first consumes the refresh token and the rest POST a stale one — they 401,
;; trip the resilience :auth rail, and re-POSTing a rotated token trips
;; Anthropic's replay detection, revoking the whole token family.
;;
;; The authority is the DIP seam that owns refresh POLICY. SingleFlightAuthority
;; serializes refresh PER account (different accounts refresh in parallel) with
;; a double-checked read so a burst does at most one HTTP refresh; late arrivals
;; observe the freshly-rotated token. Effect seams (store lookup, credential
;; read, HTTP refresh, enrichment, clock) are injected — the record is
;; unit-testable with a counting refresh-fn + in-memory read-fn, no var mocking.
;; =============================================================================

(def ^:private coalesce-window-ms 10000)

(defprotocol ITokenAuthority
  "Resolves valid OAuth access tokens per account. Implementations own the
   refresh policy; callers just ask for a usable token."
  (access-token [this profile-name]
    "A valid access token for `profile-name` (auto-refreshed within the grace
     window), or nil when no credentials exist.")
  (force-refresh [this profile-name]
    "Force a refresh for `profile-name` now; returns the new access token or
     nil. Coalesces with any concurrent or just-completed refresh.")
  (reread [this profile-name]
    "Drop the cached credentials for `profile-name` and re-read them from the
     source of truth (the credentials file another tool — Claude Code `/login`
     — may have rotated under us). Returns the now-current access token, or
     nil when no credentials exist. Single-flight per account: a burst of
     callers within the coalesce window performs ONE cache drop + re-read and
     the rest are served the token it produced. A still-valid re-read token
     is returned as-is (no refresh POST), so a 401 herd can never replay a
     rotated refresh token."))

;; -- pure calculations -------------------------------------------------------

(defn- fresh-token
  "A usable, non-expired access token from creds, or nil. Pure."
  [creds]
  (when (and creds (not (token-expired? creds)))
    (:accessToken creds)))

(m/=> fresh-token
  [:=> [:cat [:and ExpiryCreds [:maybe [:map [:accessToken {:optional true} [:maybe :string]]]]]]
   [:maybe :string]])

(defn- monitor-for
  "Intern one monitor Object per account in `monitors` so concurrent refreshes
   of the SAME account serialize while different accounts proceed in parallel."
  [monitors k]
  (or (get @monitors k)
      (get (swap! monitors update k (fn [m] (or m (Object.)))) k)))

(def Atom
  "A clojure atom (the authority's monitor and window maps)."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (atom {}))} #(instance? clojure.lang.IAtom %)])

(m/=> monitor-for [:=> [:cat Atom :any] :some])

(defn- -single-flight
  "Core coordination policy: under the account monitor, double-check the store
   and refresh at most once per burst. Pure policy over the record's injected
   effect seams.

   Coalescing:
     - if any caller refreshed within `coalesce-ms`, reuse the stored token
       (kills the thundering herd, even for `force?`);
     - else if not `force?` and the token is still valid, reuse it;
     - else perform the single refresh, persist, and stamp the window."
  [{:keys [read-fn refresh-fn now-fn coalesce-ms monitors last-refresh]} k store force?]
  (locking (monitor-for monitors k)
    (let [creds (read-fn store)
          just? (when-let [t (get @last-refresh k)] (< (- (now-fn) t) coalesce-ms))]
      (cond
        (and just? creds (:accessToken creds)) (:accessToken creds)
        (and (not force?) (fresh-token creds)) (:accessToken creds)
        creds (let [tok (refresh-fn creds store)]
                (when tok (swap! last-refresh assoc k (now-fn)))
                (or tok (:accessToken creds)))
        :else nil))))

(def AuthorityState
  "The SingleFlightAuthority fields the single-flight policies read."
  [:map
   [:read-fn as/Fn] [:now-fn as/Fn] [:coalesce-ms :int]
   [:monitors Atom] [:last-refresh Atom]
   [:refresh-fn {:optional true} as/Fn]
   [:clear-fn {:optional true} as/Fn]
   [:last-reread {:optional true} Atom]])

(m/=> -single-flight [:=> [:cat AuthorityState :any :any :any] [:maybe :string]])

;; -- record ------------------------------------------------------------------

(defn- -single-flight-reread
  "Re-read policy for a 401 (token revoked under us, e.g. by a Claude Code
   `/login` that rotated the token family while our cache still served the old
   access token). Under the SAME per-account monitor as refresh:

     - if a peer re-read this account within `coalesce-ms`, serve the token it
       loaded (the herd does ONE cache drop + disk read, not N);
     - else drop the cache, read the source of truth, stamp the window, and
       return the re-read token. Only when that token is itself expired does it
       fall through to the (reentrant, single-flighted) refresh path — a valid
       re-read token never triggers a refresh POST, so a 401 herd cannot replay
       a rotated refresh token (see the 2026-07-05 refresh-race postmortem)."
  [{:keys [read-fn clear-fn now-fn coalesce-ms monitors last-reread] :as auth} k store]
  (locking (monitor-for monitors k)
    (let [just? (when-let [t (get @last-reread k)] (< (- (now-fn) t) coalesce-ms))]
      (if just?
        (:accessToken (read-fn store))
        (do (clear-fn store)
            (let [creds (read-fn store)]
              (swap! last-reread assoc k (now-fn))
              (cond
                (nil? creds)        nil
                (fresh-token creds) (:accessToken creds)
                :else               (-single-flight auth k store false))))))))

(m/=> -single-flight-reread [:=> [:cat AuthorityState :any :any] [:maybe :string]])

(defrecord SingleFlightAuthority
  ;; profile-key-fn : profile-name -> canonical account key (nil -> active)
  ;; store-fn       : profile-name -> ICredentialStore
  ;; read-fn        : store -> creds-or-nil
  ;; refresh-fn     : creds -> store -> access-token-or-nil (persists on success)
  ;; enrich-fn      : creds -> store -> void (opportunistic profile enrichment)
  ;; now-fn         : () -> epoch-millis (clock seam)
  ;; coalesce-ms    : reuse-a-just-refreshed-token window
  ;; monitors       : atom {account-key -> Object}
  ;; last-refresh   : atom {account-key -> millis}
  ;; clear-fn       : store -> void (drop the in-memory credential cache)
  ;; last-reread    : atom {account-key -> millis}
  [profile-key-fn store-fn read-fn refresh-fn enrich-fn now-fn coalesce-ms
   monitors last-refresh clear-fn last-reread]
  ITokenAuthority
  (access-token [this profile-name]
    (let [store (store-fn profile-name)
          creds (read-fn store)]
      (when creds
        (if (token-expired? creds)
          (-single-flight this (profile-key-fn profile-name) store false)
          (do (enrich-fn creds store) (:accessToken creds))))))
  (force-refresh [this profile-name]
    (-single-flight this (profile-key-fn profile-name) (store-fn profile-name) true))
  (reread [this profile-name]
    (-single-flight-reread this (profile-key-fn profile-name) (store-fn profile-name))))

(defn make-authority
  "Construct a SingleFlightAuthority. Seams default to the real store/refresh/
   clock; override any of them (store-fn/read-fn/refresh-fn/enrich-fn/clear-fn/
   now-fn/coalesce-ms) for tests — no var redefinition required."
  ([] (make-authority {}))
  ([{:keys [profile-key-fn store-fn read-fn refresh-fn enrich-fn clear-fn now-fn
            coalesce-ms]
     :or   {profile-key-fn (fn [pn] (or pn (profile/read-active-profile)))
            store-fn        store-for
            read-fn         (fn [store] (:ok (cs/read store)))
            refresh-fn      try-refresh
            enrich-fn       enrich-credentials!
            clear-fn        (fn [store] (cs/clear! store))
            now-fn          #(System/currentTimeMillis)
            coalesce-ms     coalesce-window-ms}}]
   (->SingleFlightAuthority profile-key-fn store-fn read-fn refresh-fn enrich-fn
                            now-fn coalesce-ms (atom {}) (atom {})
                            clear-fn (atom {}))))

(def Authority
  "An ITokenAuthority implementation."
  [:fn {:gen/schema :nil
        :gen/fmap   (fn [_] (make-authority {:store-fn (constantly nil) :read-fn (constantly nil)}))}
   #(satisfies? ITokenAuthority %)])

(m/=> make-authority
  [:function
   [:=> [:cat] Authority]
   [:=> [:cat [:map-of :keyword :any]] Authority]])

(defonce ^:private authority-ref (atom nil))

(defn- default-authority
  "The process-wide authority, rebuilt after a reload of this ns with its
   single-flight state (monitors, refresh/re-read windows) carried over."
  []
  (reload-safe/current! authority-ref ITokenAuthority
    #(cond-> (make-authority)
       % (merge (select-keys % [:monitors :last-refresh :last-reread])))))

(m/=> default-authority [:=> [:cat] Authority])

;; -- facade (stable public API; delegates to the default authority) ----------

(defn get-access-token
  "Get a valid access token, auto-refreshing if needed. Thread-safe.
   Single-arity uses the active profile; pass a profile-name for a specific
   account. Refresh is single-flighted per account (see SingleFlightAuthority):
   a burst of concurrent lings on one profile performs at most one HTTP refresh."
  ([] (get-access-token nil))
  ([profile-name] (access-token (default-authority) profile-name)))

(m/=> get-access-token
  [:function
   [:=> [:cat] [:maybe :string]]
   [:=> [:cat [:maybe :string]] [:maybe :string]]])

(defn force-refresh!
  "Force-refresh the active (or named) profile's access token now. Returns the
   new token or nil. Single-flighted: if another caller refreshed this account
   within the coalesce window, returns that freshly-rotated token instead of
   POSTing a stale refresh token (which would 401 and, on replay, risk revoking
   the whole token family). An isolated force still refreshes."
  ([] (force-refresh! nil))
  ([profile-name] (force-refresh (default-authority) profile-name)))

(m/=> force-refresh!
  [:function
   [:=> [:cat] [:maybe :string]]
   [:=> [:cat [:maybe :string]] [:maybe :string]]])

(defn auth-header
  "Get authorization header map, or nil if no token available."
  ([] (auth-header nil))
  ([profile-name]
   (when-let [token (get-access-token profile-name)]
     {"Authorization" (str "Bearer " token)})))

(def AuthHeader
  "The Authorization header map, nil when no token is on hand."
  [:maybe [:map ["Authorization" :string]]])

(m/=> auth-header
  [:function
   [:=> [:cat] AuthHeader]
   [:=> [:cat [:maybe :string]] AuthHeader]])

(defn clear-cache!
  "Clear token cache for the active (or named) profile.
   Prefer `reread!` on a 401: it clears AND re-reads, single-flighted."
  ([] (clear-cache! nil))
  ([profile-name]
   (cs/clear! (store-for profile-name))))

(m/=> clear-cache!
  [:function
   [:=> [:cat] as/AnyResult]
   [:=> [:cat [:maybe :string]] as/AnyResult]])

(defn token-authority
  "The process-wide ITokenAuthority. Callers that need to inject a different
   authority (tests, alternate credential sources) take one as a parameter and
   default to this — they depend on the protocol, never on the record."
  []
  (default-authority))

(m/=> token-authority [:=> [:cat] Authority])

(defn reread!
  "Drop the cached credentials for the active (or named) profile and re-read
   them from disk; returns the current access token or nil. Single-flighted
   per account (see ITokenAuthority/reread)."
  ([] (reread! nil))
  ([profile-name] (reread (default-authority) profile-name)))

(m/=> reread!
  [:function
   [:=> [:cat] [:maybe :string]]
   [:=> [:cat [:maybe :string]] [:maybe :string]]])

;; =============================================================================
;; Auth Resolution — returns a closed AuthType value for dispatch
;; =============================================================================

(defn resolve-auth
  "Return an AuthType ADT value for the given request params, or nil when the
   credential the request may use is not on hand. Callers fail loudly on nil.

   Collects the explicit :api-key, the environment key and the OAuth token,
   then decides with `hive-agent.auth.choice/choose-auth` under params
   :auth-mode:
     :oauth   -> the OAuth token only, never a key; the environment key is never read
     :api-key -> the explicit key, then the environment key; the token is never read
     nil      -> explicit key, then the token, then the environment key

   SOURCES {:env-key (fn [] -> key or nil) :token (fn [profile] -> token or nil)}
   are the credential ports. The 1-arity reads ANTHROPIC_API_KEY and the
   profile's token (profile: params :profile > CLAUDE_PROFILE env >
   ~/.config/hive-agent/active-account > \"default\")."
  ([params]
   (resolve-auth params {:env-key #(System/getenv "ANTHROPIC_API_KEY")
                         :token   get-access-token}))
  ([{:keys [api-key profile auth-mode]} {:keys [env-key token]}]
   (let [mode   auth-mode
         chosen (choice/choose-auth
                 {:mode     mode
                  :explicit api-key
                  :env-key  (when-not (= :oauth mode) (env-key))
                  :token    (when-not (= :api-key mode) (token profile))})]
     (case (:auth/kind chosen)
       :api-key (auth-type :auth/api-key {:key (:value chosen)})
       :oauth   (auth-type :auth/oauth {:token (:value chosen)})
       nil))))

(def AuthParams
  "The request keys resolve-auth reads."
  [:map
   [:api-key {:optional true} :any]
   [:profile {:optional true} [:maybe :string]]
   [:auth-mode {:optional true} [:maybe [:enum :oauth :api-key]]]])

(def AuthSources
  "The credential ports: env-key () -> key, token (profile) -> token."
  [:map [:env-key as/Fn] [:token as/Fn]])

(def AuthTypeValue
  "An AuthType ADT value."
  [:multi {:dispatch :adt/variant}
   [:auth/oauth [:map [:adt/type [:= :AuthType]] [:adt/variant [:= :auth/oauth]] [:token [:string {:min 1}]]]]
   [:auth/api-key [:map [:adt/type [:= :AuthType]] [:adt/variant [:= :auth/api-key]] [:key [:string {:min 1}]]]]])

(m/=> resolve-auth
  [:function
   [:=> [:cat AuthParams] [:maybe AuthTypeValue]]
   [:=> [:cat AuthParams AuthSources] [:maybe AuthTypeValue]]])
