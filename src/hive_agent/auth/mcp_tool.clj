;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.mcp-tool
  "MCP-tool surface for hive-agent.auth.login.

   Exposes the OAuth login/logout/status/flows commands as a top-level
   `auth` MCP tool registered via hive-mcp.extensions.registry. When
   the user invokes (auth :command 'login') from any MCP-aware client
   (Claude Code, Claude Desktop, etc.), this handler:

     1. Calls hive-agent.auth.login/login! synchronously
     2. login! generates PKCE, binds a loopback HTTP server, and
        SPAWNS THE BROWSER on the JVM's host
     3. Blocks (up to :timeout-ms) for the browser callback
     4. Persists tokens via the credential store
     5. Returns the LoginOutcome to the MCP client as a JSON response

   Caveat: the browser opens on whichever machine the JVM runs on.
   For headless servers, ShellBrowserOpener falls back to printing
   the URL to stderr — the user can then copy-paste from the JVM
   stdout/stderr into a local browser.

   Why a separate ns from login.clj: keeps MCP plumbing (json
   wrapper, schema, error formatting) out of the core flow. login.clj
   stays callable as a plain Clojure API; this ns is the wire shim."
  (:require [clojure.string :as str]
            [hive-agent.auth.login :as login]
            [hive-agent.auth.well-known :as wk]
            [hive-agent.auth.oauth :as oauth]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.profile :as profile]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-agent.auth.schema :as as]))

;; =============================================================================
;; MCP response shaping
;; =============================================================================

(defn ^:private mcp-text
  "Build an MCP tool result from a plain string (no JSON wrapping —
   raw text). For human-friendly status reporting."
  [^String s]
  {:type "text" :text s})

(m/=> mcp-text [:=> [:cat :string] as/McpContent])

(defn ^:private mcp-edn
  "Render any value as a single-line pretty-edn text response.
   The MCP `text` content field accepts arbitrary text; consumers
   can read-string back to data if they want structure."
  [v]
  (mcp-text (pr-str v)))

(m/=> mcp-edn [:=> [:cat :any] as/McpContent])

(defn ^:private mcp-error
  "Standard error response. `category` is the keyword to surface;
   `details` is a structured map of additional context."
  [category details]
  {:type "text"
   :text (pr-str {:error category :details details})
   :isError true})

(def McpError
  "An MCP error content item."
  [:and as/McpContent [:map [:isError [:= true]]]])

(m/=> mcp-error [:=> [:cat :keyword :any] McpError])

;; =============================================================================
;; LoginOutcome → MCP response
;; =============================================================================

(defn ^:private outcome->response
  [outcome]
  (adt-case login/LoginOutcome outcome
    :login/ok
    (mcp-edn {:status :ok
              :access-token-prefix
              (when-let [t (-> outcome :credentials :accessToken)]
                (str (subs t 0 (min 8 (count t))) "..."))
              :expires-at      (-> outcome :credentials :expiresAt)
              :scopes          (-> outcome :credentials :scopes)
              :subscription    (-> outcome :credentials :subscriptionType)})

    :login/cancelled
    (mcp-error :auth/cancelled
               {:reason (:reason outcome)
                :hint   "User declined the consent screen or closed the browser."})

    :login/timeout
    (mcp-error :auth/timeout
               {:after-ms (:after-ms outcome)
                :hint "Increase :timeout_ms or complete the browser flow faster."})

    :login/error
    (mcp-error :auth/error
               {:reason  (:reason outcome)
                :details (:details outcome)})))

(m/=> outcome->response [:=> [:cat login/Outcome] as/McpContent])

;; =============================================================================
;; Command handlers
;; =============================================================================

(defn ^:private parse-flow [s]
  (cond
    (nil? s)         nil
    (keyword? s)     s
    (string? s)      (keyword s)
    :else            nil))

(m/=> parse-flow [:=> [:cat :any] [:maybe :keyword]])

(defn handle-login
  "Run the OAuth flow. Stores under the active profile by default;
   pass :as <name> to log in to a named slot without disturbing
   the active account. Blocks for up to :timeout_ms (default 120000)."
  [{:keys [flow timeout_ms authorize_url client_id as]}]
  (let [profile-name (or as (profile/read-active-profile))
        store        (profile/store-for-profile profile-name)
        opts (cond-> {:store store}
               flow          (assoc :flow (parse-flow flow))
               timeout_ms    (assoc :timeout-ms (long timeout_ms))
               authorize_url (assoc :authorize-url authorize_url)
               client_id     (assoc :client-id client_id))
        outcome (login/login! opts)]
    (outcome->response outcome)))

(def ToolParams
  "MCP tool params as the handlers read them: snake_case string-typed
   fields from the wire, every one optional."
  [:map
   [:command {:optional true} :any]
   [:flow {:optional true} :any]
   [:timeout_ms {:optional true} [:maybe number?]]
   [:authorize_url {:optional true} [:maybe :string]]
   [:client_id {:optional true} [:maybe :string]]
   [:as {:optional true} [:maybe :string]]
   [:profile {:optional true} [:maybe :string]]])

(m/=> handle-login [:=> [:cat ToolParams] as/McpContent])

(defn handle-logout
  "Clear cached + on-disk credentials. Idempotent.
   Without :profile, wipes :claudeAiOauth from the active profile.
   With :profile, wipes that named profile only."
  [{:keys [profile]}]
  (let [store (if profile
                (profile/store-for-profile profile)
                (profile/active-store))
        res   (cs/wipe! store)]
    (if (r/ok? res)
      (mcp-edn {:status :logged-out :profile (or profile (profile/read-active-profile))})
      (mcp-error :auth/logout-failed (dissoc res :error)))))

(m/=> handle-logout [:=> [:cat ToolParams] as/McpContent])

(defn ^:private creds->status-map
  [profile-name token creds]
  {:profile                 profile-name
   :authenticated?          (boolean token)
   :access-token-prefix     (when token (str (subs token 0 (min 8 (count token))) "..."))
   :expires-at              (:expiresAt creds)
   :expires-in-ms           (when-let [e (:expiresAt creds)]
                              (- e (System/currentTimeMillis)))
   :scopes                  (:scopes creds)
   :subscription-type       (:subscriptionType creds)
   :rate-limit-tier         (:rateLimitTier creds)
   :has-extra-usage-enabled (:hasExtraUsageEnabled creds)
   :credentials-path        (profile/profile-path profile-name)})

(m/=> creds->status-map
  [:=> [:cat :string [:maybe :string] [:maybe :map]]
   [:map
    [:profile :string]
    [:authenticated? :boolean]
    [:access-token-prefix [:maybe :string]]
    [:expires-at :any]
    [:expires-in-ms [:maybe :int]]
    [:scopes :any]
    [:subscription-type :any]
    [:rate-limit-tier :any]
    [:has-extra-usage-enabled :any]
    [:credentials-path :string]]])

(defn handle-status
  "Report whether a usable token is currently cached / on disk.
   Without :profile, reports the active profile. With :profile, reports
   that named profile. Pure inspection — no refresh triggered."
  [{:keys [profile]}]
  (let [p     (or profile (profile/read-active-profile))
        token (oauth/get-access-token p)
        creds (oauth/read-credentials p)]
    (mcp-edn (creds->status-map p token creds))))

(m/=> handle-status [:=> [:cat ToolParams] as/McpContent])

(defn handle-flows
  "List the registered OAuth flows from the well-known registry."
  [_params]
  (mcp-edn
   {:default wk/default-flow
    :flows (into {}
                 (for [[k cfg] wk/flows]
                   [k (select-keys cfg [:authorize-url :description])]))}))

(m/=> handle-flows [:=> [:cat :any] as/McpContent])

(defn handle-refresh
  "Force-refresh the active (or named) profile's token now, regardless
   of expiry. Use after a 429 or before a long-running task."
  [{:keys [profile]}]
  (let [p     (or profile (profile/read-active-profile))
        token (oauth/force-refresh! p)]
    (if token
      (let [creds (oauth/read-credentials p)]
        (mcp-edn (assoc (creds->status-map p token creds) :refreshed? true)))
      (mcp-error :auth/refresh-failed
                 {:profile p
                  :hint "No refresh-token in cache, or token endpoint rejected the request."}))))

(m/=> handle-refresh [:=> [:cat ToolParams] as/McpContent])

(defn handle-whoami
  "Rich account summary for the active (or named) profile.
   Reads credential store only — does NOT call /api/oauth/profile
   (that lives in FIX-4). Surfaces every persisted profile field."
  [{:keys [profile]}]
  (let [p     (or profile (profile/read-active-profile))
        token (oauth/get-access-token p)
        creds (oauth/read-credentials p)]
    (mcp-edn
     (merge (creds->status-map p token creds)
            {:has-extra-usage-enabled (:hasExtraUsageEnabled creds)
             :rate-limit-tier         (:rateLimitTier creds)
             :active?                 (= p (profile/read-active-profile))}))))

(m/=> handle-whoami [:=> [:cat ToolParams] as/McpContent])

(defn handle-accounts-list
  "Enumerate every known profile with a redacted summary."
  [_params]
  (mcp-edn {:active   (profile/read-active-profile)
            :profiles (profile/list-profiles)}))

(m/=> handle-accounts-list [:=> [:cat :any] as/McpContent])

(defn handle-switch
  "Change the active profile. Persists to ~/.config/hive-agent/active-account.
   Subsequent LLM calls without :profile param will use this account."
  [{:keys [profile]}]
  (cond
    (str/blank? profile)
    (mcp-error :auth/missing-profile {:hint "Pass :profile <name>."})

    :else
    (let [res (profile/set-active-profile! profile)]
      (if (r/ok? res)
        (mcp-edn (assoc (:ok res) :status :switched))
        (mcp-error :auth/switch-failed (dissoc res :error))))))

(m/=> handle-switch [:=> [:cat ToolParams] as/McpContent])

(defn handle-forget
  "Delete a named profile from disk + clear its memoized store.
   Refuses to forget the 'default' profile — use logout for that."
  [{:keys [profile]}]
  (cond
    (str/blank? profile)
    (mcp-error :auth/missing-profile {:hint "Pass :profile <name>."})

    :else
    (let [res (profile/forget-profile! profile)]
      (if (r/ok? res)
        (mcp-edn (assoc (:ok res) :status :forgotten))
        (mcp-error :auth/forget-failed (dissoc res :error))))))

(m/=> handle-forget [:=> [:cat ToolParams] as/McpContent])

(defn handle-invalidate
  "Drop the in-memory token cache for the active (or named) profile.
   Disk credentials are preserved. Forces a fresh read on next call —
   useful for testing the refresh path."
  [{:keys [profile]}]
  (let [p (or profile (profile/read-active-profile))]
    (oauth/clear-cache! p)
    (profile/invalidate-cache! p)
    (mcp-edn {:status :invalidated :profile p})))

(m/=> handle-invalidate [:=> [:cat ToolParams] as/McpContent])

;; =============================================================================
;; Dispatch
;; =============================================================================

(def ^:private command-handlers
  ;; Var refs (not raw fn values) so `with-redefs` on a handler var
  ;; in tests is honored at dispatch time. Vars are invokable; calling
  ;; #'foo with args is equivalent to (foo ...) but goes through the
  ;; current var binding rather than the fn captured at def time.
  {"login"          #'handle-login
   "logout"         #'handle-logout
   "status"         #'handle-status
   "flows"          #'handle-flows
   "refresh"        #'handle-refresh
   "whoami"         #'handle-whoami
   "accounts-list"  #'handle-accounts-list
   "switch"         #'handle-switch
   "forget"         #'handle-forget
   "invalidate"     #'handle-invalidate})

(defn handle-auth
  "Top-level dispatcher. Routes on :command and degrades gracefully
   if anything throws — no exception ever leaves this fn."
  [{:keys [command] :as params}]
  (try
    (if-let [h (get command-handlers command)]
      (h params)
      (mcp-error :auth/unknown-command
                 {:command command
                  :available (vec (sort (keys command-handlers)))}))
    (catch Throwable t
      (mcp-error :auth/exception
                 {:message (.getMessage t)
                  :class   (-> t class .getName)}))))

(m/=> handle-auth [:=> [:cat [:maybe :map]] as/McpContent])

;; =============================================================================
;; Tool definition
;; =============================================================================

(def tool-def
  {:name "auth"
   :description (str "Anthropic OAuth login + credential management for hive-agent. "
                     "Commands:\n"
                     "  login          — Run PKCE auth-code flow. Spawns a browser on the JVM host, "
                     "binds a loopback callback, exchanges the code for tokens, persists to the "
                     "active profile (default: ~/.claude/.credentials.json). Pass :as <name> to "
                     "store under a named profile slot. Blocks up to :timeout_ms (default 120000).\n"
                     "  logout         — Wipe :claudeAiOauth from the active (or named) profile.\n"
                     "  status         — Report authentication state for the active (or named) profile.\n"
                     "  flows          — List the registered OAuth flow keys.\n"
                     "  refresh        — Force-refresh the access token now, regardless of expiry.\n"
                     "  whoami         — Rich account summary (subscription type, rate-limit tier, etc).\n"
                     "  accounts-list  — Enumerate every known profile with a redacted summary.\n"
                     "  switch         — Change the active profile (persists to active-account file).\n"
                     "  forget         — Delete a named profile from disk (refuses 'default').\n"
                     "  invalidate     — Drop the in-memory token cache; force fresh disk read.\n\n"
                     "Profile resolution for commands taking :profile: explicit param > CLAUDE_PROFILE "
                     "env var > ~/.config/hive-agent/active-account > \"default\".\n\n"
                     "Pluggable flows: " (str/join ", " (map name (keys wk/flows)))
                     " — pass via :flow.")
   :inputSchema {:type "object"
                 :properties
                 {"command"
                  {:type "string"
                   :enum (vec (sort (keys command-handlers)))
                   :description "Operation to perform."}

                  "flow"
                  {:type "string"
                   :enum (mapv name (keys wk/flows))
                   :description "[login] OAuth flow to run. Default: claude-ai."}

                  "timeout_ms"
                  {:type "integer"
                   :description "[login] Max ms to wait for browser callback. Default: 120000."}

                  "authorize_url"
                  {:type "string"
                   :description "[login] Override the flow's authorize URL. Rarely needed."}

                  "client_id"
                  {:type "string"
                   :description "[login] Override the flow's client-id. Rarely needed."}

                  "as"
                  {:type "string"
                   :description "[login] Profile slot to store under. Default: active profile. Use to log a second account in without disturbing 'default'."}

                  "profile"
                  {:type "string"
                   :description "[logout/status/refresh/whoami/switch/forget/invalidate] Target profile name. Default for read ops: active profile. Required for switch and forget."}}
                 :required ["command"]}
   :handler handle-auth})

;; =============================================================================
;; Installation
;; =============================================================================

(defn install!
  "Register the `auth` tool with hive-mcp's extensions registry.
   Idempotent — re-registering with the same :name overwrites
   (last-write-wins per registry semantics).

   Called from hive-agent.init's manifest :bridges section. Falls back
   to a warn log if hive-mcp is absent from the classpath."
  []
  (try
    (let [register! (requiring-resolve 'hive-mcp.extensions.registry/register-tool!)]
      (if register!
        (do (register! tool-def)
            (println "[hive-agent] Registered MCP tool: auth"))
        (println "[hive-agent WARN] hive-mcp.extensions.registry/register-tool! not resolvable — auth tool NOT registered")))
    (catch Throwable t
      (println "[hive-agent WARN] auth tool registration failed:" (.getMessage t)))))

(m/=> install! [:=> [:cat] :nil])
