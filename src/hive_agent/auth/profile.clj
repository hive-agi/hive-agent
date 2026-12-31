;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.profile
  "Multi-account OAuth profile registry.

   Layered above `hive-agent.auth.credential-store`: each named profile
   maps to its own `FileCredentialStore` rooted at a per-profile JSON
   file. The 'default' profile aliases `~/.claude/.credentials.json`
   so Claude Code remains the source-of-truth for the primary account.

   Profile layout:
     default        ↔ ~/.claude/.credentials.json
     <named>        ↔ ~/.config/hive-agent/accounts/<named>.json

   Active profile resolution (callers may override per-call):
     1. Explicit `:profile` in request params
     2. `CLAUDE_PROFILE` environment variable
     3. Contents of `~/.config/hive-agent/active-account` (single line)
     4. Fallback: \"default\"

   Why this exists:
     - Claude.ai max plan caps are per-account. Round-robin between
       two logged-in accounts unlocks concurrent headless lings.
     - Ling waves routing background work to a 'background' profile
       leave the interactive profile fresh for the user.
     - Refreshing one profile's token does not affect another's.

   This ns is pure registry plumbing — it does NOT touch HTTP or
   PKCE. `hive-agent.auth.login/login!` already accepts a `:store`
   override (DI); we simply hand it the per-profile store."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.auth.credential-store :as cs]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute PosixFilePermissions]))

;; =============================================================================
;; Paths
;; =============================================================================

(def default-profile "default")

(defn ^String home-dir []
  (System/getProperty "user.home"))

(m/=> home-dir [:=> [:cat] :string])

(defn ^String config-dir
  "Root dir for hive-agent multi-profile state.
   Honors XDG_CONFIG_HOME, else ~/.config/hive-agent."
  []
  (let [xdg (System/getenv "XDG_CONFIG_HOME")]
    (if (and xdg (seq xdg))
      (str xdg "/hive-agent")
      (str (home-dir) "/.config/hive-agent"))))

(m/=> config-dir [:=> [:cat] :string])

(defn ^String accounts-dir
  "Directory holding named-profile credential JSON files."
  []
  (str (config-dir) "/accounts"))

(m/=> accounts-dir [:=> [:cat] :string])

(defn ^String active-account-file
  "File whose first line names the currently active profile.
   Absence ⇒ default."
  []
  (str (config-dir) "/active-account"))

(m/=> active-account-file [:=> [:cat] :string])

(defn ^String profile-path
  "Disk path for the credentials JSON of the given profile.
   'default' aliases Claude Code's canonical file so claude-code sees
   the same login."
  [profile-name]
  (let [n (or profile-name default-profile)]
    (if (= default-profile n)
      (cs/default-credentials-path)
      (str (accounts-dir) "/" n ".json"))))

(m/=> profile-path [:=> [:cat :any] :string])

;; =============================================================================
;; Filesystem helpers — owner-only perms on every write
;; =============================================================================

(def ^:private owner-rw-perms
  (PosixFilePermissions/fromString "rw-------"))

(def ^:private owner-rwx-perms
  (PosixFilePermissions/fromString "rwx------"))

(defn- ensure-dir!
  "Create a directory with owner-only perms if absent. Idempotent."
  [^String path]
  (let [f (io/file path)]
    (when-not (.exists f)
      (.mkdirs f)
      (try
        (Files/setPosixFilePermissions (.toPath f) owner-rwx-perms)
        (catch Throwable _ nil)))))

(m/=> ensure-dir! [:=> [:cat :string] :any])

(defn- apply-rw-perms!
  "Set rw------- (owner only) on a file. Best-effort — non-POSIX FS no-op."
  [^String path]
  (try
    (Files/setPosixFilePermissions (.toPath (io/file path)) owner-rw-perms)
    (catch Throwable _ nil)))

(m/=> apply-rw-perms! [:=> [:cat :string] :any])

;; =============================================================================
;; Active profile read/write
;; =============================================================================

(defn read-active-profile
  "Return the currently active profile name (string).
   Resolution: CLAUDE_PROFILE env > active-account file > \"default\"."
  []
  (or (some-> (System/getenv "CLAUDE_PROFILE") str/trim not-empty)
      (let [f (io/file (active-account-file))]
        (when (.exists f)
          (-> (slurp f) str/trim not-empty)))
      default-profile))

(m/=> read-active-profile [:=> [:cat] [:string {:min 1}]])

(defn set-active-profile!
  "Persist `name` as the active profile. Creates config dir if needed.
   Returns hive-dsl.result wrapping the path on success."
  [name]
  (try
    (ensure-dir! (config-dir))
    (spit (active-account-file) (str name))
    (apply-rw-perms! (active-account-file))
    (r/ok {:active-profile name :path (active-account-file)})
    (catch Throwable t
      (r/err :profile/set-active-failed {:name name :message (ex-message t)}))))

(m/=> set-active-profile!
  [:=> [:cat :any]
   [:or [:map [:ok [:map [:active-profile :any] [:path :string]]]]
    [:map [:error [:= :profile/set-active-failed]]]]])

;; =============================================================================
;; Profile listing
;; =============================================================================

(defn- creds-file-summary
  "Inspect a credentials file without leaking secrets. Returns map
   {:exists? :expires-at :expired? :subscription-type :scopes-count}.
   Errors collapse to {:exists? false :error ...}."
  [^String path]
  (let [f (io/file path)]
    (if-not (.exists f)
      {:exists? false}
      (try
        (let [raw  (json/read-str (slurp f) :key-fn keyword)
              c    (:claudeAiOauth raw)
              now  (System/currentTimeMillis)
              exp  (:expiresAt c)]
          (cond-> {:exists? true
                   :expires-at exp
                   :expired? (when exp (< exp now))
                   :subscription-type (:subscriptionType c)
                   :scopes-count (count (:scopes c))}
            (:rateLimitTier c)        (assoc :rate-limit-tier (:rateLimitTier c))
            (some? (:hasExtraUsageEnabled c))
              (assoc :has-extra-usage-enabled (:hasExtraUsageEnabled c))))
        (catch Throwable t
          {:exists? true :error (ex-message t)})))))

(def Summary
  "A credentials file described without its secrets. Fields other than
   :exists? are copied from the file, so their type is the file's."
  [:map
   [:exists? :boolean]
   [:expires-at {:optional true} :any]
   [:expired? {:optional true} [:maybe :boolean]]
   [:subscription-type {:optional true} :any]
   [:scopes-count {:optional true} :int]
   [:rate-limit-tier {:optional true} :any]
   [:has-extra-usage-enabled {:optional true} :any]
   [:error {:optional true} [:maybe :string]]])

(m/=> creds-file-summary [:=> [:cat :string] Summary])

(defn list-profiles
  "Enumerate known profiles: 'default' + every <name>.json in
   accounts-dir. Each entry is `{:name str :path str :summary {...}}`.
   Missing accounts-dir is treated as empty (only default returned)."
  []
  (let [active     (read-active-profile)
        default-p  (cs/default-credentials-path)
        ad         (io/file (accounts-dir))
        named-pairs (if (.exists ad)
                      (for [^File f (.listFiles ad)
                            :let [n (.getName f)]
                            :when (str/ends-with? n ".json")]
                        [(subs n 0 (- (count n) 5)) (.getAbsolutePath f)])
                      [])]
    (cons {:name default-profile
           :path default-p
           :active? (= active default-profile)
           :summary (creds-file-summary default-p)}
          (for [[n p] named-pairs]
            {:name n :path p :active? (= active n) :summary (creds-file-summary p)}))))

(m/=> list-profiles
  [:=> [:cat]
   [:sequential [:map [:name :string] [:path :string] [:active? :boolean] [:summary Summary]]]])

;; =============================================================================
;; Store factory — per-profile FileCredentialStore
;; =============================================================================

(defonce ^:private store-cache (atom {}))

(defn store-for-profile
  "Return a FileCredentialStore rooted at the given profile's path.
   Memoized — each profile-name resolves to a single store instance; a
   memoized store left stale by a reload of credential-store is rebuilt."
  [profile-name]
  (let [n (or profile-name default-profile)
        s (get @store-cache n)]
    (if (satisfies? cs/ICredentialStore s)
      s
      (get (swap! store-cache
                  (fn [m]
                    (if (satisfies? cs/ICredentialStore (get m n))
                      m
                      (assoc m n (cs/file-credential-store {:path (profile-path n)})))))
           n))))

(m/=> store-for-profile [:=> [:cat [:maybe :string]] cs/Store])

(defn active-store
  "Return the FileCredentialStore for the currently active profile.
   Callers that need to override per-call should look up via
   `store-for-profile` directly."
  []
  (store-for-profile (read-active-profile)))

(m/=> active-store [:=> [:cat] cs/Store])

(defn invalidate-cache!
  "Drop the memoized store for `profile-name` (or all if nil).
   Useful for tests and after manual file edits."
  ([] (reset! store-cache {}))
  ([profile-name]
   (swap! store-cache dissoc (or profile-name default-profile))))

(m/=> invalidate-cache!
  [:function
   [:=> [:cat] [:map-of :string :any]]
   [:=> [:cat [:maybe :string]] [:map-of :string :any]]])

;; =============================================================================
;; Forget — delete profile from disk
;; =============================================================================

(defn forget-profile!
  "Delete a named profile's credentials file from disk AND clear the
   memoized store. Refuses to delete `default` (would clobber the
   Claude Code canonical file) — use `cs/wipe!` for that.
   Returns hive-dsl.result."
  [name]
  (cond
    (= default-profile name)
    (r/err :profile/refuse-default
           {:hint "Use auth.login/logout! to wipe :claudeAiOauth from ~/.claude/.credentials.json without deleting the file."})

    (str/blank? name)
    (r/err :profile/invalid-name {:name name})

    :else
    (try
      (let [p (profile-path name)
            f (io/file p)]
        (when (.exists f) (.delete f))
        (swap! store-cache dissoc name)
        ;; If forgotten profile was active, fall back to default.
        (when (= name (read-active-profile))
          (set-active-profile! default-profile))
        (r/ok {:forgotten name :path p}))
      (catch Throwable t
        (r/err :profile/forget-failed {:name name :message (ex-message t)})))))

(m/=> forget-profile!
  [:=> [:cat [:maybe :string]]
   [:or [:map [:ok [:map [:forgotten :string] [:path :string]]]]
    [:map [:error [:enum :profile/refuse-default :profile/invalid-name :profile/forget-failed]]]]])
