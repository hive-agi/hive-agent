(ns hive-agent.runtime.kimi
  "Kimi ACP launch isolation. OAuth files remain owned by the native CLI."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.runtime.process :as process]
            [hive-agent.runtime.workspace :as ws]
            [hive-providers.oauth.vendor :as vendor])
  (:import [java.nio.file Files Path]
           [java.nio.file.attribute PosixFilePermissions]))

(def regions
  "Kimi Code deployments. A login is bound to one; its credential slot follows."
  vendor/kimi-regions)

(def default-region :mainland-cn)

(defn region
  "The operator-declared region of a subscription. Unknown regions are refused."
  [paths]
  (let [r (get paths :region default-region)]
    (when-not (contains? regions r)
      (throw (ex-info "Unknown Kimi region." {:error :runtime/invalid-region :region r})))
    r))

(defn oauth-key
  "Credential slot the Kimi Code CLI reads for REGION: the shared default slot
   for the mainland endpoints, else a slot scoped by the endpoint pair."
  [region]
  (str "oauth/" (vendor/kimi-slot region)))

(defn render-profile
  "Profile TOML for MODE bound to REGION's endpoints and credential slot."
  [template region]
  (let [{:keys [oauth-host base-url]} (regions region)
        base-line "base_url = \"https://api.kimi.com/coding/v1\""
        key-line  "key = \"oauth/kimi-code\""]
    (when-not (and (str/includes? template base-line) (str/includes? template key-line))
      (throw (ex-info "Kimi profile template drifted." {:error :runtime/profile-template})))
    (-> template
        (str/replace base-line (str "base_url = \"" base-url "\""))
        (str/replace key-line (cond-> (str "key = \"" (oauth-key region) "\"")
                                (not= region :mainland-cn)
                                (str "\noauth_host = \"" oauth-host "\""))))))

(defn verify-profile!
  "PATHS when the profile's credential slot is its region's, else throw."
  [{:keys [profile] :as paths}]
  (let [r (region paths)
        file (io/file profile "config.toml")
        expected (str "key = \"" (oauth-key r) "\"")]
    (when-not (and (.isFile file) (str/includes? (slurp file) expected))
      (throw (ex-info "Kimi profile credential slot does not match its region."
                      {:error :runtime/kimi-profile-region :region r
                       :expected-key (oauth-key r)})))
    paths))

(defn launch-plan
  "Operator-only paths. No remote argv, environment, profile, or workspace overrides.
   :workspace-mode is operator configuration too, so a run cannot widen it.
   The profile is shared across runs; its cache directory is a per-run tmpfs."
  [{:keys [binary profile oauth credentials workspace home] :as paths}]
  (doseq [path [binary profile oauth credentials workspace home]]
    (when-not (and (string? path) (.isAbsolute (io/file path)))
      (throw (ex-info "Absolute launch paths required." {:error :runtime/invalid-path}))))
  {:argv ["/usr/bin/bwrap"
          "--ro-bind" "/" "/"
          "--tmpfs" "/home" "--tmpfs" "/root" "--tmpfs" "/tmp"
          "--dir" home
          "--bind" profile "/tmp/hive-runtime"
          "--tmpfs" "/tmp/hive-runtime/cache"
          "--ro-bind" binary "/tmp/hive-runtime/kimi"
          "--bind" oauth "/tmp/hive-runtime/oauth"
          "--bind" credentials "/tmp/hive-runtime/credentials"
          (ws/bind-flag (ws/mode paths)) workspace "/tmp/hive-workspace"
          "--proc" "/proc" "--dev" "/dev"
          "--unshare-pid" "--unshare-ipc" "--unshare-uts"
          "--die-with-parent" "--new-session"
          "--setenv" "KIMI_CODE_HOME" "/tmp/hive-runtime"
          "--setenv" "KIMI_DISABLE_TELEMETRY" "1"
          "--chdir" "/tmp/hive-workspace"
          "/tmp/hive-runtime/kimi" "acp"]
   :environment-keys ["HOME" "PATH" "LANG" "LC_ALL"]
   :transport :stdio})

(defn profile-resource
  "The reviewed profile resource a mode runs under.

   The tool list inside it is the FOURTH gate on a run's write access, after
   the workspace bind, the session sandbox and the answer to a permission
   request. A read-only profile enabling only Read produces an agent that
   reports it has no write tool and stops, which reads like a model refusal and
   is really configuration."
  [mode]
  (if (ws/writable? mode)
    "subscription/kimi-config-write.toml"
    "subscription/kimi-config.toml"))

(defn prepare-profile!
  "Create private runtime state from a credential-free, reviewed config resource."
  ([] (prepare-profile! ws/default-mode))
  ([mode] (prepare-profile! mode default-region))
  ([mode region]
   (let [permissions (PosixFilePermissions/asFileAttribute
                       (PosixFilePermissions/fromString "rwx------"))
         directory (Files/createTempDirectory "hive-kimi-"
                                              (into-array java.nio.file.attribute.FileAttribute
                                                          [permissions]))
         resource (or (io/resource (profile-resource mode))
                      (throw (ex-info "Kimi profile resource missing." {})))]
     (spit (str directory "/config.toml") (render-profile (slurp resource) region))
     (spit (str directory "/mcp.json") "{\"mcpServers\":{}}")
     (spit (str directory "/tui.toml") "[upgrade]\nauto_install = false\n")
     (str directory))))

(defn start!
  "Launch a reviewed profile through an injected process port.
   No fallback if namespace isolation fails."
  ([paths callbacks] (start! (process/->JdkProcessLauncher) paths callbacks))
  ([launcher paths callbacks]
   (process/connect-owned! launcher (launch-plan (verify-profile! paths)) callbacks)))
