(ns hive-agent.runtime.subscriptions
  "Operator configuration for native subscription controls. No credential values."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-agent.runtime.archive :as archive]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.rpc-driver :as rpc-driver]
            [hive-agent.runtime.kimi-driver :as kimi-driver]
            [hive-agent.runtime.codex-driver :as codex-driver]
            [hive-agent.runtime.claude-driver :as claude-driver]
            [hive-agent.runtime.kimi :as kimi]
            [hive-agent.runtime.codex :as codex]
            [hive-agent.runtime.claude :as claude]
            [hive-agent.run-tools.scope :as run-tools-scope]
            [hive-agent.runtime.workspace :as ws]
            [hive-agent.runtime.registry :as registry]
            [hive-agent.runtime.preflight :as preflight]
            [taoensso.timbre :as log]))

(defn configuration [config]
  (if (contains? config :agent/subscriptions)
    (:agent/subscriptions config)
    (let [path (or (System/getenv "HIVE_AGENT_SUBSCRIPTIONS")
                   (str (System/getProperty "user.home") "/.config/hive-agent/subscriptions.edn"))
          file (io/file path)]
      (when (.isFile file)
        (when (> (.length file) 65536)
          (throw (ex-info "Subscription configuration too large." {})))
        (edn/read-string (slurp file))))))

(defn- validate-provider! [provider paths exists?]
  (let [{:keys [required-paths optional-paths launch-plan]} (registry/subscription provider)
        declared (apply disj (set (keys paths))
                        :workspace-mode :region :hive-tools optional-paths)]
    (when-not (= required-paths declared)
      (throw (ex-info "Invalid provider paths."
                      {:provider provider :required required-paths :declared declared})))
    (ws/mode paths)
    (run-tools-scope/resolve-scope paths)
    (preflight/require-paths! provider paths exists?)
    (launch-plan paths)))

(defn- provider-available?
  "True when PROVIDER's spec is available for PATHS: a spec without :available?
   is always available (every provider but Hermes), one WITH it (Hermes: the
   `hermes` binary must be an executable file) is consulted."
  [provider paths]
  (let [spec (registry/subscription provider)]
    (or (nil? (:available? spec))
        ((:available? spec) paths))))

(defn- configured-providers
  "The configured providers that are AVAILABLE on this image, with one log
   line per skipped one. An unavailable provider (Hermes with no `hermes`
   binary) neither validates nor aborts the others."
  [provider-map]
  (let [available (into {} (filter (fn [[provider paths]]
                                     (provider-available? provider paths)))
                        provider-map)]
    (doseq [provider (keys provider-map)]
      (when-not (contains? available provider)
        (log/warn {:event :runtime/provider-unavailable
                   :provider provider
                   :message (str "Subscription " provider
                                 " is configured but its runtime is unavailable on this image; skipped.")})))
    available))

(defn- valid-settings? [settings]
  (and (= #{:archive-directory :providers} (set (keys settings)))
       (string? (:archive-directory settings))
       (map? (:providers settings))
       (seq (:providers settings))
       (every? registry/registered? (keys (:providers settings)))))

(defn- adapter-of
  "The [provider native-control] pair for one available PROVIDER over the
   shared ports CTX ({:store-factory :checkpoint :exists?})."
  [provider paths {:keys [store-factory checkpoint exists?]}]
  [provider
   (native/control
     provider
     ((:driver (registry/subscription provider)) provider paths)
     store-factory checkpoint
     (preflight/submit-check provider paths exists?))])

(defn runtime-ports
  "Native run-control ports for the operator's subscription `settings`.
   `exists?` is the filesystem port (path string -> boolean); every configured
   path must exist at boot, and is re-checked on every submit, so a deleted
   workspace is refused as :runtime/missing-path naming the path rather than
   failing inside the sandbox. A provider whose runtime is unavailable on this
   image (Hermes with no `hermes` binary) is SKIPPED with one log line and
   does not abort the other providers."
  ([settings] (runtime-ports settings preflight/filesystem-exists?))
  ([settings exists?]
   (when settings
     (when-not (valid-settings? settings)
       (throw (ex-info "Invalid subscription configuration."
                       {:registered (vec (sort (registry/registered)))})))
     (let [providers (configured-providers (:providers settings))]
       ;; Validate all launch policies before creating any archive directory.
       (doseq [[provider paths] providers]
         (validate-provider! provider paths exists?))
       (let [{:keys [store-factory reader checkpoint]} (archive/ports (:archive-directory settings))
             ctx {:store-factory store-factory :checkpoint checkpoint :exists? exists?}]
         {:agent/transcript-reader reader
          :agent/run-adapters
          (into {} (map (fn [[provider paths]]
                          (adapter-of provider paths ctx)))
                providers)})))))

(defn configured-runtime [config]
  (let [injected (:runtime/ports config)]
    (if (contains? injected :agent/run-adapters)
      {:ports injected}
      (when-let [settings (configuration config)]
        (let [ports (runtime-ports settings)]
          {:ports (merge injected ports)
           :stop! (fn []
                    (mapv #(native/stop-all! % 30000)
                          (vals (:agent/run-adapters ports))))})))))
