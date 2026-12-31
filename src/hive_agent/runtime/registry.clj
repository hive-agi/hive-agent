;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.runtime.registry
  "Open registry of subscription runtimes.

   Subscriptions are an OPEN set: a fourth one must be addable without editing
   any namespace that already exists. Registration is a defmethod, so an addon
   can contribute one from outside this repo.

   A spec carries everything runtime-ports needs to admit and launch a
   subscription:
     :required-paths  the exact path keys its config must declare
     :launch-plan     (fn [paths] plan)          validated before any launch
     :driver          (fn [provider paths] d)    the native run driver"
  (:require [hive-agent.runtime.claude :as claude]
            [hive-agent.runtime.claude-driver :as claude-driver]
            [hive-agent.runtime.codex :as codex]
            [hive-agent.runtime.codex-driver :as codex-driver]
            [hive-agent.runtime.kimi :as kimi]
            [hive-agent.runtime.kimi-driver :as kimi-driver]
            [hive-agent.runtime.rpc-driver :as rpc-driver]
            [hive-agent.runtime.workspace :as ws]
            [taoensso.timbre :as log]))

(def probe-session-id
  "Session id used only to validate a claude launch plan at mount time."
  "00000000-0000-4000-8000-000000000001")

(defmulti subscription
  "Launch policy for a subscription provider. Extend with defmethod."
  identity)

(defmethod subscription :default [provider]
  (throw (ex-info "Unregistered subscription provider."
                  {:provider provider :error :subscription/unregistered})))

(defn registered
  "Every provider keyword that currently has a registration."
  []
  (disj (set (keys (methods subscription))) :default))

(defn registered?
  [provider]
  (contains? (registered) provider))

(defmethod subscription :claude [_]
  {:required-paths #{:binary :profile :workspace :home :claude-home}
   :launch-plan    (fn [paths] (claude/launch-plan (assoc paths :session-id probe-session-id)))
   :driver         (fn [_provider paths] (claude-driver/driver (claude-driver/->NativeSessions paths)))})

(defmethod subscription :codex [_]
  {:required-paths #{:binary :profile :workspace :home :codex-home}
   :launch-plan    codex/launch-plan
   :driver         (fn [provider paths]
                     (codex-driver/driver (rpc-driver/->NativeRuntime provider paths)
                                          (ws/mode paths)))})

(defn agy-namespaces
  "[agy agy-driver] resolved lazily, or nil when propolis.acp.v1.schema is not
   on the classpath (propolis < 0.1.3). Resolving them LAZILY keeps a missing
   propolis schema from taking registry and rpc-driver down with agy: a hot
   reload on an image that still carries the old propolis then disables only
   agy, leaving the Kimi, Codex and Claude runtimes intact. One clear line is
   logged the first time agy is asked for."
  []
  (try
    (require 'hive-agent.runtime.agy 'hive-agent.runtime.agy-driver)
    [(find-ns 'hive-agent.runtime.agy) (find-ns 'hive-agent.runtime.agy-driver)]
    (catch Throwable e
      (log/warn {:event :runtime/agy-unavailable
                 :reason :propolis-acp-schema-missing
                 :message (str "agy runtime disabled: propolis.acp.v1.schema is not on the classpath "
                               "(needs propolis 0.1.3) - " (ex-message e))})
      nil)))

(defmethod subscription :agy [_]
  ;; Antigravity CLI over ACP. :state is the CLI's own state root (the host's
  ;; ~/.gemini), :bus the DBus session-bus socket its keyring answers on.
  ;; Optional :permit names the ACP tool kinds a permission request may be
  ;; allowed for (agy/permit). A missing propolis schema disables only agy.
  (if-let [[agy-ns agy-driver-ns] (agy-namespaces)]
    {:required-paths #{:binary :state :workspace :home :bus}
     :optional-paths #{:permit}
     :launch-plan    (ns-resolve agy-ns 'launch-plan)
     :driver         (fn [provider paths]
                       ((ns-resolve agy-driver-ns 'paths-driver)
                        (rpc-driver/->NativeRuntime provider paths) paths))}
    (throw (ex-info "Antigravity runtime unavailable: propolis.acp.v1.schema is not on the classpath (needs propolis 0.1.3)."
                    {:error :runtime/agy-unavailable :provider :agy}))))

(defmethod subscription :kimi [_]
  {:required-paths #{:binary :profile :workspace :home :oauth :credentials}
   :launch-plan    (comp kimi/launch-plan kimi/verify-profile!)
   :driver         (fn [provider paths]
                     (kimi-driver/paths-driver (rpc-driver/->NativeRuntime provider paths) paths))})

(defn hermes-namespaces
  "[hermes hermes-driver] resolved LAZILY, or nil when the Hermes runtime cannot
   be loaded on this image. Resolving it lazily keeps a missing propolis ACP
   schema (or any load failure) from taking registry and rpc-driver down with
   hermes: a hot reload on an image that still carries an old propolis then
   disables only the Hermes runtime, leaving Kimi, Codex, Claude and agy
   intact. One clear line is logged the first time hermes is asked for."
  []
  (try
    (require 'hive-agent.runtime.hermes 'hive-agent.runtime.hermes-driver)
    [(find-ns 'hive-agent.runtime.hermes) (find-ns 'hive-agent.runtime.hermes-driver)]
    (catch Throwable e
      (log/warn {:event :runtime/hermes-unavailable
                 :reason :hermes-runtime-load-failed
                 :message (str "hermes runtime disabled: hive-agent.runtime.hermes could not be loaded"
                               " (needs propolis.acp.v1.schema) - " (ex-message e))})
      nil)))

(defn executable-file?
  "True when PATH names an existing EXECUTABLE file (the `hermes` binary)."
  [path]
  (boolean
    (and (string? path)
         (let [f (java.io.File. ^String path)]
           (and (.isFile f) (.canExecute f))))))

(defn hermes-available?
  "True when the Hermes runtime can actually run on this image.

   With PATHS: the namespaces must load AND (:binary paths) must be an
   existing executable file — a missing `hermes` binary disables only this
   provider (subscriptions/runtime-ports skips an unavailable provider), so a
   :providers map that also names kimi/codex/agy still boots.

   Without PATHS: only the namespace check (the runtime resolves)."
  ([] (boolean (seq (hermes-namespaces))))
  ([paths]
   (boolean (and (seq (hermes-namespaces))
                 (executable-file? (:binary paths))))))

(defmethod subscription :hermes [_]
  ;; Hermes Agent over ACP (`hermes acp`). :state is the operator's Hermes
  ;; home (the host's ~/.hermes) whose credential files are bound read-only
  ;; into a fresh per-run HERMES_HOME; the workspace honours :workspace-mode.
  (if-let [[hermes-ns hermes-driver-ns] (hermes-namespaces)]
    {:required-paths #{:binary :state :workspace :home}
     ;; :hermes-home is per-run (start! allocates one); never operator config.
     :optional-paths #{:hermes-home}
     ;; A missing `hermes` binary (or a non-executable path) disables ONLY
     ;; this provider instead of aborting runtime-ports for every provider.
     :available?     hermes-available?
     :launch-plan    (ns-resolve hermes-ns 'launch-plan)
     :driver         (fn [provider paths]
                       ((ns-resolve hermes-driver-ns 'paths-driver)
                        (rpc-driver/->NativeRuntime provider paths) paths))}
    (throw (ex-info "Hermes runtime unavailable: hive-agent.runtime.hermes could not be loaded."
                    {:error :runtime/hermes-unavailable :provider :hermes}))))
