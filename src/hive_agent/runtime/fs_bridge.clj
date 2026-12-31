(ns hive-agent.runtime.fs-bridge
  "Client-side filesystem for a subscription run, confined to its workspace.

   ACP puts the client in charge of the agent's file access: the agent asks,
   the client performs. The read-only posture advertises fs and refuses every
   request, which is coherent. A write-granted run has to actually SERVE them,
   and this namespace is that service.

   Two strata, deliberately split:

   - PURE. `resolve-path` maps a path in the AGENT's namespace onto a host path
     and answers nil for anything outside the workspace. The agent sees its
     workspace at a mount point (`/tmp/hive-workspace`) that does not exist in
     the host process, so every request needs translating before it can be
     served, and translation is exactly where confinement belongs. Traversal,
     absolute escapes and near-miss prefixes are rejected here, with no disk
     access, so the rule is testable without a filesystem.

   - EFFECTFUL. `read-text` / `write-text` perform the confined operation and
     return ACP-shaped replies. They refuse anything `resolve-path` refused.

   The confinement is a second lock, not the only one: the run is already inside
   a bwrap sandbox whose only writable bind is that workspace. This keeps the
   client from being the hole in it."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [propolis.acp.v1.methods :as methods]
            [propolis.core.errors :as errors]
            [propolis.core.jsonrpc :as jsonrpc]))

(defn- refusal
  "Reply body carrying one JSON-RPC error, its code from the propolis table."
  [kw message]
  {:error (jsonrpc/error-object (errors/code-of kw) message)})

(def mount-point
  "Where a sandboxed run sees its workspace. Fixed by the launch plans."
  "/tmp/hive-workspace")

(defn- normalize
  "Collapse . and .. lexically, without touching disk. Returns nil when the
   path climbs above its own root, which is the traversal case."
  [^String path]
  (reduce (fn [acc segment]
            (cond
              (nil? acc) nil
              (or (= "" segment) (= "." segment)) acc
              (= ".." segment) (if (seq acc) (pop acc) nil)
              :else (conj acc segment)))
          []
          (str/split path #"/")))

(defn resolve-path
  "Host path for `requested` as the agent named it, or nil when it escapes.

   Accepts a path under the mount point or one relative to it. Anything else,
   including a near-miss prefix like /tmp/hive-workspace-evil, is refused."
  [workspace requested]
  (when (and (string? workspace) (string? requested) (seq requested)
             (not (str/includes? requested "\u0000")))
    (let [under-mount? (or (= requested mount-point)
                           (str/starts-with? requested (str mount-point "/")))
          relative (cond
                     under-mount? (subs requested (min (count requested)
                                                       (inc (count mount-point))))
                     (str/starts-with? requested "/") nil
                     :else requested)]
      (when-let [segments (some-> relative normalize)]
        (let [host (io/file workspace (str/join "/" segments))]
          (.getPath host))))))

(defn read-text
  "Serve one fs/read_text_file. Refuses anything outside the workspace."
  [workspace params]
  (if-let [path (resolve-path workspace (:path params))]
    (let [file (io/file path)]
      (if (.isFile file)
        {:content (slurp file)}
        (refusal :jsonrpc/internal-error "No such file.")))
    (refusal :jsonrpc/invalid-params "Path outside workspace.")))

(defn write-text
  "Serve one fs/write_text_file. Creates parent directories inside the
   workspace; refuses anything outside it."
  [workspace params]
  (if-let [path (resolve-path workspace (:path params))]
    (if (string? (:content params))
      (let [file (io/file path)]
        (io/make-parents file)
        (spit file (:content params))
        {})
      (refusal :jsonrpc/invalid-params "Missing content."))
    (refusal :jsonrpc/invalid-params "Path outside workspace.")))

(def read-methods
  "Spellings seen for the ACP read request: the v1 name, and the camelCase
   spelling some agents send (not a v1 method, kept for compatibility)."
  #{(methods/method-name :fs/read-text-file) "fs/readTextFile"})

(def write-methods
  "Spellings seen for the ACP write request: the v1 name, and the camelCase
   spelling some agents send (not a v1 method, kept for compatibility)."
  #{(methods/method-name :fs/write-text-file) "fs/writeTextFile"})

(defn handle
  "Serve one incoming client request under `mode`, or nil when this namespace
   does not own the method. Returning nil lets the caller keep the denying
   default for everything else."
  [mode workspace {:keys [method params]}]
  (when (= :read-write mode)
    (cond
      (contains? read-methods method) (read-text workspace params)
      (contains? write-methods method) (write-text workspace params)
      :else nil)))
