;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.llm.kimi.identity
  "Kimi Code CLI client identity, as request headers. PURE: no IO.

   The Kimi Code API authorises an OAuth token only for the client that owns
   it, so a request has to present itself the way the native CLI does
   (`createKimiDefaultHeaders` in kimi-code-cli): a User-Agent of
   `kimi-code-cli/<version>` plus the X-Msh-* device headers. Without them a
   valid token is answered 401.

   The host facts these headers are built from (device id, hostname, OS) are
   read at the boundary, `hive-agent.llm.kimi.host`; this namespace only shapes
   them."
  (:require [clojure.string :as str]))

(def product
  "User-Agent product token the CLI sends (CLI_USER_AGENT_PRODUCT)."
  "kimi-code-cli")

(def platform
  "X-Msh-Platform the CLI sends (KIMI_CODE_PLATFORM)."
  "kimi_code_cli")

(def default-version
  "CLI version presented when the operator configures none. The ONE place the
   default lives; override with :client-version in the :kimi subscription."
  "2.1.1")

(defn ascii-header
  "VALUE with every character outside printable ASCII removed, trimmed.
   nil when nothing is left, so a blank fact drops its header."
  [value]
  (let [cleaned (some-> value str (str/replace #"[^\x20-\x7E]" "") str/trim)]
    (when (seq cleaned) cleaned)))

(def ^:private node-arch
  "JVM os.arch spelled the way Node's os.arch() spells it, as the CLI does."
  {"amd64" "x64" "x86_64" "x64" "aarch64" "arm64" "x86" "ia32" "i386" "ia32"})

(defn device-model
  "The CLI's device model string: `<os> <release> <arch>`, with macOS and
   Windows named the way the CLI names them."
  [{:keys [os-name os-version os-arch]}]
  (let [arch (get node-arch os-arch os-arch)
        os (cond
             (and os-name (str/starts-with? os-name "Mac")) "macOS"
             (and os-name (str/starts-with? os-name "Windows")) "Windows"
             :else os-name)]
    (ascii-header (str/join " " (remove str/blank? [os os-version arch])))))

(defn client-headers
  "Request headers identifying this client as the Kimi Code CLI, from host
   FACTS {:version :device-id :hostname :os-name :os-version :os-arch}.
   Every value is ASCII; a blank fact drops its header. A blank version falls
   back to `default-version`."
  [{:keys [version device-id hostname os-version] :as facts}]
  (let [version (or (ascii-header version) default-version)]
    (into {}
          (keep (fn [[k v]] (when-let [v (ascii-header v)] [k v])))
          [["User-Agent" (str product "/" version)]
           ["X-Msh-Platform" platform]
           ["X-Msh-Version" version]
           ["X-Msh-Device-Name" hostname]
           ["X-Msh-Device-Model" (device-model facts)]
           ["X-Msh-Os-Version" os-version]
           ["X-Msh-Device-Id" device-id]])))
