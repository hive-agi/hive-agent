;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.browser
  "Browser opener — Layer 2 of the OAuth stack.

   ISP-narrow protocol: one operation, `open!`. Tests inject a stub;
   production binds `ShellBrowserOpener` which detects the platform
   and shells out to xdg-open (Linux) / open (macOS) / start (Windows).

   Why a protocol for one method? Because every test in the auth-flow
   layers above MUST NOT actually launch a browser. Without a seam
   here, every test would either skip the open step (incomplete
   coverage) or open a real browser (un-runnable in CI). One protocol
   = one mockable seam.

   Why NOT java.awt.Desktop: it is not available in headless JVMs and
   pulls in the AWT toolkit, which is GraalVM-native-image hostile.
   Shell commands are universally available where the user is logged
   in to a desktop session."
  (:require [clojure.java.shell :as sh]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import [java.io PrintStream]))

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol IBrowserOpener
  (open! [this url]
    "Open `url` in the user's default browser. Returns hive-dsl.result.

     Ok value = the URL passed in (for piping convenience).
     Err category = :browser/launch-failed with details map.

     Implementations MUST be tolerant of headless environments; the
     ShellBrowserOpener falls back to printing the URL with an
     instruction so the user can copy-paste it manually."))

;; =============================================================================
;; Platform detection
;; =============================================================================

(defn ^:private os-name ^String []
  (-> (System/getProperty "os.name") str clojure.string/lower-case))

(m/=> os-name [:=> [:cat] :string])

(defn ^:private platform
  "Return :linux | :macos | :windows | :unknown."
  []
  (let [os (os-name)]
    (cond
      (.contains os "linux")          :linux
      (.contains os "mac")            :macos
      (.contains os "darwin")         :macos
      (.contains os "windows")        :windows
      :else                           :unknown)))

(def Platform
  "The desktop platforms the opener knows a command for, or :unknown."
  [:enum :linux :macos :windows :unknown])

(m/=> platform [:=> [:cat] Platform])

(defn ^:private platform-command
  "Command vector for opening URLs on this platform, or nil if unknown.

   `start` on Windows must go through cmd.exe with an empty title arg
   (`\"\"`) — otherwise URLs containing spaces are misparsed."
  [plat url]
  (case plat
    :linux   ["xdg-open" url]
    :macos   ["open" url]
    :windows ["cmd.exe" "/c" "start" "" url]
    nil))

(m/=> platform-command
  [:=> [:cat :any :string] [:maybe [:vector {:min 2} :string]]])

;; =============================================================================
;; Fallback printer — last-resort manual copy-paste path
;; =============================================================================

(defn ^:private print-manual-instruction!
  "Print URL + instruction to stderr. Used when no platform shell
   command is available. We deliberately use stderr so output is not
   swallowed by stdout pipelines (e.g. when login! is called from a
   wrapper script)."
  [^String url]
  (let [^PrintStream err System/err]
    (.println err "")
    (.println err "[hive-agent OAuth] Open this URL in your browser:")
    (.println err (str "  " url))
    (.println err "")))

(m/=> print-manual-instruction! [:=> [:cat :string] :nil])

;; =============================================================================
;; ShellBrowserOpener — production default
;; =============================================================================

(defrecord ShellBrowserOpener []
  IBrowserOpener
  (open! [_ url]
    (let [plat (platform)
          cmd  (platform-command plat url)]
      (if (nil? cmd)
        (do (print-manual-instruction! url)
            (r/ok url))
        (r/try-effect*
         :browser/launch-failed
         (let [{:keys [exit err]} (apply sh/sh cmd)]
           (if (zero? exit)
             url
             (do (print-manual-instruction! url)
                 (throw (ex-info "browser command exited non-zero"
                                 {:cmd cmd :exit exit :err err}))))))))))

;; =============================================================================
;; StubBrowserOpener — test seam
;; =============================================================================

(defrecord StubBrowserOpener [open-log]
  IBrowserOpener
  (open! [_ url]
    (swap! open-log conj url)
    (r/ok url)))

;; =============================================================================
;; Constructors
;; =============================================================================

(defn default-browser
  "Production browser opener — shells out per platform."
  []
  (->ShellBrowserOpener))

(defn stub-browser
  "Test-only opener. Returns the record + the open-log atom you can
   inspect. Usage:

     (let [b (stub-browser)]
       (open! b \"https://...\")
       @(:open-log b))  ;; => [\"https://...\"]"
  []
  (->StubBrowserOpener (atom [])))

(def Browser
  "An IBrowserOpener implementation."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (->StubBrowserOpener (atom [])))}
   #(satisfies? IBrowserOpener %)])

(m/=> default-browser [:=> [:cat] Browser])

(m/=> stub-browser
  [:=> [:cat] [:and Browser [:map [:open-log [:fn {:gen/schema :nil :gen/fmap (fn [_] (atom []))}
                                             #(instance? clojure.lang.IAtom %)]]]]])
