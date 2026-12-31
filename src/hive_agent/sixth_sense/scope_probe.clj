;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.scope-probe
  "Can this process run a command in a transient systemd user scope with
   --expand-environment=no? One probe, one cache, shared by every caller
   that builds a `systemd-run` argv (hive-agent.sixth-sense.heavy-slot
   /scope-argv): the ling shell tool (hive-agent.tools.shell-scope) and
   `swarm ss heavy` (hive-agent.sixth-sense.mcp-tool).

   systemd-run 254 and later expands $VAR and $$ in the command line it is
   given unless told --expand-environment=no; before 254 the option is
   unknown and systemd-run refuses to start. The probe carries the option,
   so a yes means both: a user scope can be made, and the option is known.

   The probe is `systemd-run --user --scope --quiet --expand-environment=no
   -- true` (exit code only, `probe-timeout-ms`), cached in a capability
   holder; a yes is re-asked after `yes-ttl-ms`, a no after `no-ttl-ms`.

   Whether systemd-run KNOWS --expand-environment=no is a fact about the
   installed binary, not about the bus, so `swarm ss heavy` (which runs
   systemd-run either way) asks it separately: `systemd-run --version`, no
   bus involved, >= `expand-option-since`. A definite answer is cached for
   the process in an option holder; an unreadable version is not cached and
   answers no for that call only. The liveness probe and its TTLs never
   touch that cache, so a bus blip cannot turn expansion back on.

   Pure      `cached-answer`, `parse-systemd-version`, `expand-option-answer`.
   Holder    `capability-holder`, `scope-capable?`, `forget-capability!`;
             `default-capability` is the process holder, probing with
             `systemd-probe`. `option-holder`, `expand-option-known?`;
             `default-expand-option` reads `systemd-version`."
  (:require [malli.core :as m])
  (:import [java.lang ProcessBuilder$Redirect]
           [java.util.concurrent TimeUnit]))

(def probe-argv
  "The capability probe: can this process create a transient user scope with
   the flags a scoped command uses? --expand-environment=no is in it, so a
   systemd-run too old to know it (before 254) answers no and commands run
   plain, rather than every command failing on an unknown option."
  ["systemd-run" "--user" "--scope" "--quiet" "--expand-environment=no" "--" "true"])

(def probe-timeout-ms
  "How long the probe may take before it counts as no."
  5000)

(def yes-ttl-ms
  "A cached yes is re-probed after this long: the user manager can go away."
  600000)

(def no-ttl-ms
  "A cached no is re-probed after this long: a user manager can appear."
  300000)

(def Cache [:maybe [:map [:value :boolean] [:at :int]]])

(def Holder [:map [:probe fn?] [:clock fn?] [:state :any]])

(defn cached-answer
  "The cached capability when it is still fresh at `now-ms` (a yes for
   `yes-ttl-ms`, a no for `no-ttl-ms`), else nil. Pure."
  [cache now-ms]
  (when-let [{:keys [value at]} cache]
    (when (< (- (long now-ms) (long at)) (if value yes-ttl-ms no-ttl-ms))
      value)))

(defn capability-holder
  "A cache of the answer of `probe` (0-arg, truthy = a scope can be made),
   timed by `clock` (0-arg, epoch ms)."
  [probe clock]
  {:probe probe :clock clock :state (atom nil)})

(defn scope-capable?
  "The holder's capability: the cached answer while fresh, else one probe
   (a throw counts as no), cached. Concurrent callers share one probe."
  [{:keys [probe clock state]}]
  (locking state
    (let [now (long (clock))]
      (if-some [v (cached-answer @state now)]
        v
        (let [v (boolean (try (probe) (catch Throwable _ false)))]
          (reset! state {:value v :at now})
          v)))))

(defn forget-capability!
  "Drop the cached answer: the next caller probes again."
  [{:keys [state]}]
  (reset! state nil)
  nil)

(defn systemd-probe
  "Run `probe-argv`: true when it exits 0 within `probe-timeout-ms`. Reads
   no output. Never throws."
  []
  (try
    (let [p (.start (doto (ProcessBuilder. ^java.util.List probe-argv)
                      (.redirectErrorStream true)
                      (.redirectOutput ProcessBuilder$Redirect/DISCARD)))]
      (if (.waitFor p probe-timeout-ms TimeUnit/MILLISECONDS)
        (zero? (.exitValue p))
        (do (.destroyForcibly p) false)))
    (catch Throwable _ false)))

(defonce default-capability
  (capability-holder systemd-probe #(System/currentTimeMillis)))

;; =============================================================================
;; Does this systemd-run know --expand-environment=no? (bus-free, cached once)
;; =============================================================================

(def version-argv
  "Reads systemd-run's version; needs no user bus."
  ["systemd-run" "--version"])

(def expand-option-since
  "The first systemd version whose systemd-run knows --expand-environment=no."
  254)

(def OptionHolder [:map [:read fn?] [:state :any]])

(defn parse-systemd-version
  "The major version in `systemd-run --version` output (first line
   \"systemd 259 (259.9-...)\"), else nil. Pure."
  [text]
  (some->> (str text) (re-find #"(?m)^systemd (\d+)") second parse-long))

(defn expand-option-answer
  "true when systemd version `v` knows --expand-environment=no, false when it
   is older, nil when `v` is unknown. Pure."
  [v]
  (when (integer? v) (>= (long v) (long expand-option-since))))

(defn systemd-version
  "systemd-run's major version from `version-argv`, within
   `probe-timeout-ms`; nil when it cannot be read. Never throws."
  []
  (try
    (let [p   (.start (doto (ProcessBuilder. ^java.util.List version-argv)
                        (.redirectErrorStream true)))
          out (future (slurp (.getInputStream p)))]
      (if (.waitFor p probe-timeout-ms TimeUnit/MILLISECONDS)
        (parse-systemd-version (deref out 1000 ""))
        (do (.destroyForcibly p) (future-cancel out) nil)))
    (catch Throwable _ nil)))

(defn option-holder
  "A process-lifetime cache of whether systemd-run knows
   --expand-environment=no, from `read-version` (0-arg -> major version or
   nil). Independent of the liveness holder."
  [read-version]
  {:read read-version :state (atom nil)})

(defn expand-option-known?
  "The holder's answer: a cached definite answer, else one version read; a
   definite answer (a version was read) is cached for the process, an
   unknown one answers false and is asked again next time. A throwing read
   counts as unknown."
  [{:keys [read state]}]
  (locking state
    (if-some [v @state]
      v
      (let [a (expand-option-answer (try (read) (catch Throwable _ nil)))]
        (when (some? a) (reset! state a))
        (boolean a)))))

(defonce default-expand-option
  (option-holder systemd-version))

(m/=> cached-answer [:=> [:cat Cache :int] [:maybe :boolean]])
(m/=> capability-holder [:=> [:cat fn? fn?] Holder])
(m/=> scope-capable? [:=> [:cat Holder] :boolean])
(m/=> forget-capability! [:=> [:cat Holder] :nil])
(m/=> systemd-probe [:=> [:cat] :boolean])
(m/=> parse-systemd-version [:=> [:cat :any] [:maybe :int]])
(m/=> expand-option-answer [:=> [:cat :any] [:maybe :boolean]])
(m/=> systemd-version [:=> [:cat] [:maybe :int]])
(m/=> option-holder [:=> [:cat fn?] OptionHolder])
(m/=> expand-option-known? [:=> [:cat OptionHolder] :boolean])
