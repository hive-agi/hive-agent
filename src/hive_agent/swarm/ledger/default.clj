;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.swarm.ledger.default (hive-mcp).

(ns hive-agent.swarm.ledger.default
  "Process-wide default swarm ledger, opened lazily on first append.

   Write-through call sites resolve the store here. Opening is lazy (never at
   boot); a failure to open or append is swallowed and logged — the ledger is
   observability-grade, not transactionally coupled to the hot registry, so a
   ledger fault never breaks coordination."
  (:require [taoensso.timbre :as log]))

(defonce ^:private store-atom (atom nil))
(defonce ^:private attempted (atom false))

(def default-retain-ms
  "Retain window when [:services :swarm-ledger :retain-ms] is unset: 30 days."
  (* 30 24 60 60 1000))

(defn store-opts
  "make-store opts for the default swarm ledger from CFG, the host map at
   [:services :swarm-ledger]. :root is passed only when configured, so
   make-store keeps its own default root; :retain-ms falls back to
   default-retain-ms."
  [cfg]
  (let [{:keys [root retain-ms]} (when (map? cfg) cfg)]
    (cond-> {:stream    "swarm"
             :retain-ms (if (and (integer? retain-ms) (pos? retain-ms))
                          retain-ms
                          default-retain-ms)}
      (and (string? root) (seq root)) (assoc :root root))))

(defn- host-config
  "[:services :swarm-ledger] from the host config, or nil. Never throws."
  []
  (try
    (when-let [read (requiring-resolve 'hive-agent.config/config-edn-value)]
      (read [:services :swarm-ledger]))
    (catch Throwable _config-unreadable-means-defaults nil)))

(defn- datalevin-make
  "Late-resolve the datalevin ledger and open it with OPTS, or
   {:error :ledger/backend-absent} when it is not on the classpath."
  [opts]
  (if-let [make (try (requiring-resolve 'hive-agent.swarm.ledger/make-store)
                     (catch Throwable _backend-absent nil))]
    (make opts)
    {:error :ledger/backend-absent}))

(def default-ports
  "How the default store opens: :config reads the host settings, :make opens a
   store from store-opts (returning the store or {:error ...})."
  {:config #'host-config
   :make   #'datalevin-make})

(defonce ^:private ports (atom default-ports))

(defn set-ports!
  "Replace the open ports (merged over default-ports); nil restores the
   defaults. Takes effect at the next lazy open (see reset-store!)."
  [p]
  (reset! ports (merge default-ports p)))

(defn open-attempted?
  "True once the lazy open has run (or a store was injected). Nothing opens
   the ledger at boot: this stays false until the first append! or store."
  []
  @attempted)

(defn set-store!
  "Inject an explicit ILedgerStore (tests / custom wiring)."
  [s]
  (reset! store-atom s)
  (reset! attempted true))

(defn- ensure-store
  "Return the default store, opening it once on first call through the ports:
   :make gets (store-opts ((:config ports))), so the host's
   [:services :swarm-ledger] :root/:retain-ms reach make-store. Caches nil on
   open failure or when the datalevin backend is absent."
  []
  (or @store-atom
      (when-not @attempted
        (reset! attempted true)
        (let [{:keys [config make]} @ports
              s (make (store-opts (config)))]
          (if (or (nil? s) (:error s))
            (do (log/warn "Swarm ledger unavailable, appends are no-ops:" s) nil)
            (reset! store-atom s))))))

(defn append!
  "Guarded write-through append. Returns the append result, or nil if the
   ledger is unavailable. Never throws."
  [event]
  (try
    (when-let [s (ensure-store)]
      (when-let [ap (requiring-resolve 'hive-spi.swarm.ledger/append!)]
        (ap s event)))
    (catch Throwable t
      (log/warn "Swarm ledger append failed:" (.getMessage t))
      nil)))

(defn store
  "The default ILedgerStore (opening lazily), or nil."
  []
  (ensure-store))

(defn reset-store!
  "Close and clear the default store, re-arming lazy open. For tests."
  []
  (when-let [s @store-atom]
    (try (when-let [cl (requiring-resolve 'hive-spi.swarm.ledger/close!)]
           (cl s))
         (catch Throwable _best-effort-close nil)))
  (reset! store-atom nil)
  (reset! attempted false))
