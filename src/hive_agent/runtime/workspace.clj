(ns hive-agent.runtime.workspace
  "How much of its workspace a subscription run may touch.

   Leaf namespace: one closed value and the pure projections of it that the
   provider launch plans and session requests need. No provider, process, or
   protocol dependency, so both the Kimi and the Codex runtime read the same
   rule rather than each spelling a bind flag of its own.

   The mode is OPERATOR configuration. It is declared per provider in the
   subscription settings and is never carried by a RunSpec: a remote caller
   cannot widen what the operator granted, which is why this value never
   appears in hive-agent.ports.run-control."
  (:require [clojure.java.io :as io]
            [malli.core :as m]))

(def modes
  "The closed set of workspace modes."
  #{:read-only :read-write})

(def default-mode
  "The mode a provider has when its configuration says nothing."
  :read-only)

(defn mode
  "The declared mode of a provider's paths.
   An absent mode is the safe default; an unknown mode is a configuration
   error, never a silent downgrade."
  [paths]
  (let [m (get paths :workspace-mode default-mode)]
    (when-not (contains? modes m)
      (throw (ex-info "Invalid workspace mode." {:error :runtime/invalid-workspace-mode})))
    m))

(defn writable?
  "True when `m` grants writes inside the workspace."
  [m]
  (= :read-write m))

(defn bind-flag
  "The bwrap flag that binds the workspace under `m`."
  [m]
  (if (writable? m) "--bind" "--ro-bind"))

(defn absolute-path?
  "Launch paths are absolute, everywhere, for every provider."
  [path]
  (and (string? path) (.isAbsolute (io/file path))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Mode
  "One of the closed workspace modes."
  (into [:enum] (sort modes)))

(def Paths
  "A provider's paths configuration as `mode` reads it (open). Any keyword
   is accepted at the boundary: an unknown one is refused by `mode` itself
   with :runtime/invalid-workspace-mode."
  [:maybe [:map [:workspace-mode {:optional true} :keyword]]])

(m/=> mode [:=> [:cat Paths] Mode])
(m/=> writable? [:=> [:cat :any] :boolean])
(m/=> bind-flag [:=> [:cat :any] [:enum "--bind" "--ro-bind"]])
(m/=> absolute-path? [:=> [:cat :any] :boolean])
