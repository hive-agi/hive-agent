;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.catchup.persona-lens
  "Persona → catchup-lens provider for hive-mcp's `:catchup/persona-lens` seam.

   hive-mcp.tools.catchup, when assembling a session's catchup relevance-ctx,
   looks up `:catchup/persona-lens` — an optional
   `(fn [caller-id project-id] -> opaque-lens-EDN | nil)` — rescue-wraps the
   call, and (when non-nil) assocs the result under `:persona-lens`.
   hive-knowledge.catchup.lens then COERCES that EDN and composes it OVER the
   default catchup lens: `:priority-tags` raise the persona's focus axioms
   ahead of generic vocabulary matches; `:atlas-tags` / `:caps` tune the
   Tier-1 navigation push.

   DIP, both directions:
     - hive-mcp core never names the persona NOR the lens shape — it only
       moves opaque EDN from this provider to the `:catchup/lens` provider.
     - this ns never depends on hive-knowledge — it emits PLAIN EDN (a map of
       `:priority-tags` / `:atlas-tags` / `:caps` / `:weights` / `:source`)
       that the knowledge layer coerces. hive-agent owns WHICH agent gets
       WHICH lens; hive-knowledge owns what a lens MEANS.

   Forge execution metadata attaches an explicit lens per caller through
   `register-persona-lens!` before CLI startup. The registry starts empty; a
   `:default` entry sets a catch-all. `bundle-profile` exposes optional memory
   bucket caps before catchup content hydration. Registrations are process-local."
  (:require [taoensso.timbre :as log]
            [hive-dsl.context.identity :as caller-identity]))

(defonce ^{:doc
           "caller-id (exact string) -> opaque persona-lens EDN. Empty by default.
   The reserved key `:default` (keyword — never a real caller-id) holds the
   catch-all lens applied when no exact caller match exists."}
  registry
  (atom {}))

(defn register-persona-lens!
  "Attach opaque `lens-edn` (a plain map, e.g.
   `{:priority-tags #{\"security\" \"auth\"} :source :persona}`) to `caller-id`.
   Pass the reserved keyword `:default` as `caller-id` to set a catch-all
   fallback. Idempotent — last write wins. Returns `lens-edn`."
  [caller-id lens-edn]
  (when-not (map? lens-edn)
    (throw (ex-info "Persona lens must be a map" {:type :persona/invalid-lens})))
  (let [lens-edn (cond-> (reduce (fn [lens k]
                                  (if (contains? lens k)
                                    (update lens k set)
                                    lens))
                                lens-edn [:priority-tags :atlas-tags :atlas-ids])
                   (string? (:source lens-edn)) (update :source keyword))]
    (swap! registry assoc caller-id lens-edn)
    (log/debug "persona-lens: registered lens for" caller-id)
    lens-edn))

(defn unregister-persona-lens!
  "Drop the lens registered for `caller-id`. Returns nil."
  [caller-id]
  (swap! registry dissoc caller-id)
  nil)

(defn provider
  "Registered `:catchup/persona-lens` provider. Resolve the opaque persona-lens
   EDN for `caller-id` (a string or nil). Lookup order: each key from
   `hive-dsl.context.identity/caller-id-lookup-keys`, so the canonical caller id
   first and then, for a \"<agent-id>:<session-id>\" caller, the bare agent id;
   the `:default` catch-all only when no key has a lens. Any other caller-id
   value is looked up as-is. `project-id` is accepted for the seam contract but
   currently unused (lenses are keyed per-caller, not per-project). Returns nil
   when no lens applies, the no-op path. A pure read of the registry atom; never
   throws (catchup also rescue-wraps the call)."
  [caller-id _project-id]
  (let [r           @registry
        lookup-keys (if (or (nil? caller-id) (string? caller-id))
                      (caller-identity/caller-id-lookup-keys caller-id)
                      [caller-id])]
    (or (some #(get r %) lookup-keys)
        (get r :default))))

(defn bundle-profile
  "Resolve per-type memory caps for a caller before catchup hydrates content.
   Axioms remain governed by the core mandatory lane."
  [caller-id project-id]
  (when-let [lens (provider caller-id project-id)]
    (select-keys lens [:caps])))

(defn install!
  "REPL / test convenience: register `provider` under `:catchup/persona-lens`
   directly in the hive-mcp extension registry. Production wiring goes through
   the addon manifest (`hive-agent.init` :extensions group), which registers
   the same fn at addon-init. Idempotent. Returns `provider`."
  []
  (when-let [register! (try (requiring-resolve 'hive-mcp.extensions.registry/register!)
                            (catch Throwable _ nil))]
    (register! :catchup/persona-lens provider)
    (log/info "hive-agent: registered :catchup/persona-lens provider"))
  provider)
