;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.addon
  "HiveAgentAddon — hive-agent's first-class hive-mcp IAddon implementation.

   This ns is the SOLE compile-time consumer of
   `hive-mcp.addons.protocol/IAddon`, so it loads only when hive-mcp is on the
   classpath. hive-agent CORE (run-agent / context / loop) stays importable
   without hive-mcp; only this record + the hive-mcp-protocol-implementing
   lifecycle nses (kill_all_lings, resources) need hive-mcp present. Every
   cross-boundary call inside the methods uses `requiring-resolve` with graceful
   degradation.

   Migrated from hive-di defmanifest (2026-07-05, ticket HAGENT-IADDON-P8):
   `initialize!` performs the imperative side effects (schedulers,
   spawn-mode, headless, bridge default-swaps, kill-all-lings hook) and returns
   the 8 extension keys in `:metadata :extensions` for addon-core to register.
   `shutdown!` reverses every imperative effect from captured state; addon-core
   auto-deregisters the extensions (via :metadata :extensions) and the tools
   (via the `tools` method) itself."
  (:require [taoensso.timbre :as log]
            [hive-addon.protocol :as proto]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-agent.runtime.composed :as composed]
            [hive-agent.runtime.subscriptions :as subscriptions]
            [hive-agent.provider.substrate :as substrate]
            [hive-agent.provider.wave :as provider-wave]
            [hive-agent.llm.router :as router]
            [hive-agent.provider.host :as host]
            [hive-agent.provider.door-routes :as door-routes]
            [malli.core :as m]))

(def ^:dynamic *resolve*
  "The port every cross-boundary symbol of this record is resolved through:
   (fn [fq-sym] -> var or nil). Default requiring-resolve. A test binds a
   narrower resolver so initialize! mounts only what it exercises."
  requiring-resolve)

(defn- rr
  "`*resolve*` of sym, or nil. Never throws."
  [sym]
  (try (*resolve* sym) (catch Throwable _ nil)))

(defn- call!
  "Resolve fq-sym and apply to args; nil (logged) when unresolvable."
  [sym & args]
  (if-let [f (rr sym)]
    (apply f args)
    (do (log/debug "hive-agent.addon: unresolved" sym) nil)))

;; The 8 extension keys hive-agent contributes: [fq-symbol registry-key].
;; addon-core registers these via ext/register-many! from initialize!'s
;; :metadata :extensions, and deregisters them via ext/deregister! at shutdown.
(def ^:private extension-specs
  [['hive-agent.context.core/build-context           :ag/context]
   ['hive-agent.tools.definitions/tool-definitions   :ag/tools]
   ['hive-agent.kg.priming/prime-context             :pm/prime]
   ['hive-agent.kg.priming/resolve-seeds             :pm/seeds]
   ['hive-agent.loop.bb-agentic/make-bb-loop-factory :ag/loop-factory]
   ['hive-agent.loop.headless-adapter/make-bb-backend :ag/loop-backend]
   ['hive-agent.init/start-llm-router!               :ag/llm-router]
   ['hive-agent.catchup.persona-lens/provider        :catchup/persona-lens]
   ['hive-agent.catchup.persona-lens/register-persona-lens! :agent/register-persona-lens]
   ['hive-agent.catchup.persona-lens/unregister-persona-lens! :agent/unregister-persona-lens]
   ['hive-agent.catchup.persona-lens/bundle-profile :catchup/bundle-profile]
   ;; host response block (hive-mcp.channel.blocks): a spawn / batch-spawn
   ;; response tells its caller to `ss tune` + `ss drain` for its lings
   ['hive-agent.sixth-sense.arm/spawn-block          :block/sixth-sense]
   ;; host response block: the open turn-budget pleas of the caller's lings,
   ;; with the command that answers them
   ['hive-agent.sixth-sense.pleas/pleas-block        :block/pleas]
   ;; consulted by core `agent spawn` / `batch-spawn` before any ling starts:
   ;; refuses unknown params, backs off a 429-throttled subscription
   ['hive-agent.swarm.spawn-gate/gate                :agent/spawn-gate]
   ;; model choice for a spawn from config [:router ...]; its own contributor
   ;; key, so it runs beside whatever holds :spawn/opts-overlay
   ['hive-agent.router.extension/spawn-overlay       :spawn.opts-overlay/router]
   ;; post-call tool observations feed the session hygiene ledger
   ['hive-agent.hygiene.observer/observe!            :tool/observe]
   ;; the canonical reasoning-effort levels, cheapest first: hive-mcp's
   ;; `agent spawn` effort enum reads them here
   ['hive-agent.llm.reasoning/effort-order           :reasoning/effort-order]])

(defn- resolve-extensions
  "Resolve extension-specs into {registry-key resolved-fn} for those that
   resolve (graceful degradation for a stripped classpath)."
  []
  (reduce (fn [m [sym k]]
            (if-let [f (rr sym)] (assoc m k f) m))
          {}
          extension-specs))

(defn- tool-defs
  "The MCP tool-defs hive-agent surfaces: auth + transcript + ling-wave.
   sixth-sense is NOT a tool: it mounts as `swarm ss` (contribute!). Resolved lazily;
   addon-core's init-addon! register-tool!s each, and shutdown-addon!
   deregister-tool!s by :name — so this record never calls install! itself."
  []
  (->> [(rr 'hive-agent.auth.mcp-tool/tool-def)
        (rr 'hive-agent.transcript.mcp-tools/tool-def)
        (rr 'hive-agent.swarm.mcp-tool/tool-def)]
       (keep identity)
       (mapv deref)))

(def ^:private flow-hook-specs
  "The live-flow seam (hive-agent.flow) as addon hooks: a vessel-side
   consumer reaches the loop's facts and its inbox through these."
  [[:flow/subscribe!   'hive-agent.flow/subscribe!]
   [:flow/unsubscribe! 'hive-agent.flow/unsubscribe!]
   [:flow/recent       'hive-agent.flow/recent]
   [:flow/say!         'hive-agent.flow/say!]])

(defn- flow-hooks
  "{hook-key fn} for the flow hooks that resolve."
  []
  (reduce (fn [m [k sym]] (if-let [f (rr sym)] (assoc m k @f) m))
          {}
          flow-hook-specs))

(defrecord HiveAgentAddon [state]
  proto/IAddon
  (addon-id     [_] "hive.agent")
  (addon-type   [_] :native)
  (capabilities [_] #{:tools :headless-backend})

  (initialize! [_ _config]
    (if @state
      {:success? true :already-initialized? true}
      (try
        (let [subscription-runtime (subscriptions/configured-runtime _config)
              run-extensions (composed/extensions (:ports subscription-runtime))
              ;; host runtime — the ONE moment the hosting process can be
              ;; injected, and it belongs here rather than only in
              ;; hive-agent.init/init-as-addon! because that is one of two mount
              ;; paths: a host that mounts through hive-addon's mounter never
              ;; runs it, and the ling-wave latch then fails with "no NATS
              ;; connection" while the server is up. Idempotent by overwrite.
              _ (call! 'hive-agent.host.hive-mcp/install!)
              ;; owned-session reaper: host ports (Emacs, process table),
              ;; the persisted ledger, and a sweep of what a previous host
              ;; left behind. Stays inert under -Dhive-agent.owned-sessions.inert.
              owned-sessions (call! 'hive-agent.swarm.owned-sessions-effect/install!)
              ;; spawn intents: the pre-effect owner record that lets a session
              ;; which SURVIVES this JVM still be attributed. The ledger above
              ;; records only after a spawn answers, so a JVM dying mid-call
              ;; left nothing to restore. restore
              ;; + persist on every change; in-memory only if this is skipped.
              spawn-intents (call! 'hive-agent.swarm.spawn-intents/install!)
              ;; worktree owner liveness (hive-spi.worktree IOwnerLiveness):
              ;; lings and their park lineage, wrapping the host's
              ;; coordinator adapter installed before addons mount
              _ (call! 'hive-agent.swarm.owner-liveness/install!)
              ;; heap-sweep JVM-global scheduler — started? gates the shutdown stop!
              started-heap? (boolean (call! 'hive-agent.lifecycle.heap-sweep/start!))
              ;; A remount inherits api's defonce registry from the old addon;
              ;; detach the original source objects before building new ones.
              _ (call! 'hive-agent.sixth-sense.api/stop!)
              ;; transcript: handlers + embedding sweeper (handle for telemetry)
              sweeper-handle (call! 'hive-agent.lifecycle.transcript-tools/start!)
              ;; sixth-sense: attach the sense collectors (a hive-mcp
              ;; IDeliveryChannel + the pending-ask watch) to the sensorium
              sense-sources (call! 'hive-agent.sixth-sense.api/start!)
              ;; GenAI telemetry: OPT-IN and OFF by default — installs the run
              ;; tracer (root invoke_agent span per run, turn and tool spans
              ;; under it) only when config.edn
              ;; [:services :agent :sixth-sense :otel] carries :enabled? true
              ;; and an :endpoint; otherwise installs nothing and stops any
              ;; earlier worker. nil when no section opts in.
              otel-tracer (call! 'hive-agent.sixth-sense.otel.run/install-from-config!)
              ;; GenAI METRICS (Tool Flow counters, durations, tokens, USD):
              ;; opt-in apart, the same section plus :metrics? true; nil
              ;; when it does not opt in.
              otel-metrics (call! 'hive-agent.sixth-sense.otel.metrics/install-from-config!)
              ;; spawn-mode :hive-agent + kill-all-lings shutdown hook
              _ (call! 'hive-agent.lifecycle.spawn-mode/register!)
              _ (call! 'hive-agent.lifecycle.kill-all-lings/start!)
              ;; the :hive-agent-swarm task dispatcher: the host's
              ;; :task-dispatch chain prefers it while this addon is mounted
              dispatcher-registered?
              (boolean (call! 'hive-agent.swarm.task-dispatcher/register!
                              (fn [] (some? @state))))
              ;; bridges — capture prior defaults so shutdown! can restore them
              prior-emitter (call! 'hive-agent.web.event-emitter/install!)
              prior-store   (call! 'hive-agent.todo.kanban-store/install!)
              ;; headless backend — resolve make-bb-backend DIRECTLY (the ext
              ;; registry is populated by addon-core only AFTER initialize!
              ;; returns, so :ag/loop-backend is not yet queryable here)
              make-backend (rr 'hive-agent.loop.headless-adapter/make-bb-backend)
              key-backend  (when make-backend (make-backend))
              ;; The composition root is the one moment holding BOTH the
              ;; subscription run-control and the key backend, so the substrate
              ;; router is built here or not at all.
              run-control  (:ag/run-control run-extensions)
              backend      (substrate/compose-wave-backend key-backend (when run-control (run-control)) (seq (router/direct-oauth-provider-keys)) {:transcript-reader (:ag/run-transcript run-extensions)})
              ;; ONE routing env feeds the wave's spec gate, the wave's
              ;; resolver and the single-ling door: the vendor table over the
              ;; catalog this host reaches (CLI subscriptions only when the
              ;; run-control that serves them is mounted), plus the key-of and
              ;; fallbacks ports. Every ctx is routed before it spawns.
              substrate-opts
              (provider-wave/substrate-opts
               (host/routing-env
                {:subscriptions (when run-control (subscriptions/configuration _config))}))
              ;; install the spawn router in the hive-spi slot (DIP): the host's
              ;; spawn path asks the slot, never this namespace.
              _ (call! 'hive-agent.provider.spawn-route/install! (:env substrate-opts))
              ;; hive-mcp's `agent` tool describes `model`/`provider` from the
              ;; slot's param docs (read through its ::dispatch/refresh port
              ;; since AGY-EDGES item 3). Ask the host to rebuild its
              ;; advertised surfaces now, so a client's tools/list carries the
              ;; routes without waiting for an unrelated refresh.
              _ (try (when-let [refresh (rr 'hive-mcp.extensions.reactive/refresh-surface!)]
                       (refresh nil))
                     (catch Throwable t
                       (log/debug "hive-agent.addon: surface refresh after router install failed:"
                                  (ex-message t))
                       nil))
              ;; mcp-tool's own lazy builder can only see the key backend, so
              ;; the ling-wave is injected here with the composed one.
              wave-injected?
              (boolean
               (when backend
                 (when-let [->wave (rr 'hive-agent.swarm.ling-wave/->ling-wave)]
                   (when-let [set-wave! (rr 'hive-agent.swarm.mcp-tool/set-wave!)]
                     (set-wave! (->wave backend substrate-opts))
                     true))))
              headless-registered?
              (boolean
               (when backend
                 (:registered?
                  (call! 'hive-mcp.agent.ling.headless-registry/register-headless! :hive-agent (provider-wave/single-ling-backend backend substrate-opts door-routes/store) (provider-wave/headless-registration substrate-opts)))))
              ;; `swarm ling-wave <verb>` nested subdomain (best-effort; the
              ;; standalone `ling-wave` tool covers clients that miss it)
              swarm-contributed?
              (boolean
               (when-let [contrib (rr 'hive-agent.swarm.mcp-tool/swarm-contribution)]
                 (addon-cmds/contribute! "swarm" :hive-agent.ling-wave @contrib)
                 true))
              ;; `swarm ss tune|drain|recent|reply`: sixth-sense mounts as a
              ;; subdomain of the swarm supertool, never as its own tool
              ss-contributed?
              (boolean
               (when-let [contrib (rr 'hive-agent.sixth-sense.mcp-tool/swarm-contribution)]
                 (addon-cmds/contribute! "swarm" :hive-agent.sixth-sense @contrib)
                 true))
              ;; `agent kill` / `kill-batch` (and their `swarm agent` spelling):
              ;; owned here, contributed into core's `agent` verb root
              verbs-contributed
              (call! 'hive-agent.swarm.tools.agent.verbs/contribute!)
              ;; the line of spawns over the host's limit: its pump. The limit
              ;; is off unless config.edn turns it on, and the line is empty
              _ (call! 'hive-agent.swarm.wip-queue/install!)
              _ (call! 'hive-agent.loop.git-trace-files/init!)
              ;; `project resume`: a leaf of the project root; nil, never a
              ;; throw, on a host without the command registry
              ;; the host ports go to every section's ctx :ports; the
              ;; shutdown's retract! clears them
              _ (call! 'hive-agent.resume.tool/set-ports!
                       (merge (:ports subscription-runtime) (:ports _config)))
              resume-contributed?
              (boolean (call! 'hive-agent.resume.tool/contribute!))
              ;; live flow (hive-agent.flow): loop facts into the per-agent
              ;; ring and to the :flow/subscribe! subscribers
              flow-installed? (boolean (call! 'hive-agent.flow/install!))
              stop-rate-limit-wake! (call! 'hive-agent.lifecycle.rate-limit-wake/start!)
              exts    (merge (resolve-extensions) run-extensions)
              summary {:extensions           (vec (keys exts))
                       :started-heap?        started-heap?
                       :sweeper-running?     (boolean sweeper-handle)
                       :sense-sources        sense-sources
                       :otel-tracer          (boolean otel-tracer)
                       :otel-metrics         (boolean otel-metrics)
                       :headless-registered? headless-registered?
                       :dispatcher-registered? dispatcher-registered?
                       :swarm-contributed?   swarm-contributed?
                       :ss-contributed?      ss-contributed?
                       :resume-contributed?  resume-contributed?
                       :flow-installed?      flow-installed?
                       :agent-verbs          (into {} (map (fn [[v r]] [v (boolean (:ok? r))])) verbs-contributed)
                       :wave-injected?       wave-injected?
                       :owned-sessions       owned-sessions
                       :spawn-intents        spawn-intents
                       :bridges              {:web  (boolean prior-emitter)
                                              :todo (boolean prior-store)}}]
          (reset! state {:stop-subscriptions!  (:stop! subscription-runtime)
                         :stop-rate-limit-wake! stop-rate-limit-wake!
                         :summary              summary
                         :started-heap?        started-heap?
                         :sweeper-handle       sweeper-handle
                         :prior-emitter        prior-emitter
                         :prior-store          prior-store
                         :headless-registered? headless-registered?
                         :wave-injected?       wave-injected?
                         ;; kept for provider.rewire: re-routing a live host
                         ;; needs the composed backend and the subscriptions
                         ;; this mount saw, without remounting
                         :backend              backend
                         :subscriptions        (when run-control (subscriptions/configuration _config))
                         :substrate-opts       substrate-opts})
          (log/info "hive-agent addon initialized" summary)
          {:success? true
           :metadata {:extensions exts}})
        (catch Throwable t
          (log/error t "hive-agent addon initialize! failed")
          {:success? false :errors [(ex-message t)]}))))

  (shutdown! [_]
    (when-let [s @state]
      (try
        (when-let [stop (:stop-subscriptions! s)]
          (let [results (stop)]
            (when (some :error results)
              (log/error "Subscription workers did not all drain."))))
        ;; addon-core has ALREADY deregistered the 8 extensions and the 2 tools
        ;; before this runs; shutdown! only reverses the imperative effects, in
        ;; roughly reverse order of initialize!.
        (when (:headless-registered? s)
          (call! 'hive-mcp.agent.ling.headless-registry/deregister-headless! :hive-agent))
        (addon-cmds/retract-all! :hive-agent.ling-wave)
        (addon-cmds/retract-all! :hive-agent.sixth-sense)
        (call! 'hive-agent.swarm.tools.agent.verbs/retract!)
        (call! 'hive-agent.swarm.wip-queue/uninstall!)
        (call! 'hive-agent.resume.tool/retract!)
        (call! 'hive-agent.flow/uninstall!)
        (when-let [stop (:stop-rate-limit-wake! s)] (stop))
        (call! 'hive-agent.provider.spawn-route/clear!)
        (call! 'hive-agent.resume.sections/clear!)
        (when (:wave-injected? s)
          (call! 'hive-agent.swarm.mcp-tool/set-wave! nil))
        (call! 'hive-agent.web.event-emitter/uninstall! (:prior-emitter s))
        (call! 'hive-agent.todo.kanban-store/uninstall! (:prior-store s))
        (call! 'hive-agent.swarm.task-dispatcher/unregister!)
        (call! 'hive-agent.lifecycle.kill-all-lings/stop!)
        (call! 'hive-agent.swarm.spawn-intents/uninstall!)
        (call! 'hive-agent.swarm.owner-liveness/uninstall!)
        (call! 'hive-agent.swarm.owned-sessions-effect/uninstall!)
        (call! 'hive-agent.lifecycle.spawn-mode/unregister!)
        (call! 'hive-agent.lifecycle.transcript-tools/stop!)
        (call! 'hive-agent.sixth-sense.api/stop!)
        ;; stop the GenAI telemetry export worker (a no-op when none ran)
        (call! 'hive-agent.sixth-sense.otel.run/uninstall!)
        (call! 'hive-agent.sixth-sense.otel.metrics/uninstall!)
        (when (:started-heap? s)
          (call! 'hive-agent.lifecycle.heap-sweep/stop!))
        (log/info "hive-agent addon shut down")
        (catch Throwable t
          (log/error t "hive-agent addon shutdown! error"))))
    (reset! state nil)
    nil)

  (tools             [_] (tool-defs))
  (schema-extensions [_] [])
  (health [_]
    (if-let [s @state]
      {:status :ok   :details (:summary s)}
      {:status :down :details {:reason "not initialized"}}))
  (excluded-tools    [_] #{})
  (hooks             [_] (if @state (flow-hooks) {})))

(defn ->addon
  "Construct a fresh, uninitialized HiveAgentAddon (empty state atom)."
  []
  (->HiveAgentAddon (atom nil)))

(m/=> ->addon
  [:=> [:cat] [:fn {:error/message "an uninitialized hive-addon IAddon"
                    :gen/schema    :nil
                    :gen/fmap      (fn [_] (->addon))}
               #(satisfies? proto/IAddon %)]])
