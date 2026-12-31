(ns hive-agent.router.overlay
  "Turn a ling spawn request into a model choice by composing the router
   parts: pools (work class -> pool -> members), strategies (pool -> member)
   and health (ctx :unhealthy, passed through to the strategy).

   Pure: the only I/O is the defaults resource pools.clj already reads.
   No atoms, no clock, no literal model names, no literal numbers.

   Config keys consumed, in addition to pools.clj's:
     [:router :tiers]       map of tier-keyword -> work-class-keyword
     [:router :strategies]  map of pool-keyword -> strategy-keyword

   The spawn seam is hive-mcp's :spawn/opts-overlay: (f opts ctx) -> opts'.
   By then opts :model and :provider hold what the host already resolved, so
   the caller's own model, provider and tier are read from the original
   request map under spawn-ctx :request."
  (:require [clojure.string :as str]
            [hive-agent.router.pools :as pools]
            [hive-agent.router.strategy :as strategy]
            [malli.core :as m]))

;; ── Resource-backed defaults ────────────────────────────────────────────────

(defn default-tiers
  []
  (:tiers @pools/defaults))

(defn default-strategies
  []
  (:strategies @pools/defaults))

;; ── Schemas ────────────────────────────────────────────────────────────────

(def Request
  "What a spawn asks for. :work-class wins over :tier; an explicit non-blank
   :model means the caller already chose and the router has no opinion."
  [:map
   [:work-class {:optional true} [:maybe :keyword]]
   [:tier {:optional true} [:maybe [:or :keyword :string]]]
   [:model {:optional true} [:maybe :string]]
   [:provider {:optional true} [:maybe :string]]])

(def Choice
  "The routing decision: which member of which pool, chosen by which strategy,
   for which work class."
  [:map
   [:provider :string]
   [:model :string]
   [:pool :keyword]
   [:strategy :keyword]
   [:work-class :keyword]])

(def Opts
  "Spawn opts are an open map; the overlay only touches :model, :provider
   and :router/choice."
  [:maybe [:map-of :any :any]])

;; ── Private helpers ────────────────────────────────────────────────────────

(defn- explicit-model?
  "True when the request names an explicit non-blank model."
  [{:keys [model]}]
  (and (string? model) (not (str/blank? model))))

(defn- tier-key
  "Normalise a tier given as keyword or string to a keyword, blank -> nil."
  [tier]
  (cond
    (keyword? tier) tier
    (string? tier) (when-not (str/blank? tier) (keyword tier))
    :else nil))

(defn- tiers
  "Effective tier -> work-class map: config over the defaults."
  [config]
  (merge (default-tiers) (get-in config [:router :tiers])))

(defn- strategies
  "Effective pool -> strategy map: config over the defaults."
  [config]
  (merge (default-strategies) (get-in config [:router :strategies])))

(defn- tier-overrides
  "Tiers whose routing ignores an explicitly named model: config
   [:router :tier-overrides-model] when given, else the default set, which
   ships empty (#{}) so a caller-named model always wins unless the operator
   opts a tier in."
  [config]
  (set (or (get-in config [:router :tier-overrides-model])
           (:tier-overrides-model @pools/defaults))))

(defn- strategy-for
  "The strategy configured for `pool`, falling back to the :frontier one."
  [config pool]
  (let [ss (strategies config)]
    (or (get ss pool) (get ss :frontier))))

;; ── Public API ─────────────────────────────────────────────────────────────

(defn route
  "Choose a model for `request` from `config` and strategy context `ctx`.

   Answers nil when the request names an explicit non-blank :model (unless
   its tier is in [:router :tier-overrides-model]), or when
   neither a work class nor a known tier is given (no opinion). Otherwise the
   work class is :work-class, else the tier looked up in [:router :tiers];
   pools/pool-for resolves the pool and members (unknown work classes fail
   towards :frontier). The member is chosen by the pool's strategy with `ctx`
   passed through unchanged, so :cursor :unhealthy :load :cost :rand apply.

   Answers nil when the strategy finds no healthy member."
  [config ctx request]
  (when-not (and (explicit-model? request)
                 (not (contains? (tier-overrides config) (tier-key (:tier request)))))
    (let [tier       (tier-key (:tier request))
          work-class (or (:work-class request)
                         (get (tiers config) tier))]
      (when work-class
        (let [{:keys [pool members]} (pools/pool-for config work-class)
              strat                  (strategy-for config pool)]
          (when-let [{:keys [provider model]}
                     (strategy/choose-member strat members ctx)]
            {:provider   provider
             :model      model
             :pool       pool
             :strategy   strat
             :work-class work-class}))))))

(defn overlay-fn
  "Build the (fn [opts spawn-ctx] opts') hive-mcp's :spawn/opts-overlay expects.

   `config-fn` and `ctx-fn` are called on EVERY invocation, so a caller can
   pass functions reading live config and live health. The request is built
   from opts :work-class, :tier, :model and :provider (falling back to the
   original request map under spawn-ctx :request). When `route` chooses, the
   answer's :model and :provider replace those of opts and the whole choice
   rides under :router/choice. When `route` has no opinion, or anything
   throws, opts come back unchanged."
  [config-fn ctx-fn]
  (fn [opts spawn-ctx]
    (try
      (let [request-map (:request spawn-ctx)
            request     {:work-class (or (:work-class opts)
                                         (:work-class request-map))
                         :tier       (or (:tier opts) (:tier request-map))
                         :model      (:model request-map)
                         :provider   (:provider request-map)}]
        (if-let [choice (route (config-fn) (ctx-fn) request)]
          (assoc opts
                 :model (:model choice)
                 :provider (:provider choice)
                 :router/choice choice)
          opts))
      (catch Exception _ opts))))

;; ── Contracts ──────────────────────────────────────────────────────────────

(m/=> route [:=> [:cat pools/Config strategy/Ctx Request] [:maybe Choice]])

(m/=> overlay-fn [:=> [:cat ifn? ifn?]
                  [:=> [:cat Opts :any] Opts]])
