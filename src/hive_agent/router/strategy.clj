(ns hive-agent.router.strategy
  "Pure choice functions for selecting a PoolMember from a pool.
   Strategies are dispatched as a multimethod on strategy keyword,
   with a public wrapper that carries the Malli contract.

   No I/O, no atoms, no clock reads, no random without an injected
   source (ctx :rand)."
  (:require [hive-agent.router.pools :as pools]
            [malli.core :as m]))

;; ── Schemas ──────────────────────────────────────────────────────────────

(def Ctx
  "Context map for strategy selection. All keys are optional."
  [:map {:closed true}
   [:cursor {:optional true} [:and :int [:>= 0]]]
   [:unhealthy {:optional true} [:set [:tuple :string :string]]]
   [:load {:optional true} [:map-of [:tuple :string :string] :int]]
   [:cost {:optional true} [:map-of [:tuple :string :string] number?]]
   [:rand {:optional true} [:and double? [:>= 0.0] [:<= 1.0]]]])

;; ── Private helpers ─────────────────────────────────────────────────────

(defn- healthy
  "Remove members whose [provider model] is in the unhealthy set.
   Returns a seq (may be empty)."
  [members unhealthy]
  (let [unhealthy (or unhealthy #{})]
    (remove #(contains? unhealthy [(:provider %) (:model %)]) members)))

;; ── Multimethod ─────────────────────────────────────────────────────────

(defmulti choose
  "Dispatch on strategy keyword. Each method returns a PoolMember or nil."
  (fn [strategy _members _ctx] strategy))

(defmethod choose :round-robin
  [_ members ctx]
  (let [candidates (vec (healthy members (:unhealthy ctx)))
        cursor     (get ctx :cursor 0)]
    (when (seq candidates)
      (nth candidates (mod cursor (count candidates))))))

(defmethod choose :weighted
  [_ members ctx]
  (let [candidates (vec (healthy members (:unhealthy ctx)))]
    (when (seq candidates)
      (let [total     (reduce + 0 (map :weight candidates))
            rand-val  (get ctx :rand 0.0)
            ;; Clamped: a rand of 1.0 would otherwise walk past the last member.
            pick      (min (long (* rand-val total)) (dec total))]
        (loop [remaining pick
               [m & more] candidates]
          (if (< (- remaining (:weight m)) 0)
            m
            (recur (- remaining (:weight m)) more)))))))

(defmethod choose :cheapest-first
  [_ members ctx]
  (let [candidates (healthy members (:unhealthy ctx))
        cost-map   (:cost ctx)]
    (when (seq candidates)
      (first (sort-by #(get cost-map [(:provider %) (:model %)] ##Inf) candidates)))))

(defmethod choose :least-loaded
  [_ members ctx]
  (let [candidates (healthy members (:unhealthy ctx))
        load-map   (:load ctx)]
    (when (seq candidates)
      (first (sort-by #(get load-map [(:provider %) (:model %)] 0) candidates)))))

(defmethod choose :health-aware
  [_ members ctx]
  (first (healthy members (:unhealthy ctx))))

(defmethod choose :default
  [strategy _ _]
  (throw (ex-info "unknown router strategy"
                  {:strategy strategy
                   :known    (sort (remove #{:default} (keys (methods choose))))})))

;; ── Public API ──────────────────────────────────────────────────────────

(defn strategies
  "Return the sorted vector of registered strategy keywords (excluding :default)."
  []
  (vec (sort (remove #{:default} (keys (methods choose))))))

(m/=> strategies [:=> [:cat] [:vector :keyword]])

(defn choose-member
  "Select a PoolMember from `members` using the given `strategy` and `ctx`.
   Returns the chosen member or nil when no healthy member exists."
  [strategy members ctx]
  (choose strategy members ctx))

;; ── Contracts ───────────────────────────────────────────────────────────

(m/=> choose-member [:=> [:cat :keyword [:vector pools/PoolMember] Ctx]
                     [:maybe pools/PoolMember]])
