;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.planner
  "L1 pure planner: expand a wave-spec into per-member spawn descriptors.
   Referentially transparent — no ids, no atoms, no I/O. The effectful
   McpLingWave assigns ling-ids at launch."
  (:require [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [hive-agent.swarm.wave-spec :as ws]
            [hive-agent.llm.router :as router]
            [hive-agent.provider.vendors :as vendors]))

(defn- normalize-providers
  "Expand each provider spec by its :count (default 1) into one member each,
   dropping the :count key from the emitted descriptors."
  [providers]
  (vec (mapcat (fn [{:keys [count] :as p}]
                 (repeat (or count 1) (dissoc p :count)))
               providers)))

(defn subscription-sources
  "Flat names the host's configured subscriptions launch under.

   Soft-resolved: the planner is pure and must load in a host that mounted no
   subscriptions at all, so an absent runtime is an empty set, not an error."
  []
  (try
    (if-let [configuration (requiring-resolve 'hive-agent.runtime.subscriptions/configuration)]
      (set (keys (:providers (configuration {}))))
      #{})
    (catch Throwable _ #{})))

(defn default-known-providers
  "Every :provider a wave member may name when no catalog was injected:
   API-keyed router keys, the flat name of every configured subscription, and
   every vendor-table name and alias (`provider.catalog/addressable` is the
   injected equivalent).

   Derived from both substrate sources, so mounting a subscription admits it
   here with no second list to update."
  []
  (-> (set (router/known-provider-keys))
      (into (subscription-sources))
      (into (keys (vendors/oauth-aliases vendors/seed-table)))))

(defn- pair-vendor
  "The vendor a [vendor substrate] provider spelling names, or nil for a flat
   name. A flat name is its own key in the known set, so it needs no parsing."
  [p]
  (when (and (sequential? p) (= 2 (count p)) (keyword? (first p)))
    (first p)))

(defn routable?
  "Whether KNOWN admits this provider spelling.

   A flat name must be known itself. A [vendor substrate] pair is judged on
   its VENDOR alone, because whether that vendor is reachable on the requested
   SUBSTRATE is the resolver's question, not this gate's. Judging the raw pair
   here is what refused [:anthropic :oauth] as :wave/unknown-provider and so
   kept every pair-spelled member from ever reaching the resolver; judging the
   substrate here as well would refuse [:groq :oauth] as unknown rather than
   as :provider/substrate-unavailable, which is a different and less honest
   answer."
  [known p]
  (if-let [v (pair-vendor p)]
    (contains? known v)
    (contains? known p)))

(defn validate-wave-spec
  "Pure given `known-providers`. Return an ok Result wrapping the expanded
   member descriptors, or an err when the spec is unroutable.

   Guards, in order:
     :wave/no-providers          - empty/absent :providers
     :wave/unknown-provider      - a :provider the host cannot route. Refused
                                   HERE, before any member spawns: a member
                                   carrying an unroutable provider dies on its
                                   first turn, and the wave then reports N dead
                                   lings instead of one bad argument.
                                   Carries :unknown and :available. A member
                                   naming no provider but a :model is left to
                                   the resolver, which reads the vendor off
                                   the model.

   The Anthropic profile rule is not judged here: it applies to the resolved
   route [:anthropic :oauth-direct], so `provider.wave/resolve-members`
   applies it after resolution (`plan-ling-wave` carries the spec's
   :allow-shared-profile? onto each member for it).

   The 1-arity reads the known set from both substrate sources; the 2-arity
   takes it as an argument so a caller (or a test) can validate against a set
   it owns."
  ([spec] (validate-wave-spec spec (default-known-providers)))
  ([{:keys [providers] :as spec} known-providers]
   (let [members (normalize-providers providers)
         known   (set known-providers)
         unknown (into [] (comp (remove #(and (nil? (:provider %)) (some? (:model %))))
                                (map :provider)
                                (remove #(routable? known %))
                                (distinct))
                       members)]
     (cond
       (empty? members)
       (r/err :wave/no-providers {:spec spec})

       (seq unknown)
       (r/err :wave/unknown-provider
              {:unknown   unknown
               :available (vec (sort known))})

       :else
       (r/ok members)))))

(defn plan-ling-wave
  "Pure. Expand a wave-spec into a seq of member descriptors.

   Input:
     {:task     \"…\"            ;; single task (replicate/zip fallback)
      :tasks    [\"…\" …]        ;; task set (spread/zip)
      :providers [{:provider :model? :profile? :count? :auth?} …]
      :strategy :wave/replicate | :wave/spread | :wave/zip
      :allow-shared-profile? bool}

   Output: [{:provider :model? :profile? :task} …], each member carrying
   :allow-shared-profile? true when the spec says so (the resolver's
   profile rule reads it).
     :replicate — the single :task run by every expanded member.
     :spread    — :tasks round-robined across expanded members.
     :zip       — members paired 1:1 with :tasks (shorter wins)."
  [{:keys [task tasks providers strategy allow-shared-profile?]}]
  (let [members (cond->> (normalize-providers providers)
                  allow-shared-profile? (mapv #(assoc % :allow-shared-profile? true)))
        strat   (ws/->strategy strategy)]
    (adt-case ws/WaveStrategy strat
      :wave/replicate
      (mapv #(assoc % :task task) members)

      :wave/spread
      (let [ts (vec (or (seq tasks) [task]))]
        (mapv (fn [m i] (assoc m :task (nth ts (mod i (count ts)))))
              members (range)))

      :wave/zip
      (let [ts (vec (or (seq tasks) [task]))]
        (mapv (fn [m t] (assoc m :task t)) members ts)))))

(defn shared-profile-refusal
  "nil, or :wave/anthropic-no-profile naming the UNROUTED members (no
   :provider/ref) whose planned :provider is the source of a route table T
   marks :profile-required? (`vendors/profile-required-sources`) and that
   carry no :profile and no :allow-shared-profile?. A wave with no resolver
   runs such a member on the process-wide credential store, which a 401
   refresh would disturb for every other default-profile ling. A routed wave
   applies the same rule to its resolved route (provider.wave/profile-refusal).
   The 1-arity reads the seed table."
  ([members] (shared-profile-refusal vendors/seed-table members))
  ([t members]
   (let [sources   (vendors/profile-required-sources t)
         offenders (into [] (keep-indexed
                             (fn [i m]
                               (when (and (contains? sources (:provider m))
                                          (nil? (:provider/ref m))
                                          (nil? (:profile m))
                                          (not (:allow-shared-profile? m)))
                                 i)))
                         members)]
     (when (seq offenders)
       (r/err :wave/anthropic-no-profile {:offenders offenders})))))
