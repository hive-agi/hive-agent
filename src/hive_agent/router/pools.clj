(ns hive-agent.router.pools
  "Model pools and work-class mapping as pure config data.

   Defines the default pool topology (cheap, mid, frontier) and maps work
   classes to pools. Pure fns take the config map and merge user overrides
   over the defaults, so no filesystem or env is read here.

   Config keys consumed:
     [:router :pools]          map of pool-keyword -> [PoolMember ...]
     [:router :work-classes]   map of work-class-keyword -> pool-keyword

   PoolMembers are {:provider <string> :model <string> :weight <pos-int>}.

   The config map is the addon's config.edn content, keys [:router :pools]
   and [:router :work-classes]."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [malli.core :as m]))

;; ── Resource-backed defaults ─────────────────────────────────────────────────

(def defaults
  (delay (edn/read-string (slurp (io/resource "hive_agent/router/defaults.edn")))))

(defn default-pools
  []
  (:pools @defaults))

(defn default-work-classes
  []
  (:work-classes @defaults))

;; ── Schemas ──────────────────────────────────────────────────────────────────

(def PoolMember
  "A single model-pool entry: which provider, which model, and its weight
   (higher = more likely to be selected)."
  [:map
   [:provider :string]
   [:model :string]
   [:weight pos-int?]])

(def Pools
  "The full pool map: keys are pool keywords (:cheap, :mid, :frontier),
   values are vectors of PoolMember."
  [:map-of :keyword [:vector PoolMember]])

(def WorkClasses
  "Maps a work-class keyword to a pool keyword."
  [:map-of :keyword :keyword])

;; ── Public API ───────────────────────────────────────────────────────────────

(defn pools
  "Resolve the effective pools map from `config`.
   Merges config's [:router :pools] over `(default-pools)`."
  [config]
  (merge (default-pools) (get-in config [:router :pools])))

(defn work-classes
  "Resolve the effective work-class mapping from `config`.
   Merges config's [:router :work-classes] over `(default-work-classes)`."
  [config]
  (merge (default-work-classes) (get-in config [:router :work-classes])))

(defn pool-for
  "Resolve the pool for a `work-class` given `config`.

   Returns {:pool <pool-keyword> :members <vector of PoolMember>}.
   An unknown work class returns the :frontier pool (fail towards the
   expensive tier, never towards the cheap one).
   When the configured :frontier pool is empty, falls back to the default
   frontier pool so :members is never empty for a frontier resolution."
  [config work-class]
  (let [ps          (pools config)
        wanted      (get (work-classes config) work-class :frontier)
        chosen-mems (get ps wanted)
        ;; A work class mapped to a pool nobody declared, or to an emptied
        ;; pool, also goes to :frontier.
        pool-key    (if (seq chosen-mems) wanted :frontier)
        members     (get ps pool-key ())
        ;; When the resolved (or fallback) :frontier pool itself is empty
        ;; in config, fall through to the default frontier pool.
        members     (if (seq members) members (:frontier (default-pools)))]
    {:pool pool-key :members members}))

;; ── Contracts ────────────────────────────────────────────────────────────────

(def Config
  "The config map the lookups read; only [:router ...] is consulted."
  [:maybe [:map-of :any :any]])

(def PoolChoice
  "What `pool-for` answers."
  [:map [:pool :keyword] [:members [:vector PoolMember]]])

(m/=> pools [:=> [:cat Config] Pools])
(m/=> work-classes [:=> [:cat Config] WorkClasses])
(m/=> pool-for [:=> [:cat Config [:maybe :keyword]] PoolChoice])
