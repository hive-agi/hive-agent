;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.park-owner
  "Who owns an awaiter, as the park tool and `swarm await create` see it.

   A ling that parks is resumed under a NEW name: the await resumer names
   the successor <id>-w-<awaiter 8>-<attempt>
   (hive-mcp.await.resumers.hive-agent-run/successor-name), a respawn adds
   -r<n>, and the two chain. Its chat-point run is new as well, a child of
   the parked run. An awaiter the ling created before it parked still names
   the OLD ling id (or only the old run id). An exact match of owner
   :ling-id against the caller's current id therefore refused every second
   park: \"belongs to another ling\".

   A ling's LINEAGE is the set of identities it answers to:
     :ling-ids  its current id, plus the agent id recorded on every run
                above its chat-point run (the parent chain a resume records)
     :run-ids   its current chat-point run id, plus every run above it
   An awaiter is the caller's when its owner names any of them, or when the
   owner's ling id is a resume-name ancestor of the caller's current id (the
   fallback when the chat-point store cannot answer).

   Pure: the store walk is hive-agent.loop.chat-point/ancestry; this
   namespace only folds its answer."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-agent.loop.run-bounds :as run-bounds]
            [clojure.data.json :as json]
            [clojure.walk :as walk]))

(defn- text
  "`v` as a non-blank string (a keyword by its name), else nil."
  [v]
  (when (some? v)
    (let [s (if (keyword? v) (name v) (str v))]
      (when-not (str/blank? s) s))))

(def ^:private token
  ;; One resume suffix token: a generation (-wg<N>, a<k> on a re-driven
  ;; wake), the older await wake (-w-<awaiter 8>-<attempt>), a respawn (-r<n>).
  ;; Mirrors hive-mcp.await.lineage, which names the successors.
  "(?:-w-[A-Za-z0-9]{1,8}-\\d+|-wg\\d+(?:a\\d+)?|-r\\d+)")

(def ^:private tokens-re (re-pattern (str token "+")))

(def ^:private token-re (re-pattern token))

(def ^:private lineage-re
  (re-pattern (str "(.+?)((?:-w-[A-Za-z0-9]{1,8}-\\d+|-wg\\d+(?:a\\d+)?)" token "*)")))

(defn- tail-generation [tail]
  (reduce (fn [g t]
            (if-let [[_ n] (re-matches #"-wg(\d+)(?:a\d+)?" t)]
              (Long/parseLong n)
              (inc g)))
          0 (re-seq token-re tail)))

(defn root+generation
  "{:root r :generation n} of ling id `id` (root = what precedes the first
   -w-/-wg marker; an id with none is its own root at generation 0), or nil
   for a blank id. Pure."
  [id]
  (when-let [s (text id)]
    (if-let [[_ root tail] (re-matches lineage-re s)]
      {:root root :generation (tail-generation tail)}
      {:root s :generation 0})))

(defn successor-name
  "The name of the ling that continues `ling-id`'s parked run when its
   awaiter wakes it on `attempt` (default 1): the ROOT of `ling-id` (or
   \"await\") plus the next generation, <root>-wg<n>, and a<attempt> from the
   second attempt on. It is the name hive-mcp.await.lineage/successor-id
   mints (through hive-mcp.await.resumers.hive-agent-run/successor-name),
   computed here so a parked run's :outcome can name the successor that
   continues it (M4) without reaching into the host. `awaiter-id` is kept for
   the arity, as the host keeps it: the lineage lives in the chat-point
   ancestry, not the name. Pure."
  ([ling-id awaiter-id] (successor-name ling-id awaiter-id 1))
  ([ling-id _awaiter-id attempt]
   (let [{:keys [root generation]} (root+generation (or (text ling-id) "await"))
         k (long (or attempt 1))]
     (str root "-wg" (inc (long generation)) (when (> k 1) (str "a" k))))))

(defn resumed-from?
  "True when ling id `current` is a resume of `ancestor`: `ancestor`
   followed by one or more resume suffixes, or the same ROOT at the same or
   a later generation (so an awaiter made under X-w-a-1 is owned by X-w-b-1).
   A mere prefix and an earlier generation are not. Pure."
  [ancestor current]
  (let [a (text ancestor) c (text current)]
    (boolean
     (and a c (not= a c)
          (or (and (> (count c) (count a))
                   (str/starts-with? c a)
                   (re-matches tokens-re (subs c (count a))))
              (let [pa (root+generation a) pc (root+generation c)]
                (and (= (:root pa) (:root pc))
                     (pos? (:generation pa))
                     (>= (:generation pc) (:generation pa)))))))))

(defn lineage
  "The identities of the ling `ling-id` running chat-point run `run-id`,
   whose ancestor runs (nearest first, as chat-point/ancestry answers) are
   `ancestor-runs`: {:ling-id current :ling-ids #{...} :run-ids #{...}}.
   Pure."
  [ling-id run-id ancestor-runs]
  (let [current (text ling-id)]
    {:ling-id  current
     :ling-ids (into (if current #{current} #{})
                     (keep #(text (get-in % [:run/meta :agent-id])))
                     ancestor-runs)
     :run-ids  (into (if-let [r (text run-id)] #{r} #{})
                     (keep #(text (:run/id %)))
                     ancestor-runs)}))

(defn as-lineage
  "`who` as a lineage: a lineage map passes through, a ling id string is the
   lineage of that id alone. Pure."
  [who]
  (if (map? who) who (lineage who nil nil)))

(defn owns?
  "True when the awaiter `owner` map belongs to the caller `who` (a lineage
   map, or the bare id of a ling or a coordinator). Pure.

   - owner names a ling id: the caller's when that id is the caller's
     current id (a coordinator parking on the awaiter it created, e.g.
     coordinator:a0f8939d) or one it was resumed from (`resumed-from?`).
     hive-mcp's :parked listener arms by the same rule, so a park accepted
     here is always armed there.
   - owner names only a run id: the caller's when that run is its own or
     one above it in its chat-point lineage.
   - owner names neither: an unclaimed awaiter, typically one a coordinator
     created over MCP without ling_id. The parker claims it; the :parked
     listener arms an owner with no ling id for any shout, so this is the
     same rule on both sides. Before, it was refused for every caller."
  [who owner]
  (let [{:keys [ling-id run-ids]} (as-lineage who)
        owner-ling (text (:ling-id owner))
        owner-run  (text (:run-id owner))]
    (boolean
     (cond
       owner-ling (or (= owner-ling ling-id) (resumed-from? owner-ling ling-id))
       owner-run  (contains? (set run-ids) owner-run)
       :else      (some? ling-id)))))

;; =============================================================================
;; `swarm await create` from a ling
;; =============================================================================

(defn- command-text [args]
  (some-> (or (get args :command) (get args "command")) text str/trim))

(defn await-create?
  "True when the delegated call `tool-name`/`args` creates an awaiter:
   `swarm` with command `await create`, or `await` with command `create`.
   Pure."
  [tool-name args]
  (let [c (command-text args)]
    (boolean
     (and c (or (and (= "swarm" tool-name) (re-matches #"await\s+create" c))
                (and (= "await" tool-name) (= "create" c)))))))

(defn- given-ling-id
  "The ling id an await create names, from the flat `ling_id` or the
   `owner` object."
  [args]
  (let [owner (or (get args :owner) (get args "owner"))]
    (text (or (get args :ling_id) (get args "ling_id")
              (when (map? owner)
                (some #(get owner %) [:ling-id :ling_id "ling-id" "ling_id"]))))))

(defn- mine?
  "True when ling id `given` is blank or one of the caller's own names."
  [who given]
  (let [{:keys [ling-id ling-ids]} (as-lineage who)]
    (or (nil? given)
        (contains? (set ling-ids) given)
        (resumed-from? given ling-id))))

(defn children-refusal
  "Why a ling may not park while it holds live children, or nil when
   `child-ids` (the ids of its live children) is empty. A parked run hears
   nothing: a child that ends meanwhile shouts to a parent nobody is
   listening for, and the ending is lost until the parent resumes for some
   other reason. The refusal names the children and what to do instead.
   Pure."
  [child-ids]
  (let [ids (vec (sort (distinct (keep text child-ids))))]
    (when (seq ids)
      (str "park: refused, you still have " (count ids) " live "
           (if (= 1 (count ids)) "child" "children") " ("
           (str/join ", " (take 8 ids)) (when (> (count ids) 8) ", ...")
           "). A parked run hears nothing, so a child that ends while you are parked "
           "ends silently. Collect each child's result (`swarm agent collect`), or "
           "kill the ones you no longer need, then park. Continue working."))))

(def ^:private inherit-fields
  "What a successor inherits from the run that parked: the owner key, and
   every spelling a ling's own await create may already carry it under (the
   MCP flat params use snake_case, an owner object either)."
  [[:model [:model "model"] :model]
   [:provider [:provider "provider"] :provider]
   [:parent [:parent "parent"] :parent]
   [:project-id [:project-id "project-id" :project_id "project_id"] :project_id]])

(defn- inheritable
  "`defaults` reduced to the non-blank string or keyword values under the
   owner keys of `inherit-fields`. A provider OBJECT is not a name and is
   dropped. Pure."
  [defaults]
  (into {}
        (keep (fn [[k]]
                (let [v (get defaults k)]
                  (when (or (string? v) (keyword? v))
                    (when-let [t (text v)] [k t])))))
        inherit-fields))

(defn- run-owner-kind?
  "True when owner kind `k` is :hive-agent-run, the owner whose successor
   is spawned from the owner record alone. Like the host, it reads the kind
   with or without a leading colon. Pure."
  [k]
  (contains? #{"hive-agent-run" ":hive-agent-run"} (text k)))

(defn- named?
  "True when map `m` carries a non-blank value under any of `spellings`."
  [m spellings]
  (boolean (some #(text (get m %)) spellings)))

(defn- fill-owner
  "The owner object `owner` with each inherited value it does not name."
  [owner inherit]
  (reduce (fn [o [k spellings]]
            (if (and (contains? inherit k) (not (named? o spellings)))
              (assoc o k (get inherit k))
              o))
          owner
          (map (juxt first second) inherit-fields)))

(defn- fill-flat
  "The flat await-create `args` with each inherited value they do not name,
   under the MCP flat param names."
  [args inherit]
  (reduce (fn [a [k spellings flat]]
            (if (and (contains? inherit k) (not (named? a spellings)))
              (assoc a flat (get inherit k))
              a))
          args
          inherit-fields))

(defn stamp-create-args
  "`args` of an await create the ling `who` makes, owned by the ling as it
   is NOW: a blank ling id, or one naming an earlier name in its lineage, is
   set to the current id, so the :parked shout's ling id matches the owner
   when it arms. A ling id naming another ling is left alone (and refused
   at park). `cwd` fills a missing cwd, which the resumer needs to wake the
   run. Answers `args` unchanged when the caller has no ling id. Pure.

   `defaults` ({:model :provider :parent :project-id}, the run's own config)
   fills what a :hive-agent-run owner leaves out, so the successor the
   resumer spawns keeps the parked ling's model, provider, parent and
   project instead of the host defaults and a null parent. A value the
   ling wrote itself is never replaced, and another kind of owner is not
   given them."
  ([args who cwd] (stamp-create-args args who cwd nil))
  ([args who cwd defaults]
   (let [{:keys [ling-id]} (as-lineage who)
         owner   (or (get args :owner) (get args "owner"))
         inherit (inheritable defaults)]
     (if (or (nil? ling-id) (not (mine? who (given-ling-id args))))
       args
       (if (map? owner)
         (let [owner' (cond-> (-> (apply dissoc owner [:ling_id "ling_id" "ling-id"])
                                  (assoc :ling-id ling-id))
                        (and cwd (nil? (some #(text (get owner %)) [:cwd "cwd"])))
                        (assoc :cwd (str cwd))
                        (run-owner-kind? (some #(get owner %) [:kind "kind"]))
                        (fill-owner inherit))]
           (-> (dissoc args "owner") (assoc :owner owner')))
         (cond-> (-> (dissoc args "ling_id") (assoc :ling_id ling-id))
           (and cwd (nil? (text (or (get args :cwd) (get args "cwd")))))
           (assoc :cwd (str cwd))
           (run-owner-kind? (or (get args :owner_kind) (get args "owner_kind")))
           (fill-flat inherit)))))))

(defn- bounded
  "Owner fields `m` with the `bounds` of the ling that writes them: its
   recorded spawner under `spawner-key`, its grant, narrowed by the one `m`
   names, and for a ling with a grant the parent its successor is placed under
   (hive-agent.loop.run-bounds/parent-within). Pure."
  [m {:keys [grant spawned-by] :as bounds} spawner-key]
  (let [written (or (get m :grant) (get m "grant"))
        parent  (run-bounds/parent-within bounds nil)]
    (cond-> (dissoc m :spawned-by :spawned_by "spawned-by" "spawned_by")
      grant      (-> (dissoc "grant" :parent "parent")
                     (assoc :grant (run-bounds/narrower grant (when (map? written) written))))
      parent     (assoc :parent parent)
      spawned-by (assoc spawner-key spawned-by))))

(defn- field [args k] (or (get args k) (get args (name k))))

(defn- without [args k] (dissoc args k (name k)))

(defn- bare-key
  "Key `k` of a JSON object as the host reads it: a leading colon is dropped."
  [k]
  (keyword (str/replace k #"^:" "")))

(defn- one-kind
  "`bare-key` over the text keys of object `m`. Of several spellings of its kind
   the one that resumes a run is kept, so the object that is judged is the one
   that is handed on."
  [m]
  (let [run (some (fn [[k v]] (when (and (= :kind (bare-key k)) (run-owner-kind? v)) v)) m)]
    (cond-> (update-keys m bare-key) run (assoc :kind run))))

(defn- json-text
  "The object or array the text `v` holds, or nil when it is no such text."
  [v]
  (when (and (string? v) (re-find #"^\s*[\[{]" v))
    (try (walk/postwalk #(if (and (map? %) (every? string? (keys %))) (one-kind %) %)
                        (json/read-str v))
         (catch Exception _not-json nil))))

(defn- owner-of
  "The owner `args` name: an object as given or decoded from JSON text, else
   whatever is there."
  [args]
  (let [owner (field args :owner)
        data  (json-text owner)]
    (if (map? data) data owner)))

(defn- operations-of
  "The operations `args` name, as given or decoded from JSON text; nil for none."
  [args]
  (let [ops  (field args :operations)
        data (or (json-text ops) ops)]
    (when (sequential? data) data)))

(defn- late?
  "Is `v` filled in by the host when a batch runs, from an earlier operation?"
  [v]
  (and (string? v) (str/includes? v "$ref:")))

(defn- late-owner?
  "Would operation `op` create an awaiter whose owner nobody can read yet? A tool
   that is known to be another one takes no owner."
  [op]
  (let [tool (some-> (field op :tool) text str/lower-case)]
    (and (or (nil? tool) (late? tool) (contains? #{"swarm" "await" "multi"} tool))
         (or (late? (owner-of op)) (late? (field op :operations))))))

(defn- run-kind-under?
  "Does `m` name the kind of an owner that resumes a run under `k`, or one that
   an earlier operation fills in?"
  [m k]
  (let [kind (field m k)]
    (or (run-owner-kind? kind) (late? kind))))

(defn- own-run-owner?
  "`run-owner?` of the call itself, its operations left out. The `owner` and the
   flat params both count: which of them the host reads depends on the route."
  [args]
  (let [owner (owner-of args)]
    (or (run-kind-under? args :owner_kind)
        (and (map? owner) (run-kind-under? owner :kind)))))

(defn run-owner?
  "Do the call `args` describe an awaiter owner that resumes a run: as an `owner`
   object, or its JSON text, by a flat owner_kind, or in one of their
   `operations`? One that an earlier operation fills in counts as well. Pure."
  [args]
  (boolean
   (or (own-run-owner? args)
       (some #(and (map? %) (or (late-owner? %) (run-owner? %))) (operations-of args)))))

(defn- bound-own-owner [args bounds]
  (let [owner (owner-of args)]
    (cond-> args
      (run-kind-under? args :owner_kind)
      (bounded bounds :spawned_by)
      (and (map? owner) (run-kind-under? owner :kind))
      (-> (without :owner) (assoc :owner (bounded owner bounds :spawned-by))))))

(defn bound-owner-args
  "The call `args` with every owner they describe that resumes a run held to
   `bounds` ({:grant :spawned-by :parent}, hive-agent.loop.run-bounds/of), in
   their `operations` as well. A ling with a grant hands on no owner that an
   earlier operation would fill in. Any other args, or nil bounds, unchanged.
   Pure."
  [args bounds]
  (if-not (and bounds (run-owner? args))
    args
    (letfn [(readable [op]
              (reduce (fn [op k] (cond-> op (late? (field op k)) (without k)))
                      op (when (and (:grant bounds) (late-owner? op)) [:owner :operations])))
            (bound-op [op]
              (if (map? op) (bound-owner-args (readable op) bounds) op))]
      (let [args (bound-own-owner args bounds)
            ops  (operations-of args)]
        (cond-> args
          ops (-> (without :operations) (assoc :operations (mapv bound-op ops))))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def IdIn
  "An identity as callers hand it over: `text` reads a string, a keyword by
   its name, or any other scalar by `str`; nil and blank read as no id."
  [:maybe [:or :string :keyword :int :uuid]])

(def Lineage
  "What `lineage` answers: the current id and every name and run the ling
   answers to, each a non-blank string."
  [:map
   [:ling-id [:maybe :string]]
   [:ling-ids [:set :string]]
   [:run-ids [:set :string]]])

(def LineageIn
  "A lineage as a caller may pass it on (the bridge widens one it read from a
   ctx): open, every key optional."
  [:map
   [:ling-id {:optional true} [:maybe :string]]
   [:ling-ids {:optional true} [:maybe [:or [:set :string] [:sequential :string]]]]
   [:run-ids {:optional true} [:maybe [:or [:set :string] [:sequential :string]]]]])

(def Who
  "The caller: a lineage map, or the bare id of a ling or a coordinator."
  [:or LineageIn IdIn])

(def AncestorRun
  "A chat-point run as hive-agent.loop.chat-point/ancestry answers it, as
   far as this namespace reads it."
  [:map
   [:run/id {:optional true} IdIn]
   [:run/meta {:optional true} [:maybe [:map [:agent-id {:optional true} IdIn]]]]])

(def Owner
  "An awaiter's :owner as the host registry keeps it (nil when unowned)."
  [:maybe [:map
           [:ling-id {:optional true} IdIn]
           [:run-id {:optional true} IdIn]]])

(m/=> resumed-from? [:=> [:cat IdIn IdIn] :boolean])
(m/=> root+generation [:=> [:cat IdIn] [:maybe [:map [:root :string] [:generation :int]]]])
(m/=> successor-name [:function
                      [:=> [:cat IdIn IdIn] :string]
                      [:=> [:cat IdIn IdIn [:maybe :int]] :string]])
(m/=> lineage [:=> [:cat IdIn IdIn [:maybe [:sequential AncestorRun]]] Lineage])
(m/=> as-lineage [:=> [:cat Who] LineageIn])
(m/=> owns? [:=> [:cat Who Owner] :boolean])
(m/=> await-create? [:=> [:cat [:maybe :string] [:maybe :map]] :boolean])
(m/=> children-refusal [:=> [:cat [:maybe [:sequential IdIn]]] [:maybe :string]])

(def OwnerDefaults
  "The run's own config an await create inherits into its owner, each value
   a name (a string or keyword); anything else is ignored."
  [:maybe [:map-of :keyword :any]])

(m/=> stamp-create-args [:function
                         [:=> [:cat :map Who :any] :map]
                         [:=> [:cat :map Who :any OwnerDefaults] :map]])
(m/=> run-owner? [:=> [:cat :map] :boolean])
(m/=> bound-owner-args [:=> [:cat :map [:maybe [:map
                                                [:grant {:optional true} run-bounds/Wire]
                                                [:spawned-by {:optional true} [:maybe :string]]
                                                [:parent {:optional true} [:maybe :string]]]]]
                        :map])
