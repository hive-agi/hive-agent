(ns hive-agent.kg.store
  "Per-agent Knowledge Graph store for KG-Compression FSM.

   Supports two backends via IConversationalKGStore protocol:
   - :atom     — In-memory AtomStore (default, fast, no persistence)
   - :datalevin — Persistent DatalevinConvStore (survives restarts)

   Public API functions accept either:
   - An IConversationalKGStore implementation (protocol dispatch)
   - A plain atom (legacy backward compat during migration)

   Node types:
   - :file-state     — File path + content summary (from read_file)
   - :search-result  — Pattern + matches (from grep/glob)
   - :command-result  — Command + output summary (from bash)
   - :file-mutation   — File path + what changed (from file_write)
   - :reasoning       — LLM conclusions/analysis (from assistant content)
   - :decision        — A choice the agent made
   - :tool-result     — Generic tool result
   - :task-context    — The original task + system prompt info

   Edge relations:
   - :derived-from  — Node B was derived from Node A's data
   - :modifies      — Node B modifies state established by Node A
   - :depends-on    — Node B depends on Node A
   - :supersedes    — Node B replaces Node A (newer file state, etc.)"
  (:require [clojure.string :as str]
            [hive-agent.kg.protocols :as proto]
            [hive-agent.kg.schema :as kgschema]
            [malli.core :as m]
            [hive-system.pattern.core :as pattern]))

;; =============================================================================
;; Node ID Generation
;; =============================================================================

(defn- generate-node-id
  "A store-unique node id via `hive-agent.kg.schema/node-id`."
  [node-count node-type turn]
  (kgschema/node-id node-count node-type turn))

(def ^:private legacy-node-index-pattern
  (pattern/register-pattern!
   #:pattern{:id :hive-agent.kg/legacy-node-index
             :expr "-t-?\\d+-(\\d+)(?:-[0-9a-fA-F]{8})?$"}))

(defn- next-node-index
  "Seed old snapshots without rewriting their nodes or edges."
  [s]
  (or (:next-node-id s)
      (inc (reduce (fn [highest [id node]]
                     (if-let [index (or (:index node)
                                       (some-> (pattern/find-first :hive-agent.kg/legacy-node-index id)
                                               :ok :match/groups first Long/parseLong))]
                       (max highest index)
                       highest))
                   -1 (:nodes s)))))

(defn- insert-node!
  [state type content turn meta-data]
  (let [result (volatile! nil)]
    (swap! state
           (fn [s]
             (let [index   (next-node-index s)
                   node-id (generate-node-id index type turn)
                   node    {:id        node-id
                            :index     index
                            :type      type
                            :content   content
                            :turn      turn
                            :timestamp (System/currentTimeMillis)
                            :meta      (or meta-data {})}]
               (vreset! result node-id)
               (-> s
                   (assoc :next-node-id (inc index))
                   (assoc-in [:nodes node-id] node)
                   (update-in [:stats :total-nodes] inc)))))
    @result))

;; =============================================================================
;; AtomStore — In-Memory Implementation
;; =============================================================================

(defrecord AtomStore [state]
  proto/IConversationalKGStore

  ;; --- Mutations ---
  (add-node! [_ type content turn]
    (proto/add-node! _ type content turn {}))

  (add-node! [_ type content turn meta-data]
    (insert-node! state type content turn meta-data))

  (add-edge! [_ from-id to-id relation]
    (swap! state (fn [s]
                   (-> s
                       (update :edges conj {:from from-id :to to-id :relation relation})
                       (update-in [:stats :total-edges] inc)))))

  (mark-turn-compressed! [_]
    (swap! state update-in [:stats :turns-compressed] inc))

  (gc-superseded! [this]
    (let [superseded (proto/get-superseded-nodes this)
          removed    (count superseded)]
      (when (pos? removed)
        (swap! state (fn [s]
                       (-> s
                           (update :nodes #(apply dissoc % superseded))
                           (update-in [:stats :total-nodes] - removed)))))
      removed))

  ;; --- Queries ---
  (get-node [_ node-id]
    (get-in @state [:nodes node-id]))

  (get-all-nodes [_]
    (vals (:nodes @state)))

  (get-nodes-by-type [this node-type]
    (->> (proto/get-all-nodes this)
         (filter #(= node-type (:type %)))
         (sort-by :turn >)))

  (get-nodes-since-turn [this min-turn]
    (->> (proto/get-all-nodes this)
         (filter #(>= (:turn %) min-turn))
         (sort-by :turn)))

  (get-recent-nodes [this n]
    (->> (proto/get-all-nodes this)
         (sort-by :timestamp >)
         (take n)))

  (get-latest-file-states [this]
    (->> (proto/get-nodes-by-type this :file-state)
         (reduce (fn [acc node]
                   (let [path (get-in node [:meta :path])]
                     (if (and path (not (contains? acc path)))
                       (assoc acc path node)
                       acc)))
                 {})))

  (get-edges-from [_ node-id]
    (filter #(= node-id (:from %)) (:edges @state)))

  (get-edges-to [_ node-id]
    (filter #(= node-id (:to %)) (:edges @state)))

  (get-superseded-nodes [_]
    (->> (:edges @state)
         (filter #(= :supersedes (:relation %)))
         (map :to)
         (set)))

  (store-stats [this]
    (let [s @state
          nodes (vals (:nodes s))
          type-counts (frequencies (map :type nodes))]
      (merge (:stats s)
             {:node-type-counts type-counts
              :edge-count       (count (:edges s))
              :unique-turns     (count (distinct (map :turn nodes)))})))

  ;; --- Lifecycle ---
  (close! [_]
    ;; No-op for atom store
    nil))

;; =============================================================================
;; Store Detection
;; =============================================================================

(defn- protocol-store?
  "Check if store implements IConversationalKGStore."
  [store]
  (satisfies? proto/IConversationalKGStore store))

;; =============================================================================
;; Legacy Atom Helpers (for backward compat with plain atoms)
;; =============================================================================

(defn- legacy-add-node! [store node-type content turn meta-data]
  (insert-node! store node-type content turn meta-data))

;; =============================================================================
;; Store Creation
;; =============================================================================

(defn create-store
  "Create a new per-agent KG store.

   Options:
     :backend  — :atom (default), :datalevin or :datahike
     :db-path  — persistent DB path (required for :datalevin; optional for :datahike)

   Returns an IConversationalKGStore implementation.

   For backward compatibility, returns AtomStore for :atom backend.
   Persistent backends require their adapter namespaces on classpath.

   An unrecognised backend throws `:kg-store/unknown-backend` naming the
   supported set, rather than the bare 'No matching clause' a `case` default
   would produce — this has the widest fan-in of anything in the namespace."
  ([]
   (create-store {:backend :atom}))
  ([{:keys [backend db-path] :or {backend :atom}}]
   (case backend
     :atom
     (->AtomStore (atom {:nodes  {}
                         :edges  []
                         :next-node-id 0
                         :stats  {:total-nodes 0
                                  :total-edges 0
                                  :turns-compressed 0}}))

     :datalevin
     (if-let [create-fn (try
                          (requiring-resolve 'hive-agent.kg.store.datalevin/create-store)
                          (catch Exception _ nil))]
       (create-fn {:db-path db-path})
       (throw (ex-info "Datalevin backend not available. Check classpath."
                       {:backend backend :db-path db-path})))

     :datahike
     (if-let [create-fn (try
                          (requiring-resolve 'hive-agent.kg.store.datahike/create-store)
                          (catch Exception _ nil))]
       (create-fn {:db-path db-path})
       (throw (ex-info "Datahike backend not available. Check classpath."
                       {:backend backend :db-path db-path})))

     (throw (ex-info (str "Unknown KG store backend " (pr-str backend)
                          " — supported: " (pr-str (sort kgschema/backends)))
                     {:reason    :kg-store/unknown-backend
                      :backend   backend
                      :supported kgschema/backends})))))

(def ^:private Store
  "What every public fn here accepts as `store`: an IConversationalKGStore, or
   the legacy plain atom. Generates a fresh in-memory AtomStore."
  [:fn {:error/message "an IConversationalKGStore or a legacy store atom"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (create-store))}
   #(or (protocol-store? %) (instance? clojure.lang.IAtom %))])

(def ^:private StoredNode
  "A node as a store hands it back. CORRECTED from KgNode: nodes of an old
   snapshot loaded into an AtomStore carry no :timestamp / :meta, and any
   keyword is a storable :type."
  [:map {:closed false}
   [:id :string]
   [:type [:or kgschema/NodeType :keyword]]
   [:content {:optional true} :any]
   [:turn :int]
   [:timestamp {:optional true} :int]
   [:meta {:optional true} :map]])

(m/=> create-store
  ;; :backend is read by a case whose default throws :kg-store/unknown-backend,
  ;; so any value is accepted on the way in.
  [:function
   [:=> [:cat] Store]
   [:=> [:cat [:map
               [:backend {:optional true} [:any {:gen/elements [:atom]}]]
               [:db-path {:optional true} [:maybe :string]]]]
    Store]])

;; =============================================================================
;; Public API — Dual-dispatch (protocol or legacy atom)
;; =============================================================================

(defn add-node!
  "Add a node to the KG store. Returns the node ID."
  ([store node-type content turn]
   (add-node! store node-type content turn {}))
  ([store node-type content turn meta-data]
   (if (protocol-store? store)
     (proto/add-node! store node-type content turn meta-data)
     (legacy-add-node! store node-type content turn meta-data))))

(defn add-edge!
  "Add a directed edge between two nodes."
  [store from-id to-id relation]
  (if (protocol-store? store)
    (proto/add-edge! store from-id to-id relation)
    (swap! store (fn [s]
                   (-> s
                       (update :edges conj {:from from-id :to to-id :relation relation})
                       (update-in [:stats :total-edges] inc))))))

(defn mark-turn-compressed!
  "Increment the turns-compressed counter."
  [store]
  (if (protocol-store? store)
    (proto/mark-turn-compressed! store)
    (swap! store update-in [:stats :turns-compressed] inc)))

(defn get-node
  "Get a single node by ID. Returns nil if not found."
  [store node-id]
  (if (protocol-store? store)
    (proto/get-node store node-id)
    (get-in @store [:nodes node-id])))

(defn get-all-nodes
  "Get all nodes as a sequence of node maps."
  [store]
  (if (protocol-store? store)
    (proto/get-all-nodes store)
    (vals (:nodes @store))))

(m/=> mark-turn-compressed!
  ;; The backend's own write receipt (the new atom state, a tx report, nil).
  [:=> [:cat Store] :any])
(m/=> get-nodes-by-type [:=> [:cat Store :keyword] [:sequential StoredNode]])
(m/=> get-nodes-since-turn [:=> [:cat Store :int] [:sequential StoredNode]])
(m/=> get-recent-nodes [:=> [:cat Store [:int {:min 0}]] [:sequential StoredNode]])
(m/=> get-latest-file-states [:=> [:cat Store] [:map-of :any StoredNode]])
(m/=> get-edges-from [:=> [:cat Store :string] [:sequential kgschema/KgEdge]])
(m/=> get-edges-to [:=> [:cat Store :string] [:sequential kgschema/KgEdge]])
(m/=> get-superseded-nodes [:=> [:cat Store] [:set :string]])
(m/=> gc-superseded! [:=> [:cat Store] [:int {:min 0}]])
(m/=> close! [:=> [:cat [:or Store :any]] :nil])

(defn get-nodes-by-type
  "Get all nodes of a specific type, sorted by turn (most recent first)."
  [store node-type]
  (if (protocol-store? store)
    (proto/get-nodes-by-type store node-type)
    (->> (get-all-nodes store)
         (filter #(= node-type (:type %)))
         (sort-by :turn >))))

(defn get-nodes-since-turn
  "Get all nodes from turn N onwards, sorted by turn."
  [store min-turn]
  (if (protocol-store? store)
    (proto/get-nodes-since-turn store min-turn)
    (->> (get-all-nodes store)
         (filter #(>= (:turn %) min-turn))
         (sort-by :turn))))

(defn get-recent-nodes
  "Get the N most recent nodes across all types."
  [store n]
  (if (protocol-store? store)
    (proto/get-recent-nodes store n)
    (->> (get-all-nodes store)
         (sort-by :timestamp >)
         (take n))))

(defn get-latest-file-states
  "Get the most recent :file-state node for each unique file path.
   Returns a map of {path -> node}."
  [store]
  (if (protocol-store? store)
    (proto/get-latest-file-states store)
    (->> (get-nodes-by-type store :file-state)
         (reduce (fn [acc node]
                   (let [path (get-in node [:meta :path])]
                     (if (and path (not (contains? acc path)))
                       (assoc acc path node)
                       acc)))
                 {}))))

(defn get-edges-from
  "Get all edges originating from a node."
  [store node-id]
  (if (protocol-store? store)
    (proto/get-edges-from store node-id)
    (filter #(= node-id (:from %)) (:edges @store))))

(defn get-edges-to
  "Get all edges pointing to a node."
  [store node-id]
  (if (protocol-store? store)
    (proto/get-edges-to store node-id)
    (filter #(= node-id (:to %)) (:edges @store))))

(defn get-superseded-nodes
  "Get node IDs that have been superseded by newer nodes."
  [store]
  (if (protocol-store? store)
    (proto/get-superseded-nodes store)
    (->> (:edges @store)
         (filter #(= :supersedes (:relation %)))
         (map :to)
         (set))))

(defn store-stats
  "Get store statistics."
  [store]
  (if (protocol-store? store)
    (proto/store-stats store)
    (let [s @store
          nodes (vals (:nodes s))
          type-counts (frequencies (map :type nodes))]
      (merge (:stats s)
             {:node-type-counts type-counts
              :edge-count       (count (:edges s))
              :unique-turns     (count (distinct (map :turn nodes)))}))))

(defn gc-superseded!
  "Remove nodes that have been superseded.
   Returns count of removed nodes."
  [store]
  (if (protocol-store? store)
    (proto/gc-superseded! store)
    (let [superseded (get-superseded-nodes store)
          removed    (count superseded)]
      (when (pos? removed)
        (swap! store (fn [s]
                       (-> s
                           (update :nodes #(apply dissoc % superseded))
                           (update-in [:stats :total-nodes] - removed)))))
      removed)))

(defn close!
  "Release store resources."
  [store]
  (when (protocol-store? store)
    (proto/close! store)))

;; =============================================================================
;; Contracts — inert data until a scoped malli.instrument enables them
;; =============================================================================

(m/=> add-node!
  ;; CORRECTED: any keyword is stored (kg.schema says so; the epoch strategy
  ;; stores :finding). NodeType first so the generator favours known types.
  [:function
   [:=> [:cat :any [:or kgschema/NodeType :keyword] :any :int] :string]
   [:=> [:cat :any [:or kgschema/NodeType :keyword] :any :int :map] :string]])
(m/=> add-edge! [:=> [:cat :any :string :string kgschema/EdgeRelation] :any])
(m/=> store-stats
  ;; CORRECTED: a closed persistent store answers {:closed? true}.
  [:=> [:cat :any] [:or kgschema/StoreStats [:map [:closed? [:= true]]]]])
(m/=> get-node [:=> [:cat :any :string] [:maybe StoredNode]])
(m/=> get-all-nodes
  ;; CORRECTED: an empty AtomStore answers (vals {}) = nil, not [].
  [:=> [:cat :any] [:maybe [:sequential StoredNode]]])
