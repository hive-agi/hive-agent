(ns hive-agent.kg.store.datalevin
  "Datalevin-backed conversational KG store.

   Persistent per-agent KG that survives restarts.
   Each agent gets its own Datalevin DB at /tmp/{agent-id}/conv-kg.

   Schema uses explicit :db/valueType (Datalevin requirement).
   Node metadata stored as EDN string to avoid schema explosion.

   Reference: hive-mcp/knowledge_graph/store/datalevin.clj"
  (:require [datalevin.core :as dtlv]
            [hive-agent.kg.protocols :as proto]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [hive-agent.kg.schema :as kgschema]
            [malli.core :as m]))

;; =============================================================================
;; Schema
;; =============================================================================

(def conv-kg-schema
  "Datalevin schema for conversational KG nodes and edges."
  {:node/id        {:db/unique    :db.unique/identity
                    :db/valueType :db.type/string}
   :node/type      {:db/valueType :db.type/keyword}
   :node/content   {:db/valueType :db.type/string}
   :node/turn      {:db/valueType :db.type/long}
   :node/timestamp {:db/valueType :db.type/long}
   :node/meta-edn  {:db/valueType :db.type/string}
   :edge/id        {:db/unique    :db.unique/identity
                    :db/valueType :db.type/string}
   :edge/from      {:db/valueType :db.type/string}
   :edge/to        {:db/valueType :db.type/string}
   :edge/relation  {:db/valueType :db.type/keyword}
   :stats/id       {:db/unique    :db.unique/identity
                    :db/valueType :db.type/string}
   :stats/total-nodes      {:db/valueType :db.type/long}
   :stats/total-edges      {:db/valueType :db.type/long}
   :stats/turns-compressed {:db/valueType :db.type/long}})

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- ensure-db-path! [db-path]
  (when (str/blank? db-path)
    (throw (ex-info "db-path cannot be blank" {})))
  (let [f (io/file db-path)]
    (.mkdirs f)
    db-path))

(defn- node-id [node-count node-type turn]
  (kgschema/node-id node-count node-type turn))

(defn- edge-id [from-id to-id relation]
  (str from-id "->" (name relation) "->" to-id))

(defn- node->map
  "Convert a pulled Datalevin entity to a node map matching AtomStore format."
  [entity]
  (when entity
    {:id        (:node/id entity)
     :type      (:node/type entity)
     :content   (:node/content entity)
     :turn      (:node/turn entity)
     :timestamp (:node/timestamp entity)
     :meta      (if-let [edn (:node/meta-edn entity)]
                  (try (read-string edn) (catch Exception _ {}))
                  {})}))

(defn- edge->map
  "Convert a pulled Datalevin entity to an edge map matching AtomStore format."
  [entity]
  (when entity
    {:from     (:edge/from entity)
     :to       (:edge/to entity)
     :relation (:edge/relation entity)}))

(defn- get-stats-entity [conn]
  (let [db (dtlv/db conn)
        results (dtlv/q '[:find ?e
                          :where [?e :stats/id "conv-kg-stats"]]
                        db)]
    (when (seq results)
      (dtlv/entity db (ffirst results)))))

(defn- ensure-stats! [conn]
  (when-not (get-stats-entity conn)
    (dtlv/transact! conn [{:stats/id              "conv-kg-stats"
                           :stats/total-nodes      0
                           :stats/total-edges      0
                           :stats/turns-compressed 0}])))

(defn- count-nodes [conn]
  (let [db (dtlv/db conn)]
    (count (dtlv/q '[:find ?e :where [?e :node/id _]] db))))

;; =============================================================================
;; DatalevinConvStore Record
;; =============================================================================

(defrecord DatalevinConvStore [conn-atom db-path]
  proto/IConversationalKGStore

  ;; --- Mutations ---
  (add-node! [this type content turn]
    (proto/add-node! this type content turn {}))

  (add-node! [_ type content turn meta-data]
    (let [conn  @conn-atom
          nid   (node-id (count-nodes conn) type turn)
          node  {:node/id        nid
                 :node/type      type
                 :node/content   content
                 :node/turn      (long turn)
                 :node/timestamp (System/currentTimeMillis)
                 :node/meta-edn  (pr-str (or meta-data {}))}]
      (dtlv/transact! conn [node])
      ;; Increment stats
      (let [stats (get-stats-entity conn)]
        (when stats
          (dtlv/transact! conn [{:stats/id         "conv-kg-stats"
                                 :stats/total-nodes (inc (or (:stats/total-nodes stats) 0))}])))
      nid))

  (add-edge! [_ from-id to-id relation]
    (let [conn @conn-atom
          eid  (edge-id from-id to-id relation)]
      (dtlv/transact! conn [{:edge/id       eid
                             :edge/from     from-id
                             :edge/to       to-id
                             :edge/relation relation}])
      (let [stats (get-stats-entity conn)]
        (when stats
          (dtlv/transact! conn [{:stats/id        "conv-kg-stats"
                                 :stats/total-edges (inc (or (:stats/total-edges stats) 0))}])))))

  (mark-turn-compressed! [_]
    (let [conn  @conn-atom
          stats (get-stats-entity conn)]
      (when stats
        (dtlv/transact! conn [{:stats/id                "conv-kg-stats"
                               :stats/turns-compressed (inc (or (:stats/turns-compressed stats) 0))}]))))

  (gc-superseded! [this]
    (let [superseded (proto/get-superseded-nodes this)
          conn       @conn-atom
          removed    (count superseded)]
      (when (pos? removed)
        (doseq [nid superseded]
          (let [db (dtlv/db conn)
                results (dtlv/q '[:find ?e :in $ ?nid :where [?e :node/id ?nid]]
                                db nid)]
            (when (seq results)
              (dtlv/transact! conn [[:db/retractEntity (ffirst results)]]))))
        ;; Decrement stats/total-nodes to stay consistent
        (let [stats (get-stats-entity conn)]
          (when stats
            (dtlv/transact! conn [{:stats/id         "conv-kg-stats"
                                   :stats/total-nodes (max 0 (- (or (:stats/total-nodes stats) 0) removed))}]))))
      removed))

  ;; --- Queries ---
  (get-node [_ node-id]
    (if-let [conn @conn-atom]
      (let [db (dtlv/db conn)
            results (dtlv/q '[:find ?e :in $ ?nid :where [?e :node/id ?nid]]
                            db node-id)]
        (when (seq results)
          (node->map (dtlv/entity db (ffirst results)))))
      nil))

  (get-all-nodes [_]
    (if-let [conn @conn-atom]
      (let [db (dtlv/db conn)
            results (dtlv/q '[:find ?e :where [?e :node/id _]] db)]
        (map (fn [[eid]] (node->map (dtlv/entity db eid))) results))
      ()))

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
    (if-let [conn @conn-atom]
      (let [db (dtlv/db conn)
            results (dtlv/q '[:find ?e :in $ ?nid :where [?e :edge/from ?nid]]
                            db node-id)]
        (map (fn [[eid]] (edge->map (dtlv/entity db eid))) results))
      ()))

  (get-edges-to [_ node-id]
    (if-let [conn @conn-atom]
      (let [db (dtlv/db conn)
            results (dtlv/q '[:find ?e :in $ ?nid :where [?e :edge/to ?nid]]
                            db node-id)]
        (map (fn [[eid]] (edge->map (dtlv/entity db eid))) results))
      ()))

  (get-superseded-nodes [_]
    (if-let [conn @conn-atom]
      (let [db (dtlv/db conn)
            results (dtlv/q '[:find ?to
                              :where
                              [?e :edge/relation :supersedes]
                              [?e :edge/to ?to]]
                            db)]
        (set (map first results)))
      #{}))

  (store-stats [this]
    (if-let [conn @conn-atom]
      (let [stats (get-stats-entity conn)
            nodes (proto/get-all-nodes this)
            type-counts (frequencies (map :type nodes))]
        (merge {:total-nodes      (or (:stats/total-nodes stats) 0)
                :total-edges      (or (:stats/total-edges stats) 0)
                :turns-compressed (or (:stats/turns-compressed stats) 0)}
               {:node-type-counts type-counts
                :edge-count       (or (:stats/total-edges stats) 0)
                :unique-turns     (count (distinct (map :turn nodes)))}))
      {:closed? true}))

  ;; --- Lifecycle ---
  (close! [_]
    (when-let [conn @conn-atom]
      (try
        (dtlv/close conn)
        (catch Throwable _)))
    (reset! conn-atom nil)
    ;; Clean up temp directory
    (when (and db-path (str/starts-with? db-path "/tmp/"))
      (try
        (let [dir (io/file db-path)]
          (when (.exists dir)
            (doseq [f (reverse (file-seq dir))]
              (.delete f))))
        (catch Exception _)))))

;; =============================================================================
;; Factory
;; =============================================================================

(defn create-store
  "Create a Datalevin-backed conversational KG store.

   Options:
     :db-path — LMDB storage path (required)

   Returns IConversationalKGStore or throws on failure."
  [{:keys [db-path]}]
  (ensure-db-path! db-path)
  (let [conn (dtlv/get-conn db-path conv-kg-schema)
        store (->DatalevinConvStore (atom conn) db-path)]
    (ensure-stats! conn)
    store))

(m/=> create-store
  ;; A blank :db-path throws; the store is an LMDB-backed record. The output
  ;; generator is a bare protocol instance, so generating never opens LMDB.
  [:=> [:cat [:map [:db-path [:string {:min 1}]]]]
   [:fn {:error/message "an IConversationalKGStore"
         :gen/schema    :nil
         :gen/fmap      (fn [_] (reify proto/IConversationalKGStore))}
    #(satisfies? proto/IConversationalKGStore %)]])
