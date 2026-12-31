(ns hive-agent.kg.store.datahike
  "Datahike-backed conversational KG store, isolated by agent database."
  (:require [clojure.edn :as edn]
            [datahike.api :as d]
            [hive-agent.kg.protocols :as proto]
            [hive-agent.kg.schema :as kgschema]
            [hive-agent.kg.store.datalevin :as datalevin]
            [malli.core :as m]))

(defn- schema-tx []
  (mapv (fn [[ident spec]]
          (merge {:db/ident ident :db/cardinality :db.cardinality/one} spec))
        datalevin/conv-kg-schema))

(defn- entities [conn attr]
  (let [db @conn]
    (mapv (fn [[eid]] (d/pull db '[*] eid))
          (d/q '[:find ?e :in $ ?attr :where [?e ?attr _]] db attr))))

(defn- entity-by [conn attr value]
  (let [db @conn]
    (when-let [eid (ffirst (d/q '[:find ?e :in $ ?attr ?value
                                  :where [?e ?attr ?value]] db attr value))]
      (d/pull db '[*] eid))))

(defn- node->map [entity]
  (when entity
    {:id (:node/id entity)
     :type (:node/type entity)
     :content (:node/content entity)
     :turn (:node/turn entity)
     :timestamp (:node/timestamp entity)
     :meta (if-let [s (:node/meta-edn entity)]
             (try (edn/read-string s) (catch Exception _ {})) {})}))

(defn- edge->map [entity]
  {:from (:edge/from entity) :to (:edge/to entity)
   :relation (:edge/relation entity)})

(defn- stats-entity [conn]
  (entity-by conn :stats/id "conv-kg-stats"))

(defn- stats-update! [conn field f]
  (let [current (get (stats-entity conn) field 0)]
    (d/transact conn [{:stats/id "conv-kg-stats" field (f current)}])))

(defrecord DatahikeConvStore [conn-atom config lock]
  proto/IConversationalKGStore
  (add-node! [this type content turn]
    (proto/add-node! this type content turn {}))
  (add-node! [_ type content turn meta-data]
    (locking lock
      (let [conn @conn-atom
            nid (kgschema/node-id (count (entities conn :node/id)) type turn)]
        (d/transact conn [{:node/id nid :node/type type :node/content content
                           :node/turn (long turn) :node/timestamp (System/currentTimeMillis)
                           :node/meta-edn (pr-str (or meta-data {}))}])
        (stats-update! conn :stats/total-nodes inc)
        nid)))
  (add-edge! [_ from-id to-id relation]
    (locking lock
      (let [conn @conn-atom
            eid (str from-id "->" (name relation) "->" to-id)]
        (d/transact conn [{:edge/id eid :edge/from from-id
                           :edge/to to-id :edge/relation relation}])
        (stats-update! conn :stats/total-edges inc))))
  (mark-turn-compressed! [_]
    (locking lock (stats-update! @conn-atom :stats/turns-compressed inc)))
  (gc-superseded! [this]
    (locking lock
      (let [conn @conn-atom
            ids (proto/get-superseded-nodes this)
            eids (keep (fn [id] (:db/id (entity-by conn :node/id id))) ids)
            removed (count eids)]
        (when (pos? removed)
          (d/transact conn (mapv (fn [eid] [:db/retractEntity eid]) eids))
          (stats-update! conn :stats/total-nodes #(max 0 (- % removed))))
        removed)))
  (get-node [_ node-id]
    (when-let [conn @conn-atom]
      (node->map (entity-by conn :node/id node-id))))
  (get-all-nodes [_]
    (if-let [conn @conn-atom]
      (mapv node->map (entities conn :node/id)) []))
  (get-nodes-by-type [this node-type]
    (->> (proto/get-all-nodes this) (filter #(= node-type (:type %)))
         (sort-by :turn >)))
  (get-nodes-since-turn [this min-turn]
    (->> (proto/get-all-nodes this) (filter #(>= (:turn %) min-turn))
         (sort-by :turn)))
  (get-recent-nodes [this n]
    (->> (proto/get-all-nodes this) (sort-by :timestamp >) (take n)))
  (get-latest-file-states [this]
    (reduce (fn [acc node]
              (let [path (get-in node [:meta :path])]
                (if (and path (not (contains? acc path)))
                  (assoc acc path node) acc)))
            {} (proto/get-nodes-by-type this :file-state)))
  (get-edges-from [_ node-id]
    (if-let [conn @conn-atom]
      (->> (entities conn :edge/id)
           (filter #(= node-id (:edge/from %))) (mapv edge->map)) []))
  (get-edges-to [_ node-id]
    (if-let [conn @conn-atom]
      (->> (entities conn :edge/id)
           (filter #(= node-id (:edge/to %))) (mapv edge->map)) []))
  (get-superseded-nodes [_]
    (if-let [conn @conn-atom]
      (->> (entities conn :edge/id)
           (filter #(= :supersedes (:edge/relation %)))
           (map :edge/to) set) #{}))
  (store-stats [this]
    (if-let [conn @conn-atom]
      (let [stats (stats-entity conn)
            nodes (proto/get-all-nodes this)]
        {:total-nodes (or (:stats/total-nodes stats) 0)
         :total-edges (or (:stats/total-edges stats) 0)
         :turns-compressed (or (:stats/turns-compressed stats) 0)
         :node-type-counts (frequencies (map :type nodes))
         :edge-count (or (:stats/total-edges stats) 0)
         :unique-turns (count (distinct (map :turn nodes)))})
      {:closed? true}))
  (close! [_]
    (when-let [conn @conn-atom]
      (d/release conn)
      (reset! conn-atom nil))))

(defn create-store
  "Open an isolated Datahike conversational KG. :db-path selects file storage;
   absent :db-path selects a fresh in-memory database. Caller closes the store."
  [{:keys [db-path]}]
  (let [config (if db-path
                 ;; Datahike requires a store :id; derive it from the path so
                 ;; reopening the same per-agent directory finds the same DB.
                 {:store {:backend :file :path db-path
                          :id (java.util.UUID/nameUUIDFromBytes (.getBytes ^String db-path "UTF-8"))}
                  :schema-flexibility :write}
                 {:store {:backend :memory :id (random-uuid)}
                  :schema-flexibility :write})]
    (when-not (d/database-exists? config)
      (d/create-database config))
    (let [conn (d/connect config)]
      (try
        (d/transact conn (schema-tx))
        (when-not (stats-entity conn)
          (d/transact conn [{:stats/id "conv-kg-stats" :stats/total-nodes 0
                             :stats/total-edges 0 :stats/turns-compressed 0}]))
        (->DatahikeConvStore (atom conn) config (Object.))
        (catch Throwable e
          (d/release conn)
          (throw e))))))

(m/=> create-store
  ;; Absent :db-path opens a fresh in-memory database.
  [:=> [:cat [:map [:db-path {:optional true} [:maybe [:string {:min 1}]]]]]
   [:fn {:error/message "an IConversationalKGStore"
         :gen/schema    :nil
         :gen/fmap      (fn [_] (create-store {}))}
    #(satisfies? proto/IConversationalKGStore %)]])
