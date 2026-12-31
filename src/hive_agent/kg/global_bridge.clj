(ns hive-agent.kg.global-bridge
  "Bridge between per-agent conversational KG and global hive-mcp KG.

   Agents read from global KG at session start to seed context with:
   - Edges referencing task files (structural knowledge)
   - Project axioms/conventions

   All hive-mcp access via requiring-resolve — graceful nil when not on classpath."
  (:require [hive-agent.kg.store :as store]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-agent.kg.protocols]))

;; =============================================================================
;; Dynamic Resolution (graceful when hive-mcp not on classpath)
;; =============================================================================

(defn- try-resolve [sym]
  (try
    (requiring-resolve sym)
    (catch Exception _ nil)))

(defn- get-global-store
  "Get the active global KG store from hive-mcp, or nil."
  []
  (when-let [store-set? (try-resolve 'hive-mcp.protocols.kg/store-set?)]
    (when (store-set?)
      (when-let [get-store (try-resolve 'hive-mcp.protocols.kg/get-store)]
        (try (get-store) (catch Exception _ nil))))))

;; =============================================================================
;; Global KG Queries
;; =============================================================================

(defn- query-file-edges
  "Query global KG for edges referencing any of the given file paths.
   Returns vector of edge maps {:from :to :relation :scope}."
  [global-store files]
  (when (and global-store (seq files))
    (try
      (let [query-fn (try-resolve 'hive-mcp.protocols.kg/query)
            db-fn    (try-resolve 'hive-mcp.protocols.kg/db-snapshot)]
        (when (and query-fn db-fn)
          (let [db (db-fn global-store)]
            ;; Query edges where from or to contains any of our file paths
            (reduce
             (fn [acc file-path]
               (let [;; Edges FROM this file
                     from-edges (try
                                  (query-fn global-store
                                            '[:find ?from ?to ?rel
                                              :in $ ?pattern
                                              :where
                                              [?e :kg-edge/from ?from]
                                              [?e :kg-edge/to ?to]
                                              [?e :kg-edge/relation ?rel]
                                              [(clojure.string/includes? ?from ?pattern)]]
                                            file-path)
                                  (catch Exception _ #{}))
                     ;; Edges TO this file
                     to-edges (try
                                (query-fn global-store
                                          '[:find ?from ?to ?rel
                                            :in $ ?pattern
                                            :where
                                            [?e :kg-edge/from ?from]
                                            [?e :kg-edge/to ?to]
                                            [?e :kg-edge/relation ?rel]
                                            [(clojure.string/includes? ?to ?pattern)]]
                                          file-path)
                                (catch Exception _ #{}))]
                 (into acc
                       (map (fn [[from to rel]]
                              {:from from :to to :relation rel}))
                       (concat from-edges to-edges))))
             []
             files))))
      (catch Exception _ []))))

(defn- query-project-axioms
  "Query hive-mcp memory for project axioms/conventions.
   Returns vector of content strings."
  [project-id]
  (when project-id
    (try
      (if-let [query-fn (try-resolve 'hive-mcp.vectordb.facade/query-entries)]
        (let [axioms (query-fn :type "axiom"
                               :project-id (str "scope:project:" project-id)
                               :limit 10)
              conventions (query-fn :type "convention"
                                    :project-id (str "scope:project:" project-id)
                                    :limit 10)]
          (vec (concat
                (map :content axioms)
                (map :content conventions))))
        [])
      (catch Exception _ []))))

;; =============================================================================
;; Seed Conversational KG from Global KG
;; =============================================================================

(defn seed-from-global!
  "Seed a conversational KG store with relevant context from global KG.

   Arguments:
     conv-store  — IConversationalKGStore instance (per-agent)
     opts map:
       :task       — Task description string
       :files      — Vector of file paths relevant to the task
       :project-id — Project ID for memory scoping

   Returns count of nodes seeded. 0 if global KG unavailable.

   Seeded node types:
   - :task-context — File-related edges from global KG
   - :task-context — Project axioms/conventions"
  [conv-store {:keys [task files project-id]}]
  (let [global-store (get-global-store)
        seeded       (atom 0)]
    ;; Seed file-related edges as task-context nodes
    (when-let [file-edges (seq (query-file-edges global-store files))]
      (doseq [edge file-edges]
        (store/add-node! conv-store :task-context
                         (str "[Global KG] " (:from edge) " --" (name (:relation edge))
                              "--> " (:to edge))
                         0
                         {:source   :global-kg
                          :from     (:from edge)
                          :to       (:to edge)
                          :relation (:relation edge)})
        (swap! seeded inc)))

    ;; Seed project axioms/conventions
    (when-let [axioms (seq (query-project-axioms project-id))]
      (doseq [axiom axioms]
        (store/add-node! conv-store :task-context
                         (str "[Axiom] " axiom)
                         0
                         {:source :project-axiom})
        (swap! seeded inc)))

    (let [count @seeded]
      (when (pos? count)
        (println (format "[global-bridge] Seeded %d nodes from global KG" count)))
      count)))

(m/=> seed-from-global!
  [:=> [:cat
        [:fn {:error/message "an IConversationalKGStore or a legacy store atom"
              :gen/schema    :nil
              :gen/fmap      (fn [_] (store/create-store))}
         #(or (satisfies? hive-agent.kg.protocols/IConversationalKGStore %)
              (instance? clojure.lang.IAtom %))]
        [:map
         [:task {:optional true} [:maybe :string]]
         [:files {:optional true} [:maybe [:sequential :string]]]
         [:project-id {:optional true} [:maybe :string]]]]
   [:int {:min 0}]])
