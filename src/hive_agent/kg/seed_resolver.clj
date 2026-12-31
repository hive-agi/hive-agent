(ns hive-agent.kg.seed-resolver
  "Resolve seed specifications to memory entry IDs for KG traversal.

   Strategies (applied in order, results combined):
   1. Explicit IDs — pass through directly
   2. Tag-based   — query vectordb for entries with matching tags
   3. Task-based  — semantic search for entries relevant to task text

   Results are deduplicated and capped at 20 seeds."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const max-seeds
  "Maximum number of seed IDs to return. Caps traversal fan-out."
  20)

;; =============================================================================
;; Dynamic Resolution (hive-mcp vectordb access)
;; =============================================================================

(defn- try-resolve [sym]
  (try
    (requiring-resolve sym)
    (catch Exception _ nil)))

(defn- query-entries-by-tags
  "Query vectordb for convention/axiom entries matching any of the given tags.
   Returns vector of entry maps with :id :content :tags keys."
  [tags project-id]
  (when (seq tags)
    (try
      (when-let [query-fn (try-resolve 'hive-mcp.vectordb.facade/query-entries)]
        (let [;; Query conventions tagged with any of our seed tags
              results (query-fn :type "convention"
                                :project-id project-id
                                :limit 50)]
          ;; Filter to entries that have at least one matching tag
          (let [tag-set (set (map str/lower-case tags))]
            (->> results
                 (filter (fn [entry]
                           (some #(tag-set (str/lower-case %))
                                 (or (:tags entry) []))))
                 vec))))
      (catch Exception _ []))))

(defn- search-by-task
  "Semantic search for entries relevant to the task description.
   Returns vector of entry maps."
  [task project-id]
  (when (and task (not (str/blank? task)))
    (try
      (when-let [search-fn (try-resolve 'hive-mcp.vectordb.facade/search-similar)]
        (let [results (search-fn task
                                 :type "convention"
                                 :limit 5
                                 :project-ids (when project-id [project-id]))]
          (vec results)))
      (catch Exception _ []))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn resolve-seeds
  "Resolve seed specifications to memory entry IDs.

   Arguments (map):
     :tags       - Vector of topic tag strings (e.g. [\"fp\" \"ddd\"])
     :ids        - Explicit entry IDs to pass through
     :task       - Task string for relevance-based resolution
     :project-id - Project ID for scoping

   Returns:
     Vector of entry ID strings, deduplicated, capped at 20."
  [{:keys [tags ids task project-id]}]
  (let [;; Strategy 1: Explicit IDs — pass through
        explicit-ids (vec (or ids []))

        ;; Strategy 2: Tag-based — query entries with matching tags
        tag-entries (query-entries-by-tags tags project-id)
        tag-ids (mapv :id tag-entries)

        ;; Strategy 3: Task-based — semantic search (only if no tags provided)
        task-entries (when (and (empty? tags) (seq task))
                       (search-by-task task project-id))
        task-ids (mapv (fn [r]
                         (or (:id r)
                             (get-in r [:metadata :id])))
                       (or task-entries []))

        ;; Combine, deduplicate, cap
        all-ids (->> (concat explicit-ids tag-ids task-ids)
                     (remove nil?)
                     (remove str/blank?)
                     distinct
                     (take max-seeds)
                     vec)]
    all-ids))

(def SeedSpec
  "What `resolve-seeds` reads: explicit ids, tags, a task and a project scope."
  [:maybe [:map
           [:tags {:optional true} [:maybe [:sequential :string]]]
           [:ids {:optional true} [:maybe [:sequential [:maybe :string]]]]
           [:task {:optional true} [:maybe :string]]
           [:project-id {:optional true} [:maybe :string]]]])

(m/=> resolve-seeds
  [:=> [:cat SeedSpec] [:vector {:max 20} :string]])
