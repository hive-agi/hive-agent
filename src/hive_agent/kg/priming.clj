(ns hive-agent.kg.priming
  "KG-primed context for agent domain expertise.

   Traverses the global knowledge graph from seed nodes, scores discovered
   entries by task relevance, and compresses results into a token budget.
   The output is a markdown block injected into agent prompts.

   Flow:
   1. Resolve seeds (tags/IDs/task → entry IDs)
   2. Traverse global KG outward from seed nodes (depth 2)
   3. Fetch memory content for discovered node IDs
   4. Score by relevance (edge distance + keyword overlap)
   5. Select top-N within token budget
   6. Format as ## Domain Knowledge markdown block

   This gives cheap models access to rich domain expertise stored in the KG."
  (:require [hive-agent.kg.seed-resolver :as resolver]
            [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const default-token-budget
  "Default token budget for primed context (~6000 chars)."
  1500)

(def ^:const chars-per-token
  "Rough estimate: 1 token ≈ 4 characters."
  4)

(def ^:const default-traversal-depth
  "How many hops from seed nodes to traverse."
  2)

(def ^:const structural-relations
  "Edge relations to follow during traversal."
  #{:implements :refines :derived-from :depends-on :applies-to})

;; =============================================================================
;; Dynamic Resolution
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

(defn- get-entry-by-id
  "Fetch a memory entry by its ID from the active backend. Returns map or nil."
  [entry-id]
  (when entry-id
    (try
      (when-let [get-fn (try-resolve 'hive-mcp.vectordb.facade/get-entry-by-id)]
        (get-fn entry-id))
      (catch Exception _ nil))))

;; =============================================================================
;; KG Traversal
;; =============================================================================

(defn- traverse-from-seeds
  "Traverse global KG outward from seed node IDs.
   Returns set of discovered node IDs (including seeds)."
  [global-store seed-ids depth]
  (when (and global-store (seq seed-ids))
    (try
      (let [query-fn (try-resolve 'hive-mcp.protocols.kg/query)]
        (when query-fn
          (loop [frontier (set seed-ids)
                 visited  (set seed-ids)
                 remaining-depth depth]
            (if (or (zero? remaining-depth) (empty? frontier))
              visited
              (let [;; Find edges from/to frontier nodes
                    new-nodes
                    (reduce
                     (fn [acc node-id]
                       (let [;; Edges FROM this node
                             from-results
                             (try
                               (query-fn global-store
                                         '[:find ?to ?rel
                                           :in $ ?from-id
                                           :where
                                           [?e :kg-edge/from ?from-id]
                                           [?e :kg-edge/to ?to]
                                           [?e :kg-edge/relation ?rel]]
                                         node-id)
                               (catch Exception _ #{}))
                             ;; Edges TO this node
                             to-results
                             (try
                               (query-fn global-store
                                         '[:find ?from ?rel
                                           :in $ ?to-id
                                           :where
                                           [?e :kg-edge/from ?from]
                                           [?e :kg-edge/to ?to-id]
                                           [?e :kg-edge/relation ?rel]]
                                         node-id)
                               (catch Exception _ #{}))
                             ;; Collect connected node IDs
                             connected (->> (concat
                                             (map first from-results)
                                             (map first to-results))
                                            (remove visited))]
                         (into acc connected)))
                     #{}
                     frontier)]
                (recur new-nodes
                       (into visited new-nodes)
                       (dec remaining-depth)))))))
      (catch Exception _ (set seed-ids)))))

;; =============================================================================
;; Scoring
;; =============================================================================

(defn- extract-task-keywords
  "Extract lowercase keywords from task string for relevance scoring."
  [task]
  (when task
    (->> (str/split (str/lower-case task) #"\s+")
         (remove #(< (count %) 3))  ;; Skip short words
         set)))

(defn- score-entry
  "Score an entry by relevance to the task.
   Higher = more relevant.

   Factors:
   - Keyword overlap: how many task words appear in content/tags
   - Edge distance: seeds score higher than 2nd-hop nodes (via is-seed?)"
  [entry task-keywords is-seed?]
  (let [content (str/lower-case (or (:content entry) ""))
        tags (set (map str/lower-case (or (:tags entry) [])))
        ;; Keyword overlap score (0-1)
        keyword-hits (count (filter #(or (str/includes? content %)
                                         (tags %))
                                    task-keywords))
        keyword-score (if (pos? (count task-keywords))
                        (/ (double keyword-hits) (count task-keywords))
                        0.0)
        ;; Distance score: seeds get bonus
        distance-score (if is-seed? 0.3 0.0)]
    (+ keyword-score distance-score)))

;; =============================================================================
;; Formatting
;; =============================================================================

(defn- format-primed-context
  "Format scored entries as a markdown block within token budget."
  [scored-entries token-budget]
  (let [max-chars (* token-budget chars-per-token)
        header "## Domain Knowledge\n"
        header-len (count header)]
    (loop [entries scored-entries
           parts [header]
           chars-used header-len]
      (if (or (empty? entries)
              (>= chars-used max-chars))
        (let [result (str/join parts)]
          (if (= result header)
            ""  ;; Nothing to add
            result))
        (let [{:keys [content type]} (first entries)
              type-label (or (some-> type name) "note")
              line (str "- [" type-label "] "
                        (if (> (count content) 300)
                          (str (subs content 0 297) "...")
                          content)
                        "\n")
              new-chars (+ chars-used (count line))]
          (if (> new-chars max-chars)
            (str/join parts)  ;; Budget exceeded, return what we have
            (recur (rest entries)
                   (conj parts line)
                   new-chars)))))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn prime-context
  "Traverse global KG from seeds, score by task relevance, compress to budget.

   Arguments (map):
     :task         - Task description string
     :seeds        - Vector of seed topic strings or entry IDs
     :project-id   - Project ID for scoping (optional)
     :token-budget - Max tokens for result (default: 1500)

   Returns:
     String — markdown block with domain knowledge, or \"\" if nothing found."
  [{:keys [task seeds project-id token-budget]
    :or {token-budget default-token-budget}}]
  (if (empty? seeds)
    ""
    (let [;; Step 1: Resolve seeds to entry IDs
          seed-ids (resolver/resolve-seeds {:tags seeds
                                            :ids (filter #(re-matches #"\d{8,}-[a-f0-9]+" %) seeds)
                                            :task task
                                            :project-id project-id})]
      (if (empty? seed-ids)
        ""
        (let [;; Step 2: Traverse global KG from seed IDs
              global-store (get-global-store)
              all-node-ids (or (traverse-from-seeds global-store seed-ids default-traversal-depth)
                               (set seed-ids))

              ;; Step 3: Fetch memory entries for discovered nodes
              entries (->> all-node-ids
                           (map get-entry-by-id)
                           (remove nil?)
                           vec)

              ;; Step 4: Score by task relevance
              task-keywords (extract-task-keywords task)
              seed-set (set seed-ids)
              scored (->> entries
                          (map (fn [entry]
                                 (assoc entry :score
                                        (score-entry entry task-keywords
                                                     (seed-set (:id entry))))))
                          (sort-by :score >))

              ;; Step 5: Format within token budget
              result (format-primed-context scored token-budget)]

          (or result ""))))))

(m/=> prime-context
  [:=> [:cat [:map
              [:task {:optional true} [:maybe :string]]
              [:seeds {:optional true} [:maybe [:sequential :string]]]
              [:project-id {:optional true} [:maybe :string]]
              [:token-budget {:optional true} [:int {:min 0 :max 100000}]]]]
   :string])

(defn resolve-seeds
  "Resolve seed topic strings to entry IDs.
   Thin wrapper around seed-resolver for the stub API contract."
  [opts]
  (resolver/resolve-seeds opts))

(m/=> resolve-seeds [:=> [:cat resolver/SeedSpec] [:vector {:max 20} :string]])
