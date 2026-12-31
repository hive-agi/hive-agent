(ns hive-agent.kg.edge-proposals
  "Edge proposal mechanism for conversational KG → global KG.

   When the conversational KG discovers patterns during an agent session,
   proposes edges to the global KG via coordinator review.

   Detection heuristics:
   - File dependencies: file A consistently read before file B is modified
   - Concept links: reasoning nodes repeatedly reference same concept pairs

   Proposal lifecycle (mirrors wave diff review/approve pattern):
   - Detected patterns added to pending-proposals atom
   - flush-proposals! either:
     - Auto-approves high-confidence edges (>= 0.8) via global KG
     - Routes lower-confidence proposals through hivemind/ask! for coordinator review

   Triggered by FSM every 5 turns via ::propose-edges state."
  (:require [hive-agent.kg.store :as store]
            [clojure.string :as str]
            [hive-agent.events.shout-filters :as sf]
            [malli.core :as m]))

;; =============================================================================
;; Proposal State
;; =============================================================================

(defonce pending-proposals (atom []))

(defn- try-resolve [sym]
  (try (requiring-resolve sym) (catch Exception _ nil)))

;; =============================================================================
;; Detection Heuristics
;; =============================================================================

(def ^:private KgStore
  "A conversational KG store as hive-agent.kg.store accepts it."
  [:fn {:error/message "an IConversationalKGStore or a legacy store atom"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (store/create-store))}
   #(or (satisfies? hive-agent.kg.protocols/IConversationalKGStore %)
        (instance? clojure.lang.IAtom %))])

(def ^:private Proposal
  "An edge proposal a heuristic emits."
  [:map
   [:from :string]
   [:to :string]
   [:relation [:enum :depends-on :derived-from]]
   [:confidence number?]
   [:evidence :string]
   [:source [:enum :file-dependency :concept-link]]])

(defn detect-file-dependencies
  "Detect file dependency patterns from conversational KG.

   Heuristic: If file A is read (file-state) in turn N and file B
   is mutated (file-mutation) in turn N or N+1, infer A → depends-on → B.

   Returns vector of proposal maps."
  [conv-store]
  (let [file-states  (store/get-nodes-by-type conv-store :file-state)
        file-muts    (store/get-nodes-by-type conv-store :file-mutation)
        ;; Group reads by turn
        reads-by-turn (group-by :turn file-states)
        ;; Group mutations by turn
        muts-by-turn  (group-by :turn file-muts)]
    (->> (for [[turn reads] reads-by-turn
               read-node reads
               :let [read-path (get-in read-node [:meta :path])]
               :when read-path
               mut-turn [turn (inc turn)]
               :let [muts (get muts-by-turn mut-turn)]
               :when muts
               mut-node muts
               :let [mut-path (get-in mut-node [:meta :path])]
               :when (and mut-path (not= read-path mut-path))]
           {:from     read-path
            :to       mut-path
            :relation :depends-on
            :confidence 0.6
            :evidence (str "Read " read-path " at turn " turn
                           ", modified " mut-path " at turn " mut-turn)
            :source   :file-dependency})
         ;; Deduplicate by from+to pair, keeping highest confidence
         (group-by (juxt :from :to))
         (vals)
         (map (fn [proposals]
                (let [best (apply max-key :confidence proposals)
                      ;; Boost confidence if pattern seen multiple times
                      boosted (min 1.0 (+ (:confidence best) (* 0.1 (dec (count proposals)))))]
                  (assoc best :confidence boosted
                         :occurrences (count proposals)))))
         (vec))))

(m/=> detect-file-dependencies [:=> [:cat KgStore] [:vector Proposal]])

(defn detect-concept-links
  "Detect concept links from reasoning nodes.

   Heuristic: If reasoning nodes at different turns mention the same
   file paths or keywords, infer a :derived-from relationship.

   Returns vector of proposal maps."
  [conv-store]
  (let [reasoning (store/get-nodes-by-type conv-store :reasoning)
        ;; Extract file paths mentioned in reasoning content
        path-pattern #"(?:^|[\s\(])(/[\w\-\./]+\.(?:clj[sc]?|edn|json|yaml|md))"
        extract-paths (fn [content]
                        (->> (re-seq path-pattern (or content ""))
                             (map second)
                             (set)))]
    (when (>= (count reasoning) 2)
      (->> (for [r1 reasoning
                 r2 reasoning
                 :when (< (:turn r1) (:turn r2))
                 :let [paths1 (extract-paths (:content r1))
                       paths2 (extract-paths (:content r2))
                       shared (clojure.set/intersection paths1 paths2)]
                 :when (seq shared)]
             {:from     (str "reasoning-turn-" (:turn r1))
              :to       (str "reasoning-turn-" (:turn r2))
              :relation :derived-from
              :confidence (min 0.9 (* 0.3 (count shared)))
              :evidence (str "Shared paths: " (str/join ", " (take 3 shared)))
              :source   :concept-link
              :shared-paths shared})
           ;; Deduplicate
           (group-by (juxt :from :to))
           (vals)
           (map first)
           (vec)))))

(m/=> detect-concept-links
  ;; nil when fewer than two reasoning nodes exist.
  [:=> [:cat KgStore] [:maybe [:vector Proposal]]])

;; =============================================================================
;; Proposal Lifecycle
;; =============================================================================

(defn collect-proposals!
  "Run all detection heuristics and add results to pending-proposals.
   Returns count of new proposals."
  [conv-store]
  (let [file-deps    (detect-file-dependencies conv-store)
        concept-links (detect-concept-links conv-store)
        all-proposals (concat file-deps concept-links)]
    (when (seq all-proposals)
      (swap! pending-proposals into all-proposals))
    (count all-proposals)))

(m/=> collect-proposals! [:=> [:cat KgStore] [:int {:min 0}]])

(defn flush-proposals!
  "Process pending proposals.

   - confidence >= threshold → auto-approve via global KG add-edge!
   - confidence < threshold  → route through hivemind/ask! for coordinator,
     after hive-agent.events.shout-filters (opts :agent-id names the ling;
     a dropped or diverted ask is not sent)

   Returns {:auto-approved N :sent-for-review N :errors [...]}"
  [& [{:keys [auto-approve-threshold agent-id]
       :or   {auto-approve-threshold 0.8}}]]
  (let [proposals @pending-proposals
        _         (reset! pending-proposals [])
        results   (atom {:auto-approved 0 :sent-for-review 0 :errors []})]
    (doseq [proposal proposals]
      (if (>= (:confidence proposal) auto-approve-threshold)
        ;; Auto-approve: add to global KG
        (try
          (when-let [add-edge-fn (try-resolve 'hive-mcp.knowledge-graph.edges/add-edge!)]
            (add-edge-fn {:from       (:from proposal)
                          :to         (:to proposal)
                          :relation   (:relation proposal)
                          :confidence (:confidence proposal)
                          :source     (str "agent-proposal:" (name (:source proposal)))})
            (swap! results update :auto-approved inc))
          (catch Exception e
            (swap! results update :errors conj
                   {:proposal proposal :error (.getMessage e)})))
        ;; Below threshold: ask coordinator
        (try
          (let [ask {:question (str "Edge proposal: " (:from proposal)
                                    " --" (name (:relation proposal))
                                    "--> " (:to proposal)
                                    " (confidence: " (:confidence proposal)
                                    ", evidence: " (:evidence proposal) ")")
                     :options  ["approve" "reject" "defer"]
                     :timeout-ms 60000}]
            (sf/shout! {:agent-id agent-id :event-type :hivemind-ask
                        :message (:question ask) :data ask}
                       (fn [_]
                         (when-let [ask-fn (try-resolve 'hive-mcp.hivemind/ask!)]
                           (ask-fn ask)
                           (swap! results update :sent-for-review inc)))))
          (catch Exception e
            (swap! results update :errors conj
                   {:proposal proposal :error (.getMessage e)})))))
    @results))

(m/=> flush-proposals!
  [:=> [:cat [:? [:maybe [:map
                          [:auto-approve-threshold {:optional true} number?]
                          [:agent-id {:optional true} :any]]]]]
   [:map
    [:auto-approved [:int {:min 0}]]
    [:sent-for-review [:int {:min 0}]]
    [:errors [:vector [:map [:proposal :map] [:error [:maybe :string]]]]]]])

;; =============================================================================
;; FSM Handler (called by propose-edges state)
;; =============================================================================

(defn propose-edges-handler
  "FSM handler for the ::propose-edges state.
   Runs detection heuristics and collects proposals.
   Flush happens asynchronously (doesn't block the agent loop).

   Reads from resources: :kg-store, optional :agent-id
   Reads from data: :turn, optional :agent-id (names the ling to the shout filters)

   Passes through data unchanged."
  [{:keys [kg-store] :as resources} {:keys [turn] :as data}]
  (let [proposal-count (collect-proposals! kg-store)
        agent-id       (or (:agent-id data) (:agent-id resources))]
    (when (pos? proposal-count)
      (println (format "[edge-proposals] Turn %d: %d proposals collected" turn proposal-count))
      ;; Flush async — don't block the agent loop
      (future
        (try
          (let [result (flush-proposals! {:agent-id agent-id})]
            (when (or (pos? (:auto-approved result))
                      (pos? (:sent-for-review result)))
              (println (format "[edge-proposals] Flushed: %d auto-approved, %d for review"
                               (:auto-approved result) (:sent-for-review result)))))
          (catch Exception e
            (println (format "[edge-proposals] Flush error: %s" (.getMessage e)))))))
    data))

(m/=> propose-edges-handler
  ;; An FSM handler: data passes through unchanged.
  [:=> [:cat [:map [:kg-store KgStore]] [:map [:turn {:optional true} :any]]] :map])
