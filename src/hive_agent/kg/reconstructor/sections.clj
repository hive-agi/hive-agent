(ns hive-agent.kg.reconstructor.sections
  "Section builders for KG reconstruction — collect prioritized nodes from the
   KG store and render them into budget-bounded text sections.

   Each builder takes a pre-computed per-section token budget (see
   hive-agent.kg.reconstructor.budget) and greedily includes nodes, most
   recent first, until the budget is exhausted."
  (:require [hive-agent.kg.store :as store]
            [hive-agent.context.core :as context]
            [malli.core :as m]
            [hive-agent.kg.protocols]))

(def ^:private KgStore
  "A conversational KG store as hive-agent.kg.store accepts it."
  [:fn {:error/message "an IConversationalKGStore or a legacy store atom"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (store/create-store))}
   #(or (satisfies? hive-agent.kg.protocols/IConversationalKGStore %)
        (instance? clojure.lang.IAtom %))])

(def ^:private SectionText
  "A rendered section: \"\" when there is nothing to show, else header + entries."
  :string)

(defn build-file-states-section
  "Build the file states section from latest file-state nodes.
   Shows the most recent state of each file the agent has read."
  [kg-store budget-tokens]
  (let [file-states (store/get-latest-file-states kg-store)
        superseded  (store/get-superseded-nodes kg-store)
        ;; Sort by most recent turn first
        sorted      (->> (vals file-states)
                         (remove #(contains? superseded (:id %)))
                         (sort-by :turn >))
        ;; Build section within budget
        header      "## Known File States\n"
        header-tokens (context/estimate-tokens header)]
    (if (empty? sorted)
      ""
      (loop [nodes sorted
             result header
             remaining (- budget-tokens header-tokens)]
        (if (or (empty? nodes) (<= remaining 0))
          result
          (let [node       (first nodes)
                entry      (str "\n" (:content node) "\n")
                entry-tokens (context/estimate-tokens entry)]
            (if (> entry-tokens remaining)
              result  ;; Budget exceeded, stop
              (recur (rest nodes)
                     (str result entry)
                     (- remaining entry-tokens)))))))))

(m/=> build-file-states-section [:=> [:cat KgStore :int] SectionText])

(defn build-reasoning-section
  "Build the reasoning chain section from :reasoning and :decision nodes.
   Shows the agent's evolving understanding, most recent first."
  [kg-store budget-tokens]
  (let [reasoning  (store/get-nodes-by-type kg-store :reasoning)
        decisions  (store/get-nodes-by-type kg-store :decision)
        superseded (store/get-superseded-nodes kg-store)
        ;; Interleave reasoning and decisions, sort by turn desc
        all-nodes  (->> (concat reasoning decisions)
                        (remove #(contains? superseded (:id %)))
                        (sort-by :turn >))
        header     "## Agent Reasoning & Decisions\n"]
    (if (empty? all-nodes)
      ""
      (loop [nodes all-nodes
             result header
             remaining (- budget-tokens (context/estimate-tokens header))]
        (if (or (empty? nodes) (<= remaining 0))
          result
          (let [node  (first nodes)
                label (if (= :decision (:type node)) "DECISION" "FINDING")
                entry (str "\n[Turn " (:turn node) " " label "] "
                           (:content node) "\n")
                entry-tokens (context/estimate-tokens entry)]
            (if (> entry-tokens remaining)
              result
              (recur (rest nodes)
                     (str result entry)
                     (- remaining entry-tokens)))))))))

(m/=> build-reasoning-section [:=> [:cat KgStore :int] SectionText])

(defn build-tool-summaries-section
  "Build compact summaries of tool results (search, command, mutations).
   Groups by type for readability."
  [kg-store budget-tokens]
  (let [superseded (store/get-superseded-nodes kg-store)
        search     (store/get-nodes-by-type kg-store :search-result)
        commands   (store/get-nodes-by-type kg-store :command-result)
        mutations  (store/get-nodes-by-type kg-store :file-mutation)
        generics   (store/get-nodes-by-type kg-store :tool-result)
        ;; Combine, most recent first, exclude superseded
        all-nodes  (->> (concat mutations search commands generics)
                        (remove #(contains? superseded (:id %)))
                        (sort-by :turn >))
        header     "## Tool Results Summary\n"]
    (if (empty? all-nodes)
      ""
      (loop [nodes all-nodes
             result header
             remaining (- budget-tokens (context/estimate-tokens header))]
        (if (or (empty? nodes) (<= remaining 0))
          result
          (let [node  (first nodes)
                entry (str "\n[Turn " (:turn node) "] " (:content node) "\n")
                entry-tokens (context/estimate-tokens entry)]
            (if (> entry-tokens remaining)
              result
              (recur (rest nodes)
                     (str result entry)
                     (- remaining entry-tokens)))))))))

(m/=> build-tool-summaries-section [:=> [:cat KgStore :int] SectionText])
