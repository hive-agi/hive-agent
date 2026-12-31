;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.pack
  "One summary of the lings a lead spawned, with every failure in it.

   The children are the lings that name the lead as their parent. A running ling
   whose own parent runs no more is listed too, under the nearest ancestor that
   still lives. A chain of resumed runs is one child (hive-agent.swarm.pack.chain)
   and the root row of a wave is none.

   A child without a known end is :unknown, never :completed. Why a child is in
   its group is said once, in :text; the rows hold only what a program reads, so
   the answer stays small.

   Pure. hive-agent.sixth-sense.pack reads the facts."
  (:require [hive-agent.loop.park-owner :as park-owner]
            [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.pack.chain :as chain]
            [hive-agent.swarm.pack.child :as child]
            [hive-agent.swarm.pack.ends :as ends]
            [hive-agent.swarm.pack.text :as text]
            [malli.core :as m]))

(defn- stage
  "Where a child stands for the lead: :blocked ended without completing, :open
   has no end that settles it. A queued spawn still starts by itself."
  [{:keys [outcome queued]}]
  (cond
    (= :completed outcome)                                     :landed
    queued                                                     :open
    (#{:failed :killed :truncated :never-started} outcome)     :blocked
    :else                                                      :open))

;; =============================================================================
;; Who the children are
;; =============================================================================

(defn children-of
  "The ids of the children of `lead` under `parents` ({child parent}), sorted,
   by the rules of `kinship/relations`: a lead that was resumed under a new name
   keeps the children it had. `known` are ids seen anywhere else. One of them
   whose own parent was lost is a child when a run that continues it is.

   Only ids near the lead are put to the rules: all others cannot be children,
   and the parents on record grow with the life of the process."
  [parents lead known]
  (let [id      kinship/canonical-id
        root    (comp :root park-owner/root+generation id)
        parents (into {} (map (fn [[c p]] [(id c) p])) parents)
        near    (filter #(= (root lead) (root (parents %))) (keys parents))
        roots   (into #{} (map root) near)
        asked   (into (set near) (comp (keep id) (filter (comp roots root))) known)]
    (->> (kinship/relations parents lead (vec asked))
         (keep (fn [[child kind]] (when (= :child kind) child)))
         sort
         vec)))

(defn- wave-root?
  "Is `id` the registry row of a wave, which is no ling? The host knows the waves
   it still holds; of the others only the name is left, and it counts only when
   nothing shows that a ling of this name ever ran."
  [wave-roots id {:keys [lease ends]}]
  (boolean (or (contains? wave-roots id)
               (and (re-matches #"wave-[0-9a-f]{8}" id)
                    (nil? lease)
                    (every? #(= :never-started (:outcome %)) ends)))))

(defn- fostered
  "{ling parent} of the running lings below `lead` whose parent, and every
   ancestor between the two, runs no more."
  [parents lead running? candidates]
  (into {}
        (keep (fn [id]
                (let [[dead [level]] (split-with #(not-any? (some-fn running? #{lead}) %)
                                                 (kinship/lineage parents id))]
                  (when (and (seq dead) (some #{lead} level))
                    [id (last (first dead))]))))
        candidates))

;; =============================================================================
;; The fold
;; =============================================================================

(defn- foster-fact [row parent parent-outcome]
  (-> (assoc row :parent parent)
      (update :facts conj (str "child of " parent " (" (name parent-outcome) ")"))))

(defn- keep-in-text
  "`row` marked :kept unless it completed and hides no failure of an earlier run."
  [{:keys [outcome earlier] :as row}]
  (assoc row :kept (boolean (or (not= :completed outcome)
                                (some (complement #{:parked :completed}) (vals earlier))))))

(def ^:private reading-order
  "Trouble first; among the completed, the suspect ones first."
  (juxt (comp (zipmap ends/outcomes (range)) :outcome) (comp nil? :suspect) :agent))

(defn- rows-of
  "The rows of the pack, one for each chain of runs, in reading order."
  [{:keys [lead now parents known wave-roots] :as facts}]
  (let [evidence (child/evidence facts)
        row      #(child/row % (evidence %) now)
        running? #(child/running? (evidence %) now)
        children (remove #(wave-root? (set wave-roots) % (evidence %)) (children-of parents lead known))
        below    (remove (set children) (filter running? (keys evidence)))
        foster   (fostered parents lead running? below)]
    (->> (concat (map row children)
                 (map (fn [[id parent]] (foster-fact (row id) parent (:outcome (row parent)))) foster))
         chain/chains
         (map (comp keep-in-text chain/merge-runs))
         (sort-by reading-order)
         vec)))

(defn- turn-total
  "The turns known, and for how many children. No :used when none is known."
  [rows]
  (let [known (keep :turns rows)]
    (cond-> {:counted (count known) :unknown (- (count rows) (count known))}
      (seq known) (assoc :used (reduce + known)))))

(def ^:private shown
  "What a row of the answer holds. The reasons are in the text, once."
  [:agent :outcome :turns :card :run-id :idle-min :suspect :queued :parent :earlier])

(defn summary
  "The pack of :lead from `facts` (see `Facts`). :incomplete names the sources
   that gave no answer; :note closes the text and is never cut."
  [{:keys [lead incomplete] :as facts}]
  (let [facts    (assoc facts :lead (kinship/canonical-id lead))
        rows     (rows-of facts)
        in-stage (fn [s] (into [] (comp (filter #(= s (stage %))) (map :agent)) rows))
        turns    (turn-total rows)]
    (cond-> {:text       (text/text facts rows turns)
             :children   (mapv #(select-keys % shown) rows)
             :by-outcome (update-vals (group-by :outcome rows) #(mapv :agent %))
             :landed     (in-stage :landed)
             :blocked    (in-stage :blocked)
             :open       (in-stage :open)
             :turns      turns}
      (seq incomplete) (assoc :incomplete (vec incomplete)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Child
  "A child as the answer shows it. A fact nobody knows is absent. :earlier are the
   runs it continues, :parent the ended parent of a ling the lead took over."
  [:map {:closed true}
   [:agent :string]
   [:outcome ends/Outcome]
   [:turns {:optional true} ends/Turns]
   [:card {:optional true} :string]
   [:run-id {:optional true} :string]
   [:idle-min {:optional true} ends/Turns]
   [:suspect {:optional true} :keyword]
   [:queued {:optional true} :boolean]
   [:parent {:optional true} :string]
   [:earlier {:optional true} [:map-of :string ends/Outcome]]])

(def Facts
  "What `summary` folds. Facts about lings outside the pack are ignored.
     :parents  {child parent}
     :known    ids seen anywhere
     :senses   hive-agent.sixth-sense.schema/Sense
     :runs     {agent-id finished run}
     :leases   rows of hive-agent.loop.budget.ledger/lease-row
     :beats    the beats of hive-agent.sixth-sense.pulse, ended ones too
     :asks     asks the host holds open, {:id :agent :question :at}
     :queue    spawns that wait for a place, {:id :parent :place :waiting-s}
     :cards    {agent-id kanban card}
     :dead     {agent-id status} of the lings the registry holds for dead"
  [:map
   [:lead :string]
   [:now :int]
   [:parents kinship/Parents]
   [:known {:optional true} [:maybe [:sequential [:maybe :string]]]]
   [:senses {:optional true} [:maybe [:sequential :map]]]
   [:runs {:optional true} [:maybe [:map-of :string :map]]]
   [:leases {:optional true} [:maybe [:sequential [:map [:agent :string]]]]]
   [:beats {:optional true} [:maybe [:sequential :map]]]
   [:asks {:optional true} [:maybe [:sequential [:map [:id :string] [:agent :string]]]]]
   [:queue {:optional true} [:maybe [:sequential [:map [:id :string]]]]]
   [:cards {:optional true} [:maybe [:map-of :string :string]]]
   [:dead {:optional true} [:maybe [:map-of :string :string]]]
   [:wave-roots {:optional true} [:maybe [:set :string]]]
   [:incomplete {:optional true} [:maybe [:sequential :string]]]
   [:note {:optional true} [:maybe :string]]
   [:max-chars {:optional true} [:maybe :int]]])

(def Summary
  [:map
   [:text :string]
   [:children [:vector Child]]
   [:by-outcome [:map-of ends/Outcome [:vector :string]]]
   [:landed [:vector :string]]
   [:blocked [:vector :string]]
   [:open [:vector :string]]
   [:turns [:map [:used {:optional true} ends/Turns] [:counted ends/Turns] [:unknown ends/Turns]]]
   [:incomplete {:optional true} [:vector :string]]])

(m/=> children-of [:=> [:cat kinship/Parents :string [:maybe [:sequential [:maybe :string]]]]
                   [:vector :string]])
(m/=> summary [:=> [:cat Facts] Summary])
