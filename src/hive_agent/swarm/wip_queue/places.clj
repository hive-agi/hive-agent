;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip-queue.places
  "The state of the line of waiting spawns (hive-agent.swarm.wip-queue), and
   every change of the places in it:
     {:waiting [request] :reserved {ticket place} :abandoned {ticket id} :arrivals n}

   THE INVARIANT: every place is whole, that is it says whose it is (:id, :ling)
   and until when it is held (:until). So every place ends, by its start, by the
   row that stands for it or by the clock, and the next spawn can start whatever
   ends first. The clock also ends the place of a start that never answers.

   What keeps it: `hold` alone makes a place, and makes it whole. `change`
   touches a place only while it is there, so an answer that comes after the
   place was given back changes nothing and brings nothing back.

   A place that is broken all the same counts for nobody, and the pump takes it
   out and says so.

   Pure: state in, state out."
  (:require [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.wip.schema :as schema]
            [malli.core :as m]))

(def reservation-ms
  "How long an admitted ling holds its place while no registry row shows it. A
   spawn the host refuses after admission holds it this long too."
  60000)

(def unnamed-reservation-ms
  "The same for a spawn without a name, whose row cannot be recognised."
  20000)

(def Place
  "A whole place."
  [:map
   [:id :string]
   [:ling schema/Ling]
   [:until :int]
   [:starting? {:optional true} [:maybe :boolean]]
   [:cancelled? {:optional true} :boolean]])

(def State
  "The state as it is read: a place in it may be broken."
  [:map
   [:waiting [:sequential :map]]
   [:reserved [:map-of :string :any]]
   [:abandoned {:optional true} [:map-of :string :string]]
   [:arrivals {:optional true} nat-int?]])

(def nobody {:waiting [] :reserved {} :arrivals 0})

(def whole? (m/validator Place))

(defn whole
  "The places of `state` that can be read, {ticket place}."
  [{:keys [reserved]}]
  (into {} (filter (comp whole? val)) reserved))

(defn broken
  "The places of `state` that cannot, {ticket place}."
  [{:keys [reserved]}]
  (into {} (remove (comp whole? val)) reserved))

(def start-ms
  "How long the host may take to answer a start. Then the place goes to the next."
  600000)

(defn hold
  "`state` with a place for `request`, under its ticket. `starting?` when it
   comes from the line: then the place is held until the start has answered, for
   `start-ms` at most, and it stays marked as the line's own (:from-line?)."
  [state now starting? {:keys [ticket id swarm kind named? parent above project spawner batch?]}]
  (assoc-in state [:reserved ticket]
            {:id         id
             :ling       {:id (kinship/canonical-id id) :swarm swarm :kind kind}
             :spawner    spawner
             :batch?     batch?
             :starting?  starting?
             :from-line? starting?
             :child-of   (when starting? parent)
             :above      above
             :project    project
             :until      (+ now (cond starting? start-ms
                                      named?    reservation-ms
                                      :else     unnamed-reservation-ms))}))

(defn overdue
  "The whole places of `state` whose start has not answered in time, {ticket place}."
  [state now]
  (into {} (filter (fn [[_ {:keys [starting? until]}]] (and starting? (<= until now)))) (whole state)))

(defn change
  "`state` with (f place & args) for the place of `ticket`, when it has one."
  [state ticket f & args]
  (if (get-in state [:reserved ticket])
    (apply update-in state [:reserved ticket] f args)
    state))

(defn free
  "`state` without the places of `tickets`."
  [state tickets]
  (update state :reserved #(apply dissoc % tickets)))

(defn abandon
  "`state` without the `places` {ticket place} of starts that do not answer. It
   remembers whose they were until they do (`answer`), because such a start may
   still go on and ask for a place."
  [state places]
  (-> (free state (keys places))
      (update :abandoned merge (update-vals places :id))))

(defn abandoned?
  "Was the start of the ling `id` under `ticket` abandoned?"
  [state ticket id]
  (and (some? id) (= id (get-in state [:abandoned ticket]))))

(defn forget
  "`state` after the start under `ticket` answered, abandoned or not."
  [state ticket]
  (cond-> state (get-in state [:abandoned ticket]) (update :abandoned dissoc ticket)))

(defn children
  "The spawns that wait in the line or start from it, as [{:id :parent}]."
  [{:keys [waiting] :as state}]
  (into (mapv #(select-keys % [:id :parent]) waiting)
        (keep (fn [{:keys [id child-of]}] (when child-of {:id id :parent child-of})))
        (vals (whole state))))

(defn- drop-ended
  "`state` without the whole places for which `ended?` holds. One whose start
   still runs stays."
  [state ended?]
  (free state (keep (fn [[ticket place]] (when (and (not (:starting? place)) (ended? place)) ticket))
                    (whole state))))

(defn standing
  "`state` without the places that a ling at work stands for by now, and those
   that have run out."
  [state at-work? now]
  (drop-ended state (fn [{:keys [id until]}] (or (at-work? id) (<= until now)))))

(defn run-ended
  "`state` without the place of the ling `id`, whose run ended."
  [state id]
  (drop-ended state (comp #{id} :id)))

(m/=> whole [:=> [:cat State] [:map-of :string Place]])
(m/=> broken [:=> [:cat State] [:map-of :string :any]])
(m/=> hold [:=> [:cat State :int :boolean :map] State])
(m/=> free [:=> [:cat State [:maybe [:sequential :string]]] State])
(m/=> standing [:=> [:cat State ifn? :int] State])
(m/=> run-ended [:=> [:cat State :string] State])
