;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.pack.child
  "One ling of a pack: its evidence, its group and why.

   A row says why in two parts. :facts are short and never cut, because each one
   changes what the row means (how the run ended, an ask id, a silence). :words
   is what the ling wrote, and may be cut.

   Pure."
  (:require [clojure.string :as str]
            [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.pack.ends :as ends]
            [malli.core :as m]
            [hive-agent.sixth-sense.pulse :as pulse]))

(def silent-ms
  "Without a sign of life for longer than this a ling is silent, not working."
  600000)

(def ^:private max-asks
  "Ask ids one row names."
  3)

;; =============================================================================
;; Evidence
;; =============================================================================

(defn- sense-ask
  "The unanswered ask `sense` is, or nil. A plea is read from the lease."
  [{:sense/keys [class agent text at detail]}]
  (when (and (= :sense/ask class) (not (:answered detail)) (not (:plea-id detail)))
    {:id (or (:ask-id detail) agent) :agent agent :question text :at at}))

(defn- word-of
  "`sense` as a beat with what was :said, or nil when the ling did not say it
   itself. The log outlives the pulse, so it is the last word of a ling whose beat
   is forgotten."
  [{:sense/keys [agent class text at detail]}]
  (when-not (or (pulse/host-classes class) (= :ask-timeout (:reason detail)))
    (ends/present {:beat/agent agent :beat/state (keyword (name class)) :beat/at at
                   :beat/run (:run-id detail) :said text})))

(defn- later [a b]
  (if (and a (< (:beat/at b) (:beat/at a))) a b))

(defn- hear
  "Evidence `m` with `sense` heard."
  [m {:sense/keys [agent detail] :as sense}]
  (let [end  (ends/sense-end sense)
        ask  (sense-ask sense)
        word (word-of sense)]
    (update m (kinship/canonical-id agent)
            #(cond-> %
               word                     (-> (update :word later word)
                                            (update :seen (fnil max 0) (:beat/at word)))
               end                      (update :ends (fnil conj []) end)
               ask                      (assoc-in [:asks (:id ask)] ask)
               (:kanban-task-id detail) (assoc :card (:kanban-task-id detail))))))

(defn- killed-at-work?
  "Did the kill that `beat` notes end a run, given the `ends` on record? An end of
   the run it was in knows better, and a beat made by the kill alone is the
   clean-up of a ling that had ended before."
  [{:beat/keys [since run]} ends]
  (and (or (some? since) (empty? ends))
       (not (and run (some #{run} (map :run-id ends))))))

(defn- feel
  "Evidence `m` with `beat` of the pulse."
  [m {:beat/keys [agent at] :as beat}]
  (let [kill (ends/beat-end beat)]
    (update m (kinship/canonical-id agent)
            #(cond-> (-> (assoc % :beat beat) (update :seen (fnil max at) at))
               (and kill (killed-at-work? beat (:ends %)))
               (update :ends (fnil conj []) kill)))))

(defn evidence
  "{ling id evidence} from the facts, by canonical id. Evidence is {:ends :lease
   :beat :word :seen :asks :card :queued :dead}; :word is its last sense, :seen its
   last sign of life."
  [{:keys [senses runs leases beats asks queue cards dead]}]
  (let [id  kinship/canonical-id
        put (fn [k ->id] (fn [m x] (assoc-in m [(id (->id x)) k] x)))
        by  (fn [m k facts] (reduce-kv (fn [m agent v] (assoc-in m [(id agent) k] v)) m (or facts {})))]
    (as-> {} m
      (reduce hear m senses)
      (reduce-kv (fn [m agent run] (update-in m [(id agent) :ends] (fnil conj []) (ends/run-end run))) m (or runs {}))
      (reduce feel m beats)
      (reduce (put :lease :agent) m leases)
      (reduce (put :queued :id) m queue)
      (reduce (fn [m ask] (assoc-in m [(id (:agent ask)) :asks (:id ask)] ask)) m asks)
      (by m :card cards)
      (by m :dead dead)
      (update-vals m #(update % :ends ends/in-order)))))

(defn running?
  "Does the ling run at `now`? A lease shows it. A beat does too, unless the ling
   waits in the spawn queue: the line speaks in its name."
  [{:keys [lease beat ends queued]} now]
  (boolean (or lease
               (and (not queued) (ends/beating? beat (vec ends) now)))))

;; =============================================================================
;; Why
;; =============================================================================

(defn- minutes [ms] (quot (max 0 ms) 60000))

(defn- doing
  "What the pulse heard the ling do last."
  [{:beat/keys [state]}]
  (if (contains? #{nil :ended} state) "working" (name state)))

(defn- life-fact
  "What a running ling does and how long it has been silent."
  [{:keys [beat seen]} now]
  (let [idle  (when seen (- now seen))
        state (doing beat)]
    (cond
      (nil? idle)        "no sign of life on record"
      (> idle silent-ms) (str (when (not= "working" state) (str state ", "))
                              "silent for " (minutes idle) " min")
      :else              (str state ", idle " (minutes idle) " min"))))

(defn- plea-fact [{:keys [ask-id turns minutes]}]
  (str "asks for "
       (str/join " and " (cond-> []
                           turns   (conj (str turns " turns"))
                           minutes (conj (str minutes " minutes"))))
       " (reply to " ask-id ")"))

(defn- open-asks
  "The unanswered asks, newest first. One that an ended run asked is over."
  [{:keys [asks ends]}]
  (let [ended (transduce (keep :at) max 0 ends)]
    (->> (vals asks)
         (remove #(< 0 (or (:at %) 0) ended))
         (sort-by (comp - #(or % 0) :at)))))

(defn- asks-fact [asks]
  (when (seq asks)
    (str "asks (reply to " (str/join ", " (map :id (take max-asks asks))) ")"
         (when-let [more (seq (drop max-asks asks))] (str " and " (count more) " more")))))

(defn- stuck-words
  "What the ling said when it got stuck, while that is still its last word."
  [{:keys [beat word]}]
  (when (and (= :blocked (:beat/state word))
             (<= (:beat/at beat 0) (:beat/at word)))
    (not-empty (:said word))))

(defn- running-why [{:keys [lease] :as evidence} now]
  (let [asks (open-asks evidence)
        plea (:plea lease)]
    {:facts (remove nil? [(life-fact evidence now)
                          (some->> (:granted lease) (format "lease %s turns"))
                          (some-> plea plea-fact)
                          (asks-fact asks)])
     :words (or (:question (first asks)) (stuck-words evidence) (:reason plea))}))

(defn- queued-why [{{:keys [place waiting-s]} :queued}]
  {:facts [(if place
             (str "waits in the spawn queue at place " place " for " (quot (or waiting-s 0) 60)
                  " min and starts by itself")
             "is starting from the spawn queue")]})

(defn- ended-why [{:keys [ends]}]
  (let [{:keys [outcome termination error-type killed-by awaiter-id suspect]} (peek ends)
        named (fn [words v] (when v (str words (name v))))]
    {:facts (->> [(named "" termination) (named "" error-type) (named "by " killed-by)
                  (named "waits for " awaiter-id) (named "suspect " suspect)]
                 (remove nil?)
                 (remove #{(name outcome)})
                 distinct)
     :words (ends/said ends)}))

(def ^:private missing
  "What nobody knows of a ling that has ended before, by `ends/news`."
  {:run     "a later run has no end on record"
   :unclear "it was heard after its last end, and no start of a new run is on record"})

(defn- newer
  "What was heard of a ling after the last of its ends (`ends/news`), by the pulse
   or in the log, or nil. Then that end does not say how the ling is."
  [{:keys [ends beat word]}]
  (some #(ends/news % (vec ends)) [beat word]))

(defn- unknown-why [{:keys [seen ends] :as evidence} now]
  (let [asks (open-asks evidence)]
    {:facts (remove nil? [(or (when (seq ends) (missing (newer evidence)))
                              "no end on record")
                          (if seen (str "last heard " (minutes (- now seen)) " min ago") "never heard from")
                          (asks-fact asks)])
     :words (or (:question (first asks)) (stuck-words evidence))}))

(defn- earlier-fact
  "The ends that did not decide, when they say something else."
  [outcome ends]
  (when-let [others (seq (distinct (remove #{outcome} (map :outcome ends))))]
    (str "earlier: " (str/join ", " (map name others)))))

(defn- turns-of
  "The turns of the last known run, or nil."
  [{:keys [lease beat ends]}]
  (or (:used lease) (some :turns (rseq (vec ends))) (:beat/turn beat)))

(defn- judge
  "The group of a ling and why: {:outcome :facts :words}. An end decides only
   when nothing `newer` was heard of the ling."
  [{:keys [ends queued] :as evidence} now]
  (let [end (peek (vec ends))]
    (cond
      (running? evidence now)          (assoc (running-why evidence now) :outcome :running)
      queued                           (assoc (queued-why evidence) :outcome :never-started)
      (and end (not (newer evidence))) (assoc (ended-why evidence) :outcome (:outcome end))
      :else                            (assoc (unknown-why evidence now) :outcome :unknown))))

(defn- standing
  "What a program reads beside the group `outcome`."
  [outcome {:keys [ends queued seen]} now]
  (let [end (peek (vec ends))]
    (cond
      (= :running outcome) {:idle-min (when seen (minutes (- now seen)))}
      queued               {:queued true}
      (= :unknown outcome) {:ended-at (or seen (:at end))}
      :else                {:suspect (:suspect end) :ended-at (or (:at end) seen)})))

(defn- registry-fact
  "That the registry holds a ling of the group `outcome` for dead, where that is
   news. It can be wrong, so it is told and decides nothing."
  [outcome {:keys [dead]}]
  (when (and dead (#{:running :unknown} outcome))
    (str "the registry holds it for dead (" dead ")")))

(defn row
  "Ling `agent` with its group, from its evidence at `now`."
  [agent {:keys [ends queued card] :as evidence} now]
  (let [{:keys [outcome facts words]} (judge evidence now)]
    (ends/present
     (merge {:agent   agent
             :outcome outcome
             :facts   (into (vec facts)
                            (remove nil?)
                            [(registry-fact outcome evidence) (earlier-fact outcome ends)])
             :words   words
             :turns   (turns-of evidence)
             :card    (or card (:card queued))
             :run-id  (some :run-id (rseq (vec ends)))}
            (standing outcome evidence now)))))

(def Row
  [:map
   [:agent :string]
   [:outcome ends/Outcome]
   [:facts [:vector :string]]
   [:words {:optional true} :string]
   [:turns {:optional true} ends/Turns]
   [:card {:optional true} :string]])

(m/=> evidence [:=> [:cat :map] [:map-of [:maybe :string] :map]])
(m/=> row [:=> [:cat :string [:maybe :map] :int] Row])
