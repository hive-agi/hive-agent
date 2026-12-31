;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.pleas
  "Open pleas ride on the hive tool responses of a ling's ancestors.

   A plea is a turn-budget ask (:kind :budget/turn-request) still open in the
   host ask table. `pleas-block` is registered as the host's `:block/pleas`
   response block (hive-mcp.channel.blocks), rendered on the MCP lane and on
   the headless lane, so a parent LING hears its sub-lings as a coordinator
   does.

   The parent hears a plea at once. The plea climbs one ancestor further for
   each equal share of its life that passes unanswered, so a coordinator hears
   a grandchild only when the parent ling stayed silent.

   The emitter runs on EVERY hive tool response: with no open plea it derefs
   the ask table once and returns; the swarm registry is read only when a plea
   is open.

   Stratification:
     L1  open-pleas, chain, audience, due, mark, render          pure
     L2  emit                                                    over ports
     L3  host-ports, pleas-block                                 boundary"
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.lineage :as lineage]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-dsl.resolve :refer [try-resolve]]
            [hive-agent.swarm.kinship :as kinship]))

;; =============================================================================
;; L1: pure
;; =============================================================================

(def plea-kind
  "The :kind of a host ask that is a plea."
  :budget/turn-request)

(def max-motive-chars 200)

(def max-progress-chars 120)

(def max-pleas
  "Pleas one block carries. The rest stay due for the caller's next response,
   so the block never reaches the host's body cap, which would cut the reply
   command off its end."
  6)

(def max-shown
  "Entries the shown table keeps; past it the oldest are forgotten."
  1024)

(defn open-pleas
  "The pleas of an ask table {ask-id entry}, each entry with its :ask-id."
  [asks]
  (into [] (keep (fn [[id entry]]
                   (when (= plea-kind (:kind entry)) (assoc entry :ask-id id))))
        asks))

(defn chain
  "The asker's ancestors as `kinship/lineage` levels them, nearest first. The
   entry's own :parent-id is the first even when `parents` ({child parent}) has
   no row for the asker. A run that continues an ended ancestor shares its
   level, so it hears the plea when that ancestor would have."
  [{:keys [agent-id parent-id]} parents]
  (let [asker  (or (kinship/canonical-id agent-id) "unnamed asker")
        parent (kinship/canonical-id parent-id)]
    (kinship/lineage (cond-> (or parents {}) parent (assoc asker parent)) asker)))

(defn- life-of
  "The plea's whole life in ms, or nil when it names no usable span."
  [{:keys [timestamp expires-at]}]
  (when (and (number? timestamp) (number? expires-at) (< timestamp expires-at))
    (- (long expires-at) (long timestamp))))

(defn- reach
  "How many of `n` ancestors hear the plea at `now`: one, plus one for each
   n-th of its life already spent. A plea with no known span stays at one."
  [plea n now]
  (if-let [life (life-of plea)]
    (let [spent (max 0 (- (long now) (long (:timestamp plea))))]
      (min n (inc (quot (* spent n) life))))
    (min n 1)))

(defn- expired? [{:keys [expires-at]} now]
  (and (number? expires-at) (<= expires-at now)))

(defn audience
  "The set of ids (`kinship/canonical-id` spelling) that may see the plea at
   `now`: the ancestors it has climbed to, and at once the id it is addressed
   :to. Empty once it expired, when a reply could no longer land."
  [plea parents now]
  (if (expired? plea now)
    #{}
    (let [levels (chain plea parents)]
      (into #{} (keep kinship/canonical-id)
            (cons (:to plea)
                  (mapcat identity (take (reach plea (count levels) now) levels)))))))

(defn- stage
  "1 for a plea with time in hand, 2 once a third of its life or less is left.
   The boundary itself counts as late: the third of three ancestors first hears
   a plea exactly there, and must not be told twice in a row."
  [plea now]
  (let [life (life-of plea)]
    (if (and life (<= (* 3 (- (long (:expires-at plea)) (long now))) life)) 2 1)))

(defn due
  "The `pleas` (each with its :caller and :ask-id) their caller is to be shown
   now: those never shown to it, and those shown early that have since turned
   late. `shown` is {[caller ask-id] {:stage n :at ms}}."
  [shown pleas now]
  (filterv (fn [{:keys [caller ask-id] :as plea}]
             (< (get-in shown [[caller ask-id] :stage] 0) (stage plea now)))
           pleas))

(defn mark
  "`shown` with `pleas` recorded as shown at `now`, the oldest dropped beyond
   `max-shown`."
  [shown pleas now]
  (let [m (into shown (map (fn [{:keys [caller ask-id] :as plea}]
                             [[caller ask-id] {:stage (stage plea now) :at now}]))
                pleas)]
    (if (<= (count m) max-shown)
      m
      (into {} (take-last max-shown (sort-by (comp :at val) m))))))

(defn- one-line
  "`s` on one line, cut to `n` chars; nil when blank."
  [s n]
  (let [t (str/trim (str/replace (str s) #"\s+" " "))]
    (cond (str/blank? t) nil
          (<= (count t) n) t
          :else (str (subs t 0 n) "..."))))

(defn- asked
  "What the plea asks for: \"40 turns + 30 min\"."
  [{:keys [turns minutes]}]
  (let [parts (cond-> []
                (and (number? turns) (pos? turns))     (conj (str turns " turns"))
                (and (number? minutes) (pos? minutes)) (conj (str minutes " min")))]
    (if (seq parts) (str/join " + " parts) "more budget")))

(defn- plea-line [{:keys [ask-id agent-id request question expires-at]} now]
  (let [motive   (one-line (if request (:reason request) question) max-motive-chars)
        progress (one-line (:progress request) max-progress-chars)]
    (str ask-id " " (or agent-id "unknown agent") " asks " (asked request)
         (when motive (str " | motive: " motive))
         (when progress (str " | progress: " progress))
         (when (number? expires-at)
           (str " | " (max 0 (quot (- (long expires-at) (long now)) 1000)) "s left")))))

(def reply-command
  "How a supervisor answers any plea of the block."
  (str "reply: swarm ss reply to=<ask-id> message=\"grant <n> [<m>m] | yes | no | split"
       " | escalate <model> | respawn | defer <id> | kill -- reason\""))

(defn render
  "One line per plea, then the reply command once. nil for no pleas."
  [pleas now]
  (when (seq pleas)
    (str/join "\n" (conj (mapv #(plea-line % now) pleas) reply-command))))

;; =============================================================================
;; L2: over ports
;; =============================================================================

(defn- pleas-for
  "The open `pleas` whose audience holds `caller`, nearest expiry first."
  [pleas parents caller now]
  (->> pleas
       (filter #(contains? (audience % parents now) caller))
       (sort-by #(or (:expires-at %) Long/MAX_VALUE))
       (mapv #(assoc % :caller caller))))

(defn- claim!
  "The pleas to show now out of `pleas`, recorded in the `shown` atom in the
   same swap, so two concurrent responses never both carry one."
  [shown pleas now]
  (let [pick    #(take max-pleas (due % pleas now))
        [old _] (swap-vals! shown #(mark % (pick %) now))]
    (pick old)))

(defn emit
  "The block body for the caller of `ctx`, or nil. Never throws.
   Ports: :asks (fn [] -> ref of {ask-id entry}, or nil), :parents (fn [] ->
   {child parent}), :now-ms (fn [] -> ms), :shown the atom `due` reads."
  [{:keys [asks parents now-ms shown]} {:keys [caller-id]}]
  (try
    (when-let [pleas (some-> (asks) deref open-pleas not-empty)]
      (when-let [caller (kinship/canonical-id caller-id)]
        (let [now (now-ms)]
          (when-let [mine (not-empty (pleas-for pleas (parents) caller now))]
            (render (claim! shown mine now) now)))))
    (catch Throwable t
      (log/debug t "[pleas] block skipped")
      nil)))

;; =============================================================================
;; L3: boundary
;; =============================================================================

(defn host-parents
  "{child parent} of the host swarm registry, {} off-host. Dead and stale rows
   are included: a parent ling that died is one a plea must climb past."
  []
  (try
    (if-let [all (try-resolve 'hive-mcp.swarm.datascript.queries/get-all-slaves)]
      (lineage/slave-parents (all :include-stale? true))
      {})
    (catch Throwable t
      (log/debug t "[pleas] swarm registry unreadable; pleas reach the parent only")
      {})))

(defonce ^{:private true :doc "{[caller ask-id] {:stage n :at ms}}, bounded by `max-shown`."}
  shown*
  (atom {}))

(def host-ports
  "The ports `pleas-block` emits over."
  {:asks    #'collect/host-pending-asks
   :parents #'host-parents
   :now-ms  #(System/currentTimeMillis)
   :shown   shown*})

(defn pleas-block
  "`:block/pleas` emitter: the open pleas the caller is to be shown now, or nil."
  [ctx]
  (emit host-ports ctx))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Plea
  "A host ask entry of `plea-kind`, with its :ask-id."
  [:map
   [:ask-id {:optional true} :any]
   [:agent-id {:optional true} :any]
   [:parent-id {:optional true} :any]
   [:to {:optional true} :any]
   [:timestamp {:optional true} [:maybe :int]]
   [:expires-at {:optional true} [:maybe :int]]
   [:question {:optional true} :any]
   [:request {:optional true} [:maybe :map]]])

(def Parents
  "{child parent}, as `lineage/slave-parents` answers it."
  [:maybe [:map-of :string :string]])

(def Shown
  [:map-of [:tuple :any :any] [:map [:stage :int] [:at :int]]])

(m/=> open-pleas [:=> [:cat [:maybe [:map-of :any :map]]] [:vector Plea]])
(m/=> chain [:=> [:cat Plea Parents] [:vector [:vector :string]]])
(m/=> audience [:=> [:cat Plea Parents :int] [:set :string]])
(m/=> due [:=> [:cat Shown [:sequential Plea] :int] [:vector Plea]])
(m/=> mark [:=> [:cat Shown [:sequential Plea] :int] Shown])
(m/=> render [:=> [:cat [:maybe [:sequential Plea]] :int] [:maybe :string]])
