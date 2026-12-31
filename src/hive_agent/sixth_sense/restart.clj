;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.restart
  "Host-restart orphans. When the host JVM restarts while a ling is running,
   its registry row is restored and then retired with no loop behind it. That
   ling becomes ONE :error sense with termination :host-restart, sent to its
   parent. The sense names the agent, parent, cwd and project, the restore
   time, and the last real event before the restart.

   Pure. The spawn shape is hive-agent.sixth-sense.liveness/slave->spawn's;
   these keys are read from a restored registry row:
     :restored-at      when the row was restored (epoch ms or Date)
     :restored-status  the status the row had before it was restored
     :last-event-at    the ling's last real event, never the restore time
     :retired?         nothing is alive behind the row now

   Identity: the shout id is agent + last real event. A second restart that
   restores the same dead ling again yields the same id, and the persisted
   sense log drops the duplicate."
  (:require [clojure.string :as str]
            [malli.core :as m])
  (:import [java.util Date]))

(def termination :host-restart)

(def running-statuses
  "Statuses a ling holds while its loop is doing work. A row restored with
   one of them was cut off by the restart. :idle is left out because a
   finished headless ling rests there."
  #{:working :initializing :spawning :starting :blocked})

(def retired-statuses #{:zombie :terminated :dead :orphaned :error})

(defn epoch-ms
  "`t` (epoch ms or a Date) as epoch ms, else nil."
  [t]
  (cond (number? t) (long t)
        (instance? Date t) (.getTime ^Date t)
        :else nil))

(defn- kw [v]
  (cond (keyword? v) v
        (and (string? v) (not (str/blank? v))) (keyword (str/replace (str/trim v) #"^:" ""))
        :else nil))

(defn restore-facts
  "The restore facts of a registry `slave` row as spawn keys, or {} for a
   row that was not restored."
  [slave]
  (if-let [restored-at (epoch-ms (:slave/restored-at slave))]
    (cond-> {:restored-at restored-at
             :retired?    (boolean (or (false? (:slave/alive? slave))
                                       (contains? retired-statuses (kw (:slave/status slave)))))}
      (kw (:slave/restored-status slave)) (assoc :restored-status (kw (:slave/restored-status slave)))
      (epoch-ms (:slave/last-event-at slave)) (assoc :last-event-at (epoch-ms (:slave/last-event-at slave))))
    {}))

(defn restored?
  "Was `spawn` restored from an earlier host?"
  [spawn]
  (some? (:restored-at spawn)))

(defn- names-parent? [{:keys [parent]}]
  (and (string? parent) (not (str/blank? parent))))

(defn orphaned?
  "Was `spawn` running when the host restarted, with no loop behind it now
   and a parent to tell?"
  [{:keys [retired? restored-status] :as spawn}]
  (boolean (and (restored? spawn)
                retired?
                (contains? running-statuses restored-status)
                (names-parent? spawn))))

(defn- iso [ms] (when ms (str (java.time.Instant/ofEpochMilli (long ms)))))

(defn orphan-shout
  "The shout an orphaned `spawn` is perceived through, at `now`."
  [{:keys [agent parent cwd project restored-at last-event-at]} now]
  {:agent-id   agent
   :event-type :error
   :shout-id   (str "host-restart:" agent "@" (or last-event-at "unknown"))
   :parent-id  parent
   :project-id project
   :timestamp  now
   :message    (str "ling " agent " stopped: the host restarted at " (iso restored-at)
                    " and no loop resumed it (parent " parent ", cwd " (or cwd "unknown")
                    ", last event " (or (iso last-event-at) "unknown") ")")
   :data       (cond-> {:termination termination :restored-at restored-at}
                 last-event-at (assoc :last-event-at last-event-at)
                 cwd           (assoc :cwd cwd))})

;; =============================================================================
;; Contracts
;; =============================================================================

(def Time
  "A point in time as a registry row records it: epoch ms or a Date."
  [:or :int [:fn {:gen/schema :int :gen/fmap (fn [ms] (Date. (long ms)))} #(instance? Date %)]])

(def Status
  "A registry status: a keyword, or a string that names one."
  [:maybe [:or :keyword :string]])

(def SlaveRow
  "A host swarm-registry slave row, as far as `restore-facts` reads it."
  [:map
   [:slave/restored-at {:optional true} [:maybe Time]]
   [:slave/restored-status {:optional true} Status]
   [:slave/last-event-at {:optional true} [:maybe Time]]
   [:slave/status {:optional true} Status]
   [:slave/alive? {:optional true} [:maybe :boolean]]])

(def RestoreFacts
  "The spawn keys of a restored row; {} for a row that was not restored."
  [:or
   [:map {:closed true}]
   [:map {:closed true}
    [:restored-at :int]
    [:retired? :boolean]
    [:restored-status {:optional true} :keyword]
    [:last-event-at {:optional true} :int]]])

(def Spawn
  "A spawn as liveness/slave->spawn builds it, open: the keys read here."
  [:map
   [:agent {:optional true} [:maybe :string]]
   [:parent {:optional true} [:maybe :string]]
   [:cwd {:optional true} [:maybe :string]]
   [:project {:optional true} [:maybe :string]]
   [:restored-at {:optional true} [:maybe :int]]
   [:restored-status {:optional true} [:maybe :keyword]]
   [:last-event-at {:optional true} [:maybe :int]]
   [:retired? {:optional true} [:maybe :boolean]]])

(def OrphanShout
  "The :error shout an orphaned ling is perceived through."
  [:map
   [:agent-id [:maybe :string]]
   [:event-type [:= :error]]
   [:shout-id [:and :string [:fn #(str/starts-with? % "host-restart:")]]]
   [:parent-id [:maybe :string]]
   [:project-id [:maybe :string]]
   [:timestamp :any]
   [:message :string]
   [:data [:map
           [:termination [:= termination]]
           [:restored-at [:maybe :int]]
           [:last-event-at {:optional true} :int]
           [:cwd {:optional true} :string]]]])

(m/=> epoch-ms [:=> [:cat :any] [:maybe :int]])
(m/=> restore-facts [:=> [:cat SlaveRow] RestoreFacts])
(m/=> restored? [:=> [:cat Spawn] :boolean])
(m/=> orphaned? [:=> [:cat Spawn] :boolean])
(m/=> orphan-shout [:=> [:cat Spawn :any] OrphanShout])
