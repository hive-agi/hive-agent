;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip
  "How many lings may work on this host at once, and who starts next.

   One decision for every swarm of the host: a request to start a ling is
   admitted, queued with its place and the reason, or refused with the reason.
   Everything is counted in UNITS: a builder (runs JVMs) costs 2, a reader
   (reads and writes notes only) costs 1.

   WORDS
     limit    the units of the memory state; a high load or a full swap takes
              one state off for BUILDERS only, never below :low
     ceiling  limit + :overshoot-places. Nothing passes it, whatever the rule
     helper   a request with a running ancestor
     owed     when every running ling of a swarm is an ancestor of a waiting
              request of that swarm, nobody of it works: the swarm is owed the
              start of its DEEPEST waiting helper. Other swarms do not matter
     line     swarms under their share (limit / swarms with work, at least one
              builder), then priority, then :at, then :arrival. Each :aging-ms
              of waiting raises the priority one level, :high at most (the
              operator may change this rule later)
     head     the first in the line
     old      waiting longer than :aging-ms

   THE DECISION: the first row that applies, again and again until none does
     state   condition                                          answer
     any     the id already waits or runs                       refuse :twice
     crit    -                                                  nobody starts
     other   head within the limit, and all others who are
             owed still fit under the ceiling after it          start  :fits
     other   old head within the limit                          start  :fits
     ok      old head within the ceiling, no strain on it       start  :old-head
     tight   old head within the ceiling, no strain on it       start  :old-head
     other   a helper is owed, another request is an old head   refuse :head-waits
     other   a helper is owed, within the ceiling               start  :deadlock
     other   a helper is owed, over the ceiling                 refuse :ceiling
     any     a helper waited longer than :helper-wait-ms        refuse :waited
     any     else                                               queue
   Of several helpers that are owed a start, the first in the line is answered
   first. The order of :running never matters.
   A cheaper request never overtakes the head.
   At :low only a helper that is owed passes the limit. The same holds for
   builders under strain, that is while a high load or a full swap lowers their
   bound: a host with its swap full is no place for more JVMs than that.

   STATE: without a reader (:no-reader) it is :ok. A reader that says nothing
   (nil), or a state nobody knows, is :tight, and the reason says so.

   THE CASES BEHIND THE ROWS (limit 6 units, ceiling 10, unless stated)
     - Leads L and M wait for h; swarm b works and refills for ever. h is owed
       and starts at once, whatever b does.
     - Leads L0 L1 L2 wait for h0 h1 h2, and x of another swarm waits: h0
       starts, not x. No single request is awaited by all three leads.
     - Every helper asks for helpers itself: the ceiling ends the chain, and a
       refused lead does the work.
     - Limit 4, ceiling 6: lead LA waits for ha, lead LB of another swarm for
       hb, and one of them fits. The first in the line starts.
     - L asks for one helper after another and x is the head: x starts as soon
       as it fits and the owed helper still fits under the ceiling after it.
     - Limit 4, ceiling 8, leads La Lb, helpers ha hb: when ha ends, x does not
       fit and La is owed its next helper, again and again. Once x is old it
       may use the overshoot itself, and starts when the next helper ends.
     - Three swarms never stop asking at :low, so the head is always old. It
       keeps to the limit there, or the ceiling would become the normal state.
     - x ended while its helper k waits, and x is asked for again: k is owed
       nothing yet, so it does not hold x back.
     - L0 waits for h, while L1 and L2 of its swarm wait for a message of L0.
       Nobody can see that they are idle, so nothing is owed. h is refused
       after :helper-wait-ms, and L0 goes on.

   WHAT IS LEFT: lings that fill the whole ceiling (at :low the limit) and never
   end still block the line. Lings that hold the share of their swarm and never
   end keep a request of that swarm that is no helper behind swarms that never
   stop asking. The lease of each ling is what ends both. Memory that stays
   :crit blocks all.

   Pure: values in, values out, the clock included. A host is
     {:running [Ling] :waiting [Request] :now ms}
   The holder of the queue and the effects live elsewhere."
  (:require [hive-agent.swarm.wip.limits :as limits]
            [hive-agent.swarm.wip.reason :as reason]
            [hive-agent.swarm.wip.schema :as s]
            [malli.core :as m]))

(def read-limits
  "The limits a raw config value declares: see hive-agent.swarm.wip.limits."
  limits/read-limits)

;; =============================================================================
;; Stratum 1: units
;; =============================================================================

(def ^:private one-state-worse
  "What load or swap make of a memory state. They never stop builders alone."
  {:ok :tight, :tight :low, :low :low, :crit :crit})

(defn- strains
  "Which of :load and :swap are past their bound in `snapshot`."
  [{:keys [max-load-per-core max-swap-pct]} {:keys [load-per-core swap-used-pct]}]
  (cond-> []
    (and (number? load-per-core) (> load-per-core max-load-per-core)) (conj :load)
    (and (number? swap-used-pct) (> swap-used-pct max-swap-pct))      (conj :swap)))

(defn- read-state
  "The memory :state `snapshot` stands for, and whether anybody read it."
  [snapshot]
  (let [state (if (= :no-reader snapshot) :ok (:state snapshot))]
    (if (contains? one-state-worse state)
      {:state state :reading? true}
      {:state :tight :reading? false})))

(defn capacity
  "The units the host gives under `limits` as `snapshot` reads it:
   :total for every ling together, :builders for the builders among them.
   `snapshot` is :no-reader when nobody reads the host, and nil when the reader
   says nothing; :reading? is false for that and for an unknown state."
  [{:keys [places cost] :as limits} snapshot]
  (let [{:keys [state] :as reading} (read-state snapshot)
        strained (strains limits snapshot)
        in-units #(* (:builder cost) (get places %))]
    (assoc reading
           :strained strained
           :total    (in-units state)
           :builders (in-units (if (seq strained) (one-state-worse state) state)))))

(defn units
  "The units `lings` cost together."
  [{:keys [cost]} lings]
  (transduce (map (comp cost :kind)) + 0 lings))

(defn ceiling
  "`capacity` with the overshoot on top, none at :crit: what nothing may pass."
  [{:keys [cost overshoot-places]} {:keys [state] :as capacity}]
  (let [over (if (= :crit state) 0 (* (:builder cost) overshoot-places))]
    (-> capacity (update :total + over) (update :builders + over))))

(defn- within-total?
  "Do `lings` fit beside `running` when builders have no bound of their own?"
  [limits {:keys [total]} running lings]
  (<= (units limits (into (vec running) lings)) total))

(defn- fit?
  "Do all of `lings` fit beside `running` within `room`, a capacity?"
  [limits {:keys [builders] :as room} running lings]
  (let [builder? #(= :builder (:kind %))]
    (and (within-total? limits room running lings)
         (or (not-any? builder? lings)
             (<= (units limits (filterv builder? (into (vec running) lings))) builders)))))

;; =============================================================================
;; Stratum 2: the line
;; =============================================================================

(def ^:private priority-rank {:high 0 :medium 1 :low 2})

(defn- waited [now {:keys [at]}] (max 0 (- now at)))

(defn- old?
  "Has `request` waited longer than :aging-ms?"
  [{:keys [aging-ms]} now request]
  (> (waited now request) aging-ms))

(defn- rank
  "The priority of `request`, one level better for each :aging-ms it waited."
  [{:keys [aging-ms]} now {:keys [priority] :as request}]
  (max 0 (- (priority-rank priority (priority-rank :medium))
            (quot (waited now request) aging-ms))))

(defn- share
  "The units each swarm with work may hold before it waits behind the others:
   an even part of the capacity, at least one builder."
  [{:keys [cost]} {:keys [total]} {:keys [running waiting]}]
  (let [swarms (count (into #{} (map :swarm) (concat running waiting)))]
    (max (:builder cost) (quot total (max 1 swarms)))))

(defn- held
  "The units the running lings of `swarm` cost."
  [limits running swarm]
  (units limits (filterv #(= swarm (:swarm %)) running)))

(defn- full-swarms
  "The swarms that hold their share of `host`."
  [limits capacity {:keys [running] :as host}]
  (let [part (share limits capacity host)]
    (into #{} (filter #(>= (held limits running %) part)) (map :swarm running))))

(defn line
  "The requests that wait on `host`, in the order they are served."
  [limits capacity {:keys [waiting now] :as host}]
  (let [full? (full-swarms limits capacity host)
        turn  (fn [{:keys [swarm at arrival] :as request}]
                [(if (full? swarm) 1 0) (rank limits now request) at (or arrival 0)])]
    (vec (sort-by turn waiting))))

(defn- put
  "`queue` {:taken #{id} :waiting [r] :refuse [answer]} with `request` waiting,
   as `queued` when given, or refused by name when its id is taken."
  ([queue request] (put queue request request))
  ([{:keys [taken] :as queue} {:keys [id] :as request} queued]
   (if (taken id)
     (update queue :refuse conj {:request request :rule :twice :reason (reason/twice id)})
     (-> queue (update :taken conj id) (update :waiting conj queued)))))

(defn enqueue
  "`request` behind `waiting`, numbered in the order of arrival:
   {:waiting [r] :refuse [{:request r :rule :twice :reason s}]}. An id that
   already waits keeps its place, and the second request is the one refused."
  [waiting {:keys [arrival] :as request}]
  (let [number (or arrival (inc (transduce (keep :arrival) max 0 waiting)))]
    (-> {:taken (into #{} (map :id) waiting) :waiting (vec waiting) :refuse []}
        (put request (assoc request :arrival number))
        (dissoc :taken))))

(defn cancel
  "`waiting` without the request `id`."
  [waiting id]
  (filterv #(not= id (:id %)) waiting))

;; =============================================================================
;; Stratum 3: one step. The requests of `host` are in line here
;; =============================================================================

(defn- helper?
  "Is a ling of `running` an ancestor of `request`?"
  [running {:keys [ancestors]}]
  (boolean (some (comp (set ancestors) :id) running)))

(defn- owed-to
  "The deepest waiting helper of the swarm whose lings and requests these are,
   when all of its lings wait for a helper; else nil."
  [running waiting]
  (let [awaited (into #{} (mapcat :ancestors) waiting)]
    (when (every? (comp awaited :id) running)
      (first (sort-by (comp - count :ancestors) (filterv #(helper? running %) waiting))))))

(defn- owed
  "The helpers that are owed a start, one for each swarm in which nobody works,
   in the order of the line."
  [{:keys [state]} {:keys [running waiting]}]
  (when (not= :crit state)
    (let [asked   (group-by :swarm waiting)
          helpers (into #{} (keep (fn [[swarm lings]] (owed-to lings (get asked swarm))))
                        (group-by :swarm running))]
      (filterv helpers waiting))))

(defn- may-overshoot?
  "May an old `head` pass the limit? Not at :low, and a builder not while load
   or swap already lowers the bound for builders."
  [{:keys [state strained]} {:keys [kind]}]
  (not (or (= :low state)
           (and (= :builder kind) (seq strained)))))

(defn- start-head
  "The start of the head of the line, or nil while it has to wait."
  [limits capacity {:keys [running waiting now] :as host}]
  (when-let [head (first waiting)]
    (let [most   (ceiling limits capacity)
          aged?  (old? limits now head)
          others (remove #{head} (owed capacity host))]
      (cond
        (and (fit? limits capacity running [head])
             (or aged? (fit? limits most running (cons head others))))
        {:start head :rule :fits}

        (and aged? (may-overshoot? capacity head) (fit? limits most running [head]))
        {:start head :rule :old-head}))))

(defn- answer-owed
  "The start or the refusal of the first helper that is owed a start, or nil."
  [limits capacity {:keys [running waiting now] :as host}]
  (when-let [helper (first (owed capacity host))]
    (let [head (first waiting)]
      (cond
        (and (not= head helper) (old? limits now head))
        {:refuse helper :rule :head-waits :head head}

        (fit? limits (ceiling limits capacity) running [helper])
        {:start helper :rule :deadlock}

        :else
        {:refuse helper :rule :ceiling}))))

(defn- give-up-helper
  "The refusal of a helper whose lead has waited for it too long, or nil."
  [{:keys [helper-wait-ms]} {:keys [running waiting now]}]
  (some #(when (and (> (waited now %) helper-wait-ms) (helper? running %))
           {:refuse % :rule :waited})
        waiting))

(defn- next-step
  "The one start or refusal that `host` allows now, or nil."
  [limits capacity host]
  (or (start-head limits capacity host)
      (answer-owed limits capacity host)
      (give-up-helper limits host)))

;; =============================================================================
;; Stratum 4: one look, all steps
;; =============================================================================

(defn- facts
  "What a reason may say about `request` on `host`."
  [limits {:keys [total] :as capacity} {:keys [running now]} request]
  (-> (select-keys capacity [:state :reading? :strained :builders])
      (merge (select-keys request [:id :swarm]))
      (assoc :used (units limits running) :limit total :waited-ms (waited now request))))

(defn- bound-passed
  "The bound of the ceiling that `request` would pass beside `running`."
  [limits capacity running request]
  (let [{:keys [total builders] :as most} (ceiling limits capacity)]
    (if (within-total? limits most running [request])
      {:units builders :builders-only? true}
      {:units total :builders-only? false})))

(defn- refusal
  "The answer for the request that `step` refuses."
  [limits capacity {:keys [running now] :as host} {:keys [refuse rule head]}]
  {:request refuse
   :rule    rule
   :reason  (reason/refused
             rule
             (cond-> (facts limits capacity host refuse)
               head              (assoc :head {:id (:id head) :waited-ms (waited now head)})
               (= :ceiling rule) (assoc :bound (bound-passed limits capacity running refuse))))})

(defn- in-line
  "`look` with the requests of its host in line."
  [limits capacity {:keys [host] :as look}]
  (assoc-in look [:host :waiting] (line limits capacity host)))

(defn- first-look
  "`host` with nobody answered but the requests whose id is taken."
  [{:keys [running waiting] :as host}]
  (let [{:keys [waiting refuse]} (reduce put {:taken (into #{} (map :id) running) :waiting [] :refuse []} waiting)]
    {:host (assoc host :running (vec running) :waiting waiting) :start [] :refuse refuse}))

(defn- take-step
  "`look` after `step`."
  [limits capacity {:keys [host] :as look} {:keys [start refuse rule] :as step}]
  (let [left (update-in look [:host :waiting] cancel (:id (or start refuse)))]
    (if start
      (-> left
          (update-in [:host :running] conj start)
          (update :start conj {:request start :rule rule}))
      (update left :refuse conj (refusal limits capacity host step)))))

(defn next-admitted
  "What becomes of the requests that wait on `host`: who starts now, in order,
   who is refused, and who still waits, in line:
   {:start [{:request r :rule kw}] :refuse [{:request r :rule kw :reason s}]
    :waiting [r]}."
  [limits snapshot host]
  (let [capacity (capacity limits snapshot)]
    (loop [look (in-line limits capacity (first-look host))]
      (if-let [step (next-step limits capacity (:host look))]
        (recur (in-line limits capacity (take-step limits capacity look step)))
        (-> (select-keys look [:start :refuse])
            (assoc :waiting (get-in look [:host :waiting])))))))

;; =============================================================================
;; Stratum 5: the decision for one request
;; =============================================================================

(defn- held-by
  "The rule that holds back `request` on `host`, with `ahead` before it."
  [limits {:keys [state] :as capacity} {:keys [running] :as host} {:keys [request ahead]}]
  (let [full? (full-swarms limits capacity host)]
    (cond
      (= :crit state)                                        :crit
      (and (full? (:swarm request))
           (not-every? (comp full? :swarm) ahead))           :share
      (fit? limits capacity running [request])               :line
      (within-total? limits capacity running [request])      :load
      :else                                                  :limit)))

(defn- queued
  "The answer for `request`, which waits on `host` after `start`."
  [limits capacity {:keys [running] :as host} {:keys [request start]}]
  (let [ahead (into [] (take-while #(not= (:id request) (:id %))) (:waiting host))
        rule  (held-by limits capacity host {:request request :ahead ahead})]
    {:decision :queue
     :place    (inc (count ahead))
     :rule     rule
     :reason   (reason/waiting
                rule
                (assoc (facts limits capacity host request)
                       :held         (held limits running (:swarm request))
                       :share        (share limits capacity host)
                       :ahead        (mapv :id ahead)
                       :first-starts (mapv (comp :id :request) start)))}))

(defn decide
  "May `request` start now, beside what runs and waits on `host`?
     {:decision :admit  :rule kw}
     {:decision :queue  :rule kw :place n :reason s}
     {:decision :refuse :rule kw :reason s}
   each with :used, :limit (units) and :state."
  [limits snapshot {:keys [running] :as host} {:keys [id] :as request}]
  (let [capacity (capacity limits snapshot)
        asked    (enqueue (:waiting host) request)
        {:keys [start refuse waiting]} (next-admitted limits snapshot (assoc host :waiting (:waiting asked)))
        mine     (fn [answers] (some #(when (= id (get-in % [:request :id])) %) answers))
        refused  (mine (concat (:refuse asked) refuse))
        begun    (mine start)
        after    (assoc host :running (into (vec running) (map :request) start) :waiting waiting)]
    (merge {:used (units limits running) :limit (:total capacity) :state (:state capacity)}
           (cond
             refused (assoc (dissoc refused :request) :decision :refuse)
             begun   {:decision :admit :rule (:rule begun)}
             :else   (queued limits capacity after {:request request :start start})))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> capacity [:=> [:cat limits/Limits s/Snapshot] s/Capacity])
(m/=> ceiling [:=> [:cat limits/Limits s/Capacity] s/Capacity])
(m/=> units [:=> [:cat limits/Limits [:sequential s/Ling]] nat-int?])
(m/=> line [:=> [:cat limits/Limits s/Capacity s/Host] [:vector s/Request]])
(m/=> next-admitted [:=> [:cat limits/Limits s/Snapshot s/Host] s/Look])
(m/=> enqueue [:=> [:cat [:sequential s/Request] s/Request] s/Queue])
(m/=> cancel [:=> [:cat [:sequential s/Request] :string] [:vector s/Request]])
(m/=> decide [:=> [:cat limits/Limits s/Snapshot s/Host s/Request] s/Decision])
