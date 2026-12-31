;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.leases
  "`ss leases` and `ss grant`: a supervisor reads the live leases of its lings
   and extends one before it asks.

   Both answer plain data; hive-agent.sixth-sense.mcp-tool puts it on the
   wire. The effects are a port map (`default-port`):
     :entries  0-arity -> {agent-id lease entry} (the live ledger)
     :parents  0-arity -> {child parent} of the host swarm registry, which
               still knows an ancestor whose own run has ended
     :request! (budget* request) -> {:budget after}, budget/request!
     :notify!  {:to :from :text} -> queued?, tells the ling what it was given
               (optional), ledger/say-notify!
     :now-ms   0-arity -> epoch ms

   Who may grant: only an ancestor of the ling (hive-agent.swarm.kinship). The
   parent chain is read from the live ledger, then the host registry, never
   from what a shout claims."
  (:require [clojure.string :as str]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.lineage :as lineage]
            [malli.core :as m]
            [hive-agent.swarm.kinship :as kinship]
            [taoensso.timbre :as log]))

(defn default-port
  "The process ledger, the host registry's parent chain and the budget's own
   request path."
  []
  {:entries  ledger/entries
   :parents  api/host-parents
   :request! budget/request!
   :notify!  ledger/say-notify!
   :now-ms   #(System/currentTimeMillis)})

;; =============================================================================
;; Pure
;; =============================================================================

(defn parent-chain
  "{child parent} of the live `entries` over the registry's `host-parents`; a
   live lease wins. Pure."
  [host-parents entries]
  (merge {} host-parents (ledger/parent-links entries)))

(defn visible-rows
  "`rows` (ledger/lease-row) that `caller` may read, each with its :relation to
   the caller: its own lease, every ling under it, and the parent and siblings
   it could borrow from. A nil caller (a transport that names none) reads all.
   Pure."
  [parent-of caller rows]
  (if (nil? caller)
    (vec rows)
    (let [kin (kinship/relations parent-of caller (mapv :agent rows))]
      (into [] (keep (fn [row]
                       (when-let [k (kin (kinship/canonical-id (:agent row)))]
                         (assoc row :relation k))))
            rows))))

(defn added
  "What a grant really changed between two readings of a lease:
   {:turns n :minutes x}. Pure."
  [before after]
  (let [granted #(long (get-in % [:time :time/granted-ms] 0))]
    {:turns   (max 0 (- (budget/limit after) (budget/limit before)))
     :minutes (/ (max 0 (- (granted after) (granted before))) 60000.0)}))

(defn- shortfalls
  "One sentence per asked part of a grant that added nothing. Pure."
  [{:keys [turns minutes]} got lease]
  (cond-> []
    (and turns (zero? (:turns got)))
    (conj (str "no turns were added: the lease stands at " (budget/limit lease)
               " of a hard cap of " (:hard-cap lease) " and a ceiling of " (:ceiling lease)))
    (and minutes (zero? (:minutes got)))
    (conj (if (:time lease)
            "no minutes were added: the lease did not take them"
            "no minutes were added: the run has no clock"))))

(defn- landed
  "The parts of a grant that added something, in words. Pure."
  [{:keys [turns minutes]}]
  (cond-> []
    (pos? turns)   (conj (str turns " turns"))
    (pos? minutes) (conj (str minutes " minutes"))))

(defn grant-notice
  "What the ling is told about a grant that `got` it something, on the lease
   `after`. Pure."
  [{:keys [caller reason]} got after]
  (str "Your supervisor " caller " extended your lease by " (str/join " and " (landed got))
       (when reason (str ": " reason))
       ". You now have " (budget/remaining after) " turns left of " (budget/limit after) "."))

(defn grant-answer
  "The answer to a grant `asked` {:turns :minutes} (a part not asked for is
   nil) of `to`, from the lease before and after. :ok only when every part
   asked for added something; a part that did land is named, so nobody sends
   it twice. Pure."
  [to asked before after]
  (let [got   (added before after)
        short (shortfalls asked got after)
        given (landed got)]
    (cond-> {:ok        (empty? short)
             :to        to
             :asked     (into {} (remove (comp nil? val)) asked)
             :added     got
             :used      (long (:used after 0))
             :granted   (budget/limit after)
             :remaining (budget/remaining after)
             :hard-cap  (:hard-cap after)}
      (and (nil? (:minutes asked)) (pos? (:minutes got)))
      (assoc :note (str "its clock had run out, so " (:minutes got) " minutes came with the turns"))

      (seq short)
      (assoc :error (str (str/join "; " short)
                         (when (seq given)
                           (str ". Already applied, do not send again: "
                                (str/join " and " given))))))))

(defn- too-late
  "Why a grant to `to` on its last call was refused, and what to do. Pure."
  [to run-id]
  (str "nothing was added: " to " ran out and " budget/ending-text
       (when run-id
         (str ". Continue it with a fresh lease once it has ended: agent spawn resume={\"run_id\":\""
              run-id "\"}"))))

(defn- amount
  "`v`, a number or its text, as a whole number from 1 to 100000; nil when
   absent or blank, :bad otherwise. Pure."
  [v]
  (let [v (if (string? v) (not-empty (str/trim v)) v)
        n (cond (integer? v) v
                (string? v)  (parse-long v)
                (and (number? v) (== v (Math/floor (double v)))) (long v))]
    (cond (nil? v)                  nil
          (and n (<= 1 n 100000))   (long n)
          :else                     :bad)))

(defn- malformed
  "What is wrong with the grant call itself, or nil. Pure."
  [{:keys [to turns minutes]}]
  (cond
    (nil? to)                      "grant needs `to`, the agent id of a running ling"
    (some #{:bad} [turns minutes]) "`turns` and `minutes` must be whole numbers, at least 1"
    (not (or turns minutes))       "grant needs `turns` or `minutes`"))

(defn- unanswerable
  "Why a well-formed grant cannot reach the lease `entry`: no caller, no
   lease, no authority over it, or minutes alone for a run without a clock.
   nil when it can."
  [{:keys [caller to turns]} entry parent-of]
  (cond
    (nil? caller)
    "the call names no caller, so nothing shows you supervise this ling"

    (nil? entry)
    (str to " has no live turn lease here: its run ended, has not started, or runs on a "
         "backend that holds none")

    (not (kinship/may-extend? parent-of caller to))
    (str "only an ancestor of " to " may extend it, and " caller " is not one")

    (and (nil? turns) (nil? (:time @(:budget* entry))))
    (str to " runs without a clock, so there are no minutes to extend; grant turns instead")))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn leases
  "The live leases `caller` may read (`visible-rows`), by agent id."
  [{:keys [entries parents now-ms]} caller]
  (let [live (entries)
        now  (now-ms)]
    (visible-rows (parent-chain (parents) live) caller
                  (mapv (fn [[id entry]] (ledger/lease-row id entry now))
                        (sort-by key live)))))

(defn- told?
  "Tell the ling what it was given. A port that throws costs the notice, never
   the grant."
  [notify! message]
  (try (boolean (when notify! (notify! message)))
       (catch Throwable t
         (log/warn t "[leases] the ling was not told of a grant" (select-keys message [:to :from]))
         false)))

(defn- extend!
  "Put a sound grant to the lease of `entry`, tell the ling, answer the caller.
   A run on its last call takes nothing: the answer names the run to resume."
  [{:keys [request! notify!]} {:keys [budget* run-id]} {:keys [caller to turns minutes reason] :as ask}]
  (let [before @budget*
        {:keys [budget]}
        (request! budget* (cond-> {:source :external
                                   :turns  (or turns 0)
                                   :grow?  true
                                   :reason (or reason (str "granted by " caller))}
                            minutes (assoc :minutes minutes)))
        answer (grant-answer to (select-keys ask [:turns :minutes]) before budget)]
    (cond
      (:ending? budget)
      {:ok false :to to :run-id run-id :error (too-late to run-id)}

      (seq (landed (:added answer)))
      (assoc answer :told (told? notify! {:to to :from caller
                                          :text (grant-notice ask (:added answer) budget)}))

      :else answer)))

(defn grant!
  "Extend the live lease of ling `to` by `turns` and/or `minutes`, as `caller`,
   because of `message`. One external budget/request! with :grow? true: the
   budget decides how far its hard cap grows. The ling is told what it got
   (:told, whether the notice was queued). The answer reports what the lease
   really gained (`grant-answer`), or {:ok false :error str}."
  [{:keys [entries parents] :as port} {:keys [caller to turns minutes message]}]
  (let [live  (entries)
        to    (some-> to str str/trim not-empty)
        ask   {:caller caller :to to :turns (amount turns) :minutes (amount minutes)
               :reason (some-> message str str/trim not-empty)}
        entry (get live to)]
    (if-let [why (or (malformed ask)
                     (unanswerable ask entry (parent-chain (parents) live)))]
      {:ok false :to to :error why}
      (extend! port entry ask))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> parent-chain [:=> [:cat [:maybe lineage/Parents] ledger/Entries] [:map-of :string :string]])
(m/=> visible-rows [:=> [:cat [:map-of :string :string] [:maybe :string]
                         [:sequential [:map [:agent :string]]]]
                    [:vector [:map [:agent :string]]]])
(m/=> leases [:=> [:cat :map [:maybe :string]] [:vector :map]])
(m/=> grant! [:=> [:cat :map :map] [:map [:ok :boolean]]])
