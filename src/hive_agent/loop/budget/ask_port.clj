;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget.ask-port
  "The ask port behind the :hivemind budget judge: where a turn-budget
   question becomes a REAL hivemind ask, one the coordinator hears through
   sixth-sense and answers with `swarm ss reply`.

   The judge (hive-agent.loop.budget.hivemind-judge) owns correlation and
   parking: it registers the ask in hive-agent.swarm.hivemind.conversation,
   hands the envelope to the budget's `:ask-fn`, and parks on its own chan.
   This namespace builds that `:ask-fn`. Per ask it

     1. registers the question in the HOST ask table, the atom hive-mcp's
        `hivemind.state/pending-asks` exposes: sixth-sense watches it, and
        `messaging/respond-ask!` (what `ss reply` routes to) answers from it.
        The entry is keyed by the envelope's ask-id and carries the ling's
        :agent-id, :parent-id and :project-id, which sixth-sense lifts onto
        the :ask sense so a receptor tuned to the parent hears it;
     2. announces it on the host channel, best effort, as messaging/ask! does;
     3. bridges the host's reply back onto the judge's chan
        (`conversation/deliver-response!`), and withdraws the host entry when
        the judge's own timeout lapses. It never blocks the caller: the judge
        keeps its one park and its one timeout.

   Why not hive-mcp.hivemind.messaging/ask! itself: it is
   (agent-id question options & {:keys [timeout-ms]}), stores no :parent-id
   or :project-id (so a parent-tuned receptor would never hear the ask), and
   blocks its caller for its own timeout on top of the judge's. The table and
   the respond path are the ones ask! uses, so a reply lands identically.

   hive-mcp is NOT a compile dependency of hive-agent. The host is resolved at
   the boundary (`host-ask-port`) with requiring-resolve; off-host it is nil,
   `with-ask-fn` injects nothing, and the judge falls through to the policy
   chain exactly as it did before this port existed.

   Stratification:
     L1  ask-context, host-entry, ask-event, host-answer   pure
     L2  bridge!, ask!                                    effects through the port
     L3  host-ask-port, ask-fn-for, with-ask-fn           boundary + composition"
  (:require [clojure.core.async :as async]
            [hive-agent.swarm.hivemind.conversation :as conv]
            [taoensso.timbre :as log]
            [hive-agent.events.shout-filters :as sf]))

;; =============================================================================
;; L1: pure
;; =============================================================================

(def answer-options
  "What a responder may say, as the options a host ask lists. Mirrors the
   grammar the judge's question spells out."
  ["yes" "grant <n> [<m>m]" "no" "kill" "split [<n>]" "escalate <model>" "respawn" "defer <hivemind-id>"])

(defn ask-context
  "The identity a ling's asks carry, read off a spawn config. Pure.
   Absent ids are left out rather than carried as nil."
  [cfg]
  (into {} (remove (comp nil? val))
        (select-keys cfg [:agent-id :parent-id :project-id])))

(defn host-entry
  "The host ask-table entry for `envelope`, asked on behalf of `ctx`. Pure.
   The shape messaging/ask! stores, plus the ling's routing ids, plus
   :expires-at when the envelope carries the judge's :timeout-ms, so a
   reader can tell how long the ask stays answerable, :request, what is
   asked and why ({:turns :minutes :reason :progress :plea-id}), and
   :headline, the same in one line."
  [ctx envelope response-chan now]
  (cond-> (merge (select-keys ctx [:parent-id :project-id])
                 {:question      (:question envelope)
                  :options       answer-options
                  :agent-id      (or (:agent-id ctx) (:from envelope))
                  :kind          (get-in envelope [:data :kind])
                  :timestamp     now
                  :response-chan response-chan})
    (get-in envelope [:data :request])
    (assoc :request (select-keys (get-in envelope [:data :request])
                                 [:turns :minutes :reason :progress :plea-id]))
    (get-in envelope [:data :headline]) (assoc :headline (get-in envelope [:data :headline]))
    (number? (:timeout-ms envelope)) (assoc :expires-at (+ now (long (:timeout-ms envelope))))
    ;; A question one hivemind deferred to a peer is addressed: it names the
    ;; peer (:to) and who passed it on, so the peer's receptor can claim it.
    (seq (get-in envelope [:data :request :deferred-by]))
    (assoc :to (:to envelope)
           :deferred-by (get-in envelope [:data :request :deferred-by]))))

(def max-expired
  "How many expired asks a port remembers, so a late `ss reply` to one is
   answered with the expiry instead of being mistaken for an agent id."
  256)

(defn remember-expired
  "`m` {ask-id info} with `id` -> `info` added, the oldest (by :expired-at)
   dropped beyond `max-expired`. Pure."
  [m id info]
  (let [m (assoc m id info)]
    (if (<= (count m) max-expired)
      m
      (into {} (take-last max-expired (sort-by (comp #(or % 0) :expired-at val) m))))))

(defn expired-info
  "What a late reply needs to know about the ask `id` whose host `entry`
   lapsed unanswered at `now`. Pure."
  [id entry envelope now]
  (into {} (remove (comp nil? val))
        {:ask-id     id
         :agent-id   (:agent-id entry)
         :parent-id  (:parent-id entry)
         :project-id (:project-id entry)
         :kind       (:kind entry)
         :requested  (get-in envelope [:data :request :turns])
         :asked-at   (:timestamp entry)
         :expired-at now}))

(defn ask-event
  "The announcement a host channel broadcasts for a registered ask. Pure.
   messaging/ask!'s :hivemind-ask event, plus the routing ids."
  [ask-id entry]
  (merge (select-keys entry [:agent-id :question :options :parent-id :project-id :to :deferred-by])
         {:type :hivemind-ask :ask-id ask-id :timestamp (:timestamp entry)}))

(defn host-answer
  "The judge-facing answer inside a host reply. Pure.

   `respond-ask!` wraps what the coordinator typed as
   {:decision text :by who :ask-id id}. The judge reads free text, so text is
   handed over bare; anything else (a programmatic responder's keyword or map)
   passes through whole for the judge's structured reader."
  [reply]
  (let [decision (when (map? reply) (:decision reply))]
    (if (string? decision) decision reply)))

;; =============================================================================
;; L2: effects through the port
;; =============================================================================

(defn- bridge!
  "Park (in a go block, never the caller) on the host chan until the host
   replies, `timeout-ms` lapses, or the judge stops waiting (the envelope's
   :closed-chan closes). Either way the host entry is withdrawn; a
   reply is delivered to the judge's chan under the same ask-id. An ask that
   lapses unanswered is remembered in the port's :expired table (when it has
   one), so a late `ss reply` to it is told it expired."
  [{:keys [asks expired]} ask-id host-chan timeout-ms envelope]
  (async/go
    (let [[reply port] (async/alts! (cond-> [host-chan (async/timeout timeout-ms)]
                                      (:closed-chan envelope) (conj (:closed-chan envelope)))
                                    :priority true)
          entry        (get @asks ask-id)]
      (swap! asks dissoc ask-id)
      (if (and (identical? port host-chan) (some? reply))
        (conv/deliver-response! ask-id (host-answer reply))
        (when (and expired entry)
          (swap! expired remember-expired ask-id
                 (expired-info ask-id entry envelope (System/currentTimeMillis))))))))

(defn expired-ask
  "The remembered info of the expired ask `id` in `port`, or nil."
  [port id]
  (some-> (:expired port) deref (get id)))

(defonce ^{:doc "The process-wide table of expired budget asks, ask-id ->
   `expired-info`, bounded by `max-expired`. The host port writes it; the
   sixth-sense reply path reads it."}
  expired-asks
  (atom {}))

(defn- announce!
  "Best effort: a host without a channel, or one that throws, still has the
   ask in its table, which is what sixth-sense and `ss reply` read."
  [announce-fn event]
  (when announce-fn
    (try (announce-fn event)
         (catch Throwable t
           (log/debug t "[ask-port] announce failed; ask stays registered")))))

(defn ask!
  "Register `envelope` in the port's host table on behalf of `ctx`, bridge
   its reply to the judge, announce it. Returns the ask-id.

   The ask is a shout of the ling's: it is routed through
   hive-agent.events.shout-filters first. A dropped or diverted ask is
   neither registered nor announced, so the judge parks until its timeout.

   The bridge's timeout is the one the judge parks for (the envelope's
   :timeout-ms), so the host entry lives exactly as long as someone waits on
   it; an envelope without one falls back to the conversation default."
  [port ctx envelope]
  (let [ask-id     (:ask-id envelope)
        timeout-ms (long (or (:timeout-ms envelope) conv/default-ask-timeout-ms))
        host-chan  (async/chan 1)
        entry      (host-entry ctx (assoc envelope :timeout-ms timeout-ms) host-chan
                               (System/currentTimeMillis))]
    (sf/shout! {:agent-id   (:agent-id entry)
                :event-type :hivemind-ask
                :message    (:question entry)
                :data       (dissoc entry :response-chan)}
               (fn [_]
                 (swap! (:asks port) assoc ask-id entry)
                 (bridge! port ask-id host-chan timeout-ms envelope)
                 (announce! (:announce! port) (ask-event ask-id entry))))
    ask-id))

;; =============================================================================
;; L3: boundary resolution + composition
;; =============================================================================

(defn host-ask-port
  "hive-mcp's hivemind ask surface as a port map
   {:asks atom :announce! f? :expired atom}, or nil off-host. Present only
   when the reply path (`respond-ask!`) is, so an ask is never registered
   where nobody can answer it. :expired is the process-wide `expired-asks`."
  []
  (try
    (let [rr      (fn [s] (try (requiring-resolve s)
                               (catch Throwable _host-absent nil)))
          respond (rr 'hive-mcp.hivemind.messaging/respond-ask!)
          asks    (some-> (rr 'hive-mcp.hivemind.state/pending-asks) deref)]
      (when (and respond (instance? clojure.lang.IAtom asks))
        {:asks asks :announce! (rr 'hive-mcp.channel.core/broadcast!) :expired expired-asks}))
    (catch Throwable t
      (log/debug t "[ask-port] host ask surface unresolvable; judge stays on policy")
      nil)))

(defn ask-fn-for
  "The judge's `:ask-fn` for the ling `ctx` names, over `port`; nil when
   there is no port."
  [port ctx]
  (when port
    (fn ask-fn [envelope] (ask! port ctx envelope))))

(defn with-ask-fn
  "`cfg` with an `:ask-fn` in its `:turn-budget` lease spec, for the ling
   `ctx` names (default: the config's own ids) over the port `port-fn`
   resolves (default: the host). A config with no lease spec gets one holding
   only the :ask-fn: the default :vitals judge puts a stuck run to the
   hivemind, so every ling must be able to ask. Unchanged when the lease
   spec is not a map, already carries an :ask-fn, or no port resolves."
  ([cfg] (with-ask-fn cfg (ask-context cfg)))
  ([cfg ctx] (with-ask-fn cfg ctx host-ask-port))
  ([cfg ctx port-fn]
   (let [tb (:turn-budget cfg)]
     (if (and (or (nil? tb) (map? tb)) (nil? (:ask-fn tb)))
       (if-let [f (ask-fn-for (port-fn) ctx)]
         (assoc-in cfg [:turn-budget :ask-fn] f)
         cfg)
       cfg))))
