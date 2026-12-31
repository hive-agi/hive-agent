;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.inbox-order
  "Ordering of the messages a ling receives over its two routes: the NATS
   inbox (hive-agent.loop.nats-inbox) and the in-process headless dispatch
   (headless-dispatch!). While NATS blips, the host's :delivery chain falls
   back from one route to the other, so a message sent second could reach
   the loop first.

   The host stamps every dispatch with a ling sequence
   {:epoch e :seq n :after m} (hive-mcp.agent.ling.inbox-seq): N numbers the
   message among the ling's dispatches in host process E, and M is the
   highest of the ling's seqs whose hand-off had already succeeded when N was
   sent (nil when none had). Each route, before it hands a stamped message to
   the loop, waits (`await-turn!`) until M was handed off here, and marks N
   handed off (`release!`) once it has. So a message never overtakes one that
   was sent, and accepted, before it.

   A message whose predecessor never arrives (lost, or held in the stream by
   a long outage) is let through after `*hold-ms*`, with a warning: order is
   given up before liveness is.

   An unstamped message (an older host, a spawn's own task) waits for
   nothing. State is process-wide per ling id, like the NATS dedup memory, so
   it outlives a run; `forget!` drops it when the ling is gone."
  (:require [malli.core :as m]
            [taoensso.timbre :as log]))

(def LingSeq
  [:map
   [:epoch :string]
   [:seq :int]
   [:after {:optional true} [:maybe :int]]])

(def ^:dynamic *hold-ms*
  "Longest a message waits for its predecessor before it is let through."
  15000)

(def ^:private keep-per-epoch
  "How many handed-off seqs are remembered per (ling, epoch). Older ones
   collapse into a floor: every seq at or below it counts as handed off."
  512)

(defonce ^:private state
  ;; ling-id -> epoch -> {:floor n :seqs sorted-set}
  (atom {}))

(defonce ^:private monitor (Object.))

(defn stamp
  "The ling sequence carried by X (task opts or a message's meta, under
   :ling-seq, or the stamp itself), when it is a valid one; else nil."
  [x]
  (let [s (if (and (map? x) (contains? x :ling-seq)) (:ling-seq x) x)]
    (when (m/validate LingSeq s) s)))

(defn released?
  "True when seq N of EPOCH was handed off to LING-ID's loop."
  [ling-id epoch n]
  (let [{:keys [floor seqs]} (get-in @state [ling-id epoch])]
    (boolean (or (and floor (<= n floor)) (contains? seqs n)))))

(defn- add-seq
  [{:keys [floor seqs]} n]
  (let [seqs (conj (or seqs (sorted-set)) n)]
    (if (> (count seqs) keep-per-epoch)
      (let [lowest (first seqs)]
        {:floor (max (or floor lowest) lowest) :seqs (disj seqs lowest)})
      {:floor floor :seqs seqs})))

(defn release!
  "Mark the message stamped X handed off to LING-ID's loop and wake every
   waiter. Idempotent; an unstamped X is a no-op."
  [ling-id x]
  (when-let [{:keys [epoch seq]} (stamp x)]
    (swap! state update-in [ling-id epoch] add-seq seq)
    (locking monitor (.notifyAll monitor)))
  nil)

(defn ready?
  "True when a message stamped X may be handed to LING-ID's loop now: it is
   unstamped, has no predecessor, or its predecessor was handed off."
  [ling-id x]
  (let [{:keys [epoch after]} (stamp x)]
    (boolean (or (nil? epoch) (nil? after) (released? ling-id epoch after)))))

(defn await-turn!
  "Block until a message stamped X may be handed to LING-ID's loop
   (`ready?`), at most HOLD-MS (default `*hold-ms*`). Answers :ready, or
   :timeout when it is let through without its predecessor. An interrupt
   propagates (InterruptedException), so a detached consumer stops."
  ([ling-id x] (await-turn! ling-id x *hold-ms*))
  ([ling-id x hold-ms]
   (if (ready? ling-id x)
     :ready
     (let [deadline (+ (System/currentTimeMillis) (long hold-ms))
           out      (locking monitor
                      (loop []
                        (let [left (- deadline (System/currentTimeMillis))]
                          (cond
                            (ready? ling-id x) :ready
                            (<= left 0)       :timeout
                            :else (do (.wait ^Object monitor (long left)) (recur))))))]
       (when (= :timeout out)
         (log/warn "[inbox-order] Predecessor never arrived; delivering out of order"
                   {:ling-id ling-id :ling-seq (stamp x) :hold-ms hold-ms}))
       out))))

(defn forget!
  "Drop LING-ID's ordering memory (the ling is gone for good)."
  [ling-id]
  (swap! state dissoc ling-id)
  nil)

(m/=> stamp [:=> [:cat :any] [:maybe LingSeq]])
(m/=> released? [:=> [:cat :any :string :int] :boolean])
(m/=> ready? [:=> [:cat :any :any] :boolean])
(m/=> await-turn! [:function
                   [:=> [:cat :any :any] [:enum :ready :timeout]]
                   [:=> [:cat :any :any :int] [:enum :ready :timeout]]])
