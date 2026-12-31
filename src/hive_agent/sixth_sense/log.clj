;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.log
  "The sense log: bounded, cursor-addressed, append-only.

   A log VALUE is {:epoch id :capacity n :next seq-no :entries [[seq-no sense] ...]}.
   :epoch names THIS log: it is supplied by whoever creates the log (the
   state holder mints a fresh uuid string), never derived here, and is
   returned by `since`. Sequence numbers restart at 1 in a new log, so a
   reader that sees a different epoch must drop its cursor and resume from
   the start: a cursor is only meaningful within the epoch it came from.
   Every appended sense gets the next sequence number; the cursor a reader
   holds is the highest sequence number it has seen. Old entries fall off the
   front once :capacity is exceeded, so a reader that lags beyond capacity
   simply resumes at the oldest retained sense (it cannot tell how many it
   missed from the senses alone; `:dropped` on `since` says so).

   Pure functions over the value; the one holder atom lives in
   hive-agent.sixth-sense.state."
  (:require [hive-agent.sixth-sense.core :as core]))

(def default-capacity 512)

(defn empty-log
  "A fresh log named `epoch` (any string the creator chose; the caller owns
   its uniqueness, this fn stays pure)."
  ([epoch] (empty-log epoch default-capacity))
  ([epoch capacity]
   {:epoch epoch :capacity (max 1 (long capacity)) :next 1 :entries []}))

(defn epoch
  "The epoch `log` was created under."
  [log]
  (:epoch log))

(defn cursor
  "The cursor of the newest sense in `log` (0 when nothing was ever logged)."
  [log]
  (dec (:next log)))

(defn run-key
  "The identity of one run's TERMINAL sense: [agent class run-id], or nil
   for a sense that does not end a run (no :sense/terminal?, e.g. an ask or
   a blocker) or has no :run-id in its detail. An AMENDING sense (detail
   :amends n, appended when a late fold changed sense n) is its own
   identity, [agent class run-id n], so it is never taken for a second
   emit of the run it amends."
  [sense]
  (when (:sense/terminal? sense)
    (when-let [run (get-in sense [:sense/detail :run-id])]
      (let [k [(:sense/agent sense) (:sense/class sense) (str run)]
            n (get-in sense [:sense/detail :amends])]
        (if (some? n) (conj k n) k)))))

(defn duplicate?
  "Is `sense` already retained in `log`? Either by :sense/id (the same shout
   by two fanout paths) or by `run-key` (the same run's terminal shout sent
   by two emit paths, each with its own shout id; a run's non-terminal
   senses are all kept). Pure."
  [log sense]
  (let [id  (:sense/id sense)
        rk  (run-key sense)]
    (boolean
     (some (fn [[_ retained]]
             (or (= id (:sense/id retained))
                 (and rk (= rk (run-key retained)))))
           (:entries log)))))

(defn append
  "Log with `sense` appended under the next sequence number, trimmed to
   capacity. A `duplicate?` sense is not appended."
  [log sense]
  (if (duplicate? log sense)
    log
    (let [n       (:next log)
          entries (conj (:entries log) [n (assoc sense :sense/seq n)])
          over    (- (count entries) (:capacity log))]
      (assoc log
             :next (inc n)
             :entries (if (pos? over) (subvec entries over) entries)))))

(defn update-sense
  "Log with the retained sense under sequence number `n` replaced by
   `(f sense)`; unchanged when `n` is no longer retained. Its sequence
   number, and so every cursor, is kept. Pure."
  [log n f]
  (update log :entries (fn [es] (mapv (fn [[k s :as e]] (if (= k n) [k (f s)] e)) es))))

(defn- orphan?
  "A sense that names no parent: no parent-scoped reader will ever hear it."
  [sense]
  (let [p (:sense/parent sense)] (or (nil? p) (and (string? p) (= "" (.trim ^String p))))))

(defn- moot?
  "A pending ask (it names its :ask-id) that is answered: nobody can answer it
   any more. A question a ling only shouted names none and is always heard."
  [{:sense/keys [class detail]}]
  (and (= :sense/ask class)
       (some? (:ask-id detail))
       (true? (:answered detail))))

(defn- hands-over?
  "Does a read through `receptor` (nil = open) hand `sense` over?"
  [receptor sense]
  (and (core/admits? (or receptor core/open-receptor) sense)
       (not (moot? sense))))

(defn since
  "Senses after `cur` (nil = from the oldest retained), filtered by
   `receptor`, oldest first, at most `limit`. A pending ask answered since is
   left out and counted in :hidden (`recent` still shows it).
   -> {:senses [...] :cursor n :epoch id :dropped? bool
       :from cur :hidden n :orphans n}

   The returned cursor is where the next drain should resume: past the last
   RETURNED sense when a limit cut the batch, else the log's head, so a
   receptor that filters everything out still advances. A limit that is not
   positive is no limit: read as \"at most 0\", it returned nothing and still
   advanced to the head, consuming every pending sense unseen.

   What the receptor filtered out on the way is COUNTED, never silent:
   :hidden is how many senses in (:from, :cursor] it did not admit, :orphans
   how many of those name no parent, and :from the cursor this read started
   after, so a reader can replay the span through a wider receptor."
  ([log cur receptor] (since log cur receptor nil))
  ([log cur receptor limit]
   (let [cur      (long (or cur 0))
         limit    (when (and (number? limit) (pos? limit)) limit)
         entries  (:entries log)
         oldest   (or (ffirst entries) (:next log))
         after    (filter #(> (first %) cur) entries)
         admits?  #(hands-over? receptor (second %))
         admitted (filter admits? after)
         taken    (if limit (take limit admitted) admitted)
         cut?     (and limit (> (count admitted) (count taken)))
         cursor'  (if (and cut? (seq taken)) (first (last taken)) (max cur (cursor log)))
         hidden   (->> after (filter #(<= (first %) cursor')) (remove admits?) (map second))]
     {:senses   (mapv second taken)
      :epoch    (epoch log)
      :cursor   cursor'
      :from     cur
      :hidden   (count hidden)
      :orphans  (count (filter orphan? hidden))
      :dropped? (> (dec oldest) cur)})))

(defn stale-cursor?
  "Has `log` rolled past cursor `c`, i.e. did the reader holding it already
   lose senses to the capacity bound? Such a cursor reads exactly what no
   cursor reads (every retained sense, `since` reporting :dropped? either
   way), so keeping it says nothing a new consumer would not. A cursor just
   below the oldest retained sense lost nothing and is not stale. Pure."
  [log c]
  (< c (dec (or (ffirst (:entries log)) (:next log)))))

(defn prune-cursors
  "`cursors` without the consumers whose cursor is a `stale-cursor?` of
   `log`: sessions that stopped draining long enough ago for the log to roll
   past them. Dropping one changes no later drain (see `stale-cursor?`); it
   only stops a dead session being carried, and rewritten to the snapshot,
   forever. `keep-id` is never dropped. Pure."
  ([cursors log] (prune-cursors cursors log nil))
  ([cursors log keep-id]
   (into {}
         (remove (fn [[id c]] (and (not= id keep-id) (stale-cursor? log c))))
         cursors)))

(defn claim
  "One consume-once drain step for `consumer` over `log`. Pure.
   `cursors` is {consumer-id cursor}. Reads after `explicit` when given, else
   after the consumer's stored cursor, and a consumer with NEITHER starts at
   the log's HEAD: it hears what is said from now on, not the backlog that was
   said before it arrived (2026-12-15: a fresh coordinator's first `ss wait`
   was handed a sense 12 hours old). An explicit cursor of 0 reads the
   retained backlog (`ss drain from=oldest`), which is the only way back.

   A stored cursor BEYOND the log's head means the log was reset under it (a
   lost or older snapshot): it reads from the oldest retained instead, trading
   a possible re-delivery for never skipping a sense. Otherwise the stored
   cursor only moves forward, so an explicit replay never re-delivers to the
   next implicit drain; a receptor that filters senses out still consumes
   them for this consumer. Every OTHER consumer the log has rolled past is
   dropped (`prune-cursors`).
   -> {:cursors cursors' :batch {:senses [...] :cursor n :dropped? bool}}"
  [cursors consumer log receptor limit explicit]
  (let [head   (cursor log)
        raw    (get cursors consumer)
        stored (when (and raw (<= raw head)) raw)
        from   (cond (some? explicit) explicit
                     (some? stored)   stored
                     ;; a cursor beyond the head: the log rolled under it
                     (some? raw)      nil
                     :else            head)
        batch  (since log from receptor limit)]
    {:cursors (assoc (prune-cursors cursors log consumer)
                     consumer (max (or stored 0) (:cursor batch)))
     :batch   batch}))

(defn recent
  "The newest `limit` senses admitted by `receptor`, oldest first."
  [log receptor limit]
  (->> (:entries log)
       (map second)
       (filter #(core/admits? (or receptor core/open-receptor) %))
       (take-last (max 0 (long limit)))
       vec))
