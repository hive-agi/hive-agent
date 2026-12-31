;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.state
  "The sensorium: the one place sixth-sense holds state.

   A Sensorium owns a sense log (hive-agent.sixth-sense.log), the receptor it
   is tuned to, the class registry it perceives with and a clock. Collectors
   feed it shouts (`sense!`); readers drain it. Every operation is a thin
   swap! over a pure function, so the policy is testable without the atom.

   `sense!` stores every perceived sense regardless of the TUNED receptor:
   tuning is a reader's filter, applied on drain, so re-tuning never loses
   what was already heard. Perception still honours the class registry, so
   progress chatter never enters the log.

   The log's EPOCH is minted here, at the edge, once per log creation: a
   random uuid string, so every hive restart (a fresh process sensorium) or
   log reset yields a new epoch and a receptor holding an old cursor knows to
   drop it. The epoch is part of the log VALUE, so a snapshot carries it: a
   store restored by `attach-store!` brings back the epoch its cursors were
   taken under (the log survived the restart, so the cursors are still
   meaningful), and `upgrade-sensorium` keeps the log, and so its epoch."
  (:require [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.store :as sstore]
            [taoensso.timbre :as log]
            [hive-agent.sixth-sense.suspect :as suspect]
            [hive-agent.sixth-sense.pulse :as pulse]))


(defrecord Sensorium [log* receptor* registry-fn clock cursors* store* project-fn pulse* tunings*])

(defonce ^:private legacy-tunings*
  ;; The per-reader tunings of every sensorium made before the record had
  ;; the cell; shared for the same reason as `legacy-pulse*`.
  (atom {}))

(defonce ^:private legacy-pulse*
  ;; The pulse cell of every sensorium made before the record had one. A
  ;; collector sink bound before a hot reload keeps feeding the OLD
  ;; instance, so the old and the upgraded instance must share one cell.
  (atom pulse/empty-pulse))

(defn mint-epoch
  "A new log epoch. Effectful (randomness): the only place one is made."
  []
  (str (random-uuid)))

(defn ->sensorium
  "A fresh sensorium over a fresh log. Options: :capacity, :receptor,
   :registry-fn (0-arity, default the live class registry), :clock (0-arity
   epoch ms), :epoch (default: minted), :store (an
   hive-agent.sixth-sense.store/ISenseStore; default none, so it remembers
   nothing past the JVM until `attach-store!`), :project-fn (agent-id ->
   project or nil; default the host swarm registry, consulted when any
   sense, lifecycle exit or not, arrives without a real project). Its pulse
   (hive-agent.sixth-sense.pulse) and its per-reader tunings start empty
   and are never persisted."
  ([] (->sensorium {}))
  ([{:keys [capacity receptor registry-fn clock epoch store project-fn]}]
   (->Sensorium (atom (slog/empty-log (or epoch (mint-epoch))
                                      (or capacity slog/default-capacity)))
                (atom (or receptor core/open-receptor))
                (or registry-fn #'classes/registry)
                (or clock #(System/currentTimeMillis))
                (atom {})
                (atom store)
                (or project-fn collect/host-agent-project)
                (atom pulse/empty-pulse)
                (atom {}))))

(defn persist!
  "Save the sensorium's durable state (log + consumer cursors) to its store,
   when it has one. A failing store is logged, never thrown into a sink or
   a reader. A sensorium without a store cell (an earlier shape) has no
   store. Returns true when saved."
  [{:keys [log* cursors* store*]}]
  (when-let [st (some-> store* deref)]
    (try
      (sstore/save-snapshot! st (sstore/snapshot @log* (some-> cursors* deref)))
      true
      (catch Throwable t
        (log/warn t "[sixth-sense] snapshot save failed")
        false))))

(defn attach-store!
  "Back the sensorium with `st`: restore its last snapshot and persist through
   it. Re-attaching the same store (or the same snapshot path) is a no-op:
   start! follows the cold default-sensorium publication and must not append
   the already-restored senses a second time. Returns senses restored."
  [{:keys [log* cursors* store*] :as s} st]
  (if (or (identical? st @store*)
          (and (:path st) (= (:path st) (:path @store*))))
    0
    (let [cap      (:capacity @log*)
          restored (some-> (try (sstore/load-snapshot st)
                                (catch Throwable t
                                  (log/warn t "[sixth-sense] snapshot load failed") nil))
                           (sstore/restore cap))]
      (when restored
        (let [live  @log*
              heard (mapv second (:entries live))
              base  (update (:log restored) :epoch #(or % (slog/epoch live)))]
          (reset! log* (reduce slog/append base heard))
          (swap! cursors* #(merge-with max (:cursors restored) %))))
      (reset! store* st)
      (persist! s)
      (count (:entries (:log restored))))))

;; =============================================================================
;; Listeners — the push seam
;; =============================================================================

(defonce ^:private listeners* (atom {}))

(defn listen!
  "Call `(f sense)` after every sense `sense!` stores, under `key` (a second
   `listen!` with the same key replaces the first). `f` runs on the
   collector's thread, after the sense is appended and persisted, so a
   `drain-for!` made from it already sees the sense. Keep it cheap: hand the
   work to your own thread. A throwing listener is logged and skipped.
   Returns `key`."
  [key f]
  (swap! listeners* assoc key f)
  key)

(defn unlisten!
  "Remove the listener under `key`. Returns nil."
  [key]
  (swap! listeners* dissoc key)
  nil)

(defn listeners
  "The listener keys registered now."
  []
  (set (keys @listeners*)))

(defn- notify! [sense]
  (doseq [[k f] @listeners*]
    (try (f sense)
         (catch Throwable t
           (log/warn t "[sixth-sense] listener threw" {:listener k})))))

(defn- situate
  "Resolve a sense's project from shout data, its own project, prior senses,
   then the host registry when the sender supplied no real project."
  [{:keys [log* project-fn]} shout sense]
  (let [said (or (collect/real-project (some-> shout :data :project-id str))
                 (:sense/project sense))]
    (assoc sense :sense/project
           (collect/exit-project @log* (:sense/agent sense) said
                                 (or project-fn (constantly nil))))))

(defn absorb-exit
  "`log` after hearing lifecycle `exit`, perceived as the (already
   annotated) completion `sense`: `collect/absorb-exit`, and when the exit
   folds into an earlier completion, that completion takes `sense`'s
   delivery :evidence and the stronger :suspect (`suspect/carry`), and a
   changed :suspect is re-announced (`suspect/amend`). Pure."
  [log sense exit]
  (if-let [n (collect/fold-target log exit)]
    (suspect/amend log (slog/update-sense log n #(suspect/carry (update % :sense/detail collect/exit-detail exit)
                                                                sense))
                   n)
    (collect/absorb-exit log sense exit)))

(defn hear
  "`log` after hearing `shout`, perceived as `sense` (nil when it is no
   sense) and, for a lifecycle line, as `exit`. Pure.
   A resolving shout (`suspect/resolving-shout?`), a sense or not, marks its
   speaker's pending attention sense answered. A completion is annotated
   against the log first (`suspect/annotate`: :ended-blocked when the
   agent's newest sense is an unanswered blocked/ask), then folded or
   appended."
  [log shout sense exit]
  (cond
    (nil? sense)
    (let [agent (collect/agent-of shout)]
      (if (and agent (suspect/resolving-shout? shout))
        (suspect/mark-resolved log agent shout)
        log))

    exit
    (absorb-exit log (suspect/annotate log sense) exit)

    :else
    (let [agent (collect/agent-of shout)
          log   (if (and agent (suspect/resolving-shout? shout))
                  (suspect/mark-resolved log agent shout)
                  log)]
      (slog/append log (suspect/annotate log sense)))))

(defn- absorb-exit!
  "Store lifecycle `exit`, perceived as `sense`: folded into the agent's
   completion already heard, or appended as its own sense. Returns the sense
   when appended, nil when folded."
  [{:keys [log*] :as s} shout sense exit]
  (let [sense     (situate s shout sense)
        [old new] (swap-vals! log* hear shout sense exit)]
    (persist! s)
    (when (> (:next new) (:next old))
      (let [stored (second (peek (:entries new)))]
        (notify! stored)
        stored))))

(defn- beat!
  "Record `shout` in the sensorium's pulse, perceived as `sense` (nil when it
   is no sense; pass it SITUATED, so a receptor that admits a ling's sense
   admits its beat) at `now`. When the shout names no real project, the
   beat takes the sense's, else keeps the one it knows, else the one the
   agent's earlier senses carry. It never asks the host registry: `situate`
   already did, once. A sensorium made before the record had a pulse cell
   beats into the shared legacy one. Never throws into a sink."
  [{:keys [pulse* log*]} shout sense now]
  (try
    (when-let [agent (collect/agent-of shout)]
      (let [cell  (or pulse* legacy-pulse*)
            said  (collect/real-project (some-> (or (get-in shout [:data :project-id]) (:project-id shout)) str))
            proj  (or said
                      (collect/real-project (:sense/project sense))
                      (get-in @cell [agent :beat/project])
                      (collect/real-project (collect/exit-project @log* agent nil (constantly nil))))
            shout (cond-> shout (and proj (not said)) (assoc :project-id proj))]
        (swap! cell pulse/beat agent shout sense now)))
    (catch Throwable t
      (log/debug t "[sixth-sense] pulse rejected a shout")))
  nil)

(defn note!
  "Beat the pulse with `shout` alone: no perception, no sense stored, no
   listener told. For a fact the speaker cannot shout itself, such as a
   kill's verdict on a loop that is stuck or gone (event-type aborting or
   aborted). Never throws. Returns nil."
  [{:keys [clock] :as s} shout]
  (beat! s shout nil (clock)))

(defn beats
  "The pulse rows `receptor` (default: the tuned one) admits, now: one per
   ling heard from and not ended (hive-agent.sixth-sense.pulse/view). Reads
   only; consumes nothing."
  ([s] (beats s nil))
  ([{:keys [pulse* receptor* clock]} receptor]
   (pulse/view @(or pulse* legacy-pulse*) (or receptor @receptor*) (clock))))

(defn raw-beats
  "Every beat the pulse still holds, ended and long silent ones included, as
   the maps of hive-agent.sixth-sense.pulse. Reads only."
  [{:keys [pulse*]}]
  (vec (vals @(or pulse* legacy-pulse*))))

(defn sense!
  "Perceive `shout`; when it is a sense, append it, persist, and tell every
   listener (`listen!`). A successful lifecycle exit following the agent's
   completion is folded into it. A sense without a real project (absent or
   \"global\") is situated from earlier senses or the host registry. A
   completion carries any :suspect `hear` finds; a resolving shout that is
   no sense marks its speaker's pending attention sense answered. Every
   shout, sense or not, also beats the speaker's pulse (`beats`).
   Perceived through a nil receptor, so opt-in classes (core/opt-in-classes)
   are stored too; readers filter them on drain.
   Returns the Sense appended (as stored), or nil (not a sense or folded)."
  [{:keys [log* registry-fn clock] :as s} shout]
  (let [now   (clock)
        sense (core/perceive (registry-fn) nil shout now)]
    (if sense
      (if-let [exit (when (= :sense/completed (:sense/class sense))
                      (collect/lifecycle-exit shout))]
        (do (beat! s shout sense now)
            (absorb-exit! s shout sense exit))
        (let [sense (if (collect/real-project (:sense/project sense))
                      sense
                      (situate s shout sense))
              _     (beat! s shout sense now)
              [old new] (swap-vals! log* hear shout sense nil)]
          (when (> (:next new) (:next old))
            (let [stored (second (peek (:entries new)))]
              (persist! s)
              (notify! stored)
              stored))))
      (do (beat! s shout nil now)
          (when (suspect/resolving-shout? shout)
            (let [[old new] (swap-vals! log* hear shout nil nil)]
              (when-not (identical? old new) (persist! s))))
          nil))))

(defn answered!
  "Record that the coordinator answered `to` (an ask id, or an agent id
   whose newest attention sense is then answered), so a completion that
   follows is not suspected of ending blocked. Returns nil."
  [{:keys [log*] :as s} to]
  (when (some? to)
    (swap! log* suspect/mark-to-answered (str to))
    (persist! s))
  nil)

(defn tune!
  "Set the receptor. Throws on an invalid one. Returns it."
  [{:keys [receptor*]} receptor]
  (let [r (or receptor core/open-receptor)]
    (when-not (schema/valid-receptor? r)
      (throw (ex-info "invalid receptor" {:explain (schema/explain-receptor r)})))
    (reset! receptor* r)))

(defn receptor [{:keys [receptor*]}] @receptor*)

(defn tune-for!
  "Set the receptor of ONE reader, `id` (a caller id). The tuned receptor
   of `tune!` is one value for the whole process: a reader that set it
   filtered, and so consumed unseen, every other reader's unscoped drain.
   A reader's own tuning touches nobody else. An open receptor (nil or {})
   clears it. Throws on an invalid one. Returns the reader's receptor."
  [{:keys [tunings*]} id receptor]
  (let [r (or receptor core/open-receptor)]
    (when-not (schema/valid-receptor? r)
      (throw (ex-info "invalid receptor" {:explain (schema/explain-receptor r)})))
    (swap! (or tunings* legacy-tunings*) #(if (seq r) (assoc % id r) (dissoc % id)))
    r))

(defn tuning
  "The receptor reader `id` tuned for itself (`tune-for!`), or nil."
  [{:keys [tunings*]} id]
  (get @(or tunings* legacy-tunings*) id))

(defn drain
  "Senses after `cursor`, through `receptor` (default: the tuned one).
   -> {:senses [Sense] :cursor n :epoch id}"
  ([s cursor] (drain s cursor nil nil))
  ([{:keys [log* receptor*]} cursor receptor limit]
   (select-keys (slog/since @log* cursor (or receptor @receptor*) limit)
                [:senses :cursor :epoch])))

(defn drain-for!
  "Consume-once drain for `consumer`: senses it has not been handed yet,
   through `receptor` (default: the tuned one), and its stored cursor
   advanced past them and persisted. `cursor` (optional) reads after that
   point instead without moving the stored cursor back. Concurrent callers
   under one consumer id each get a disjoint batch.

   A consumer with NO stored cursor and no `cursor` starts at the log's head
   (`slog/claim`): a new reader is not handed the retained backlog; an
   explicit `cursor` 0 reads it (`ss drain from=oldest`).
   -> {:senses [Sense] :cursor n :epoch id :from n :hidden n :orphans n}
   (:from/:hidden/:orphans as `slog/since` counts them: what the receptor
   consumed without handing over, and where the read started)."
  [{:keys [log* receptor* cursors*] :as s} consumer cursor receptor limit]
  (let [batch (loop []
                (let [cs @cursors*
                      {c :cursors b :batch} (slog/claim cs consumer @log* (or receptor @receptor*) limit cursor)]
                  (if (compare-and-set! cursors* cs c)
                    (if (= cs c) (assoc b ::unchanged true) b)
                    (recur))))]
    (when-not (::unchanged batch) (persist! s))
    (select-keys batch [:senses :cursor :epoch :from :hidden :orphans])))

(defn consumer-cursors
  "{consumer-id cursor} as last advanced by `drain-for!`."
  [{:keys [cursors*]}]
  @cursors*)

(defn recent
  [{:keys [log* receptor*]} receptor limit]
  (slog/recent @log* (or receptor @receptor*) limit))

(defn head [{:keys [log*]}] (slog/cursor @log*))

(defn store-path
  "The file the sensorium persists to, when its store has one."
  [{:keys [store*]}]
  (some-> store* deref :path str))

(defn class-registry
  "The class registry the sensorium perceives with, now."
  [{:keys [registry-fn]}]
  (registry-fn))

(def ^:private sensorium-fields
  (mapv keyword (Sensorium/getBasis)))

(defn epoch "The epoch of the sensorium's log." [{:keys [log*]}] (slog/epoch @log*))

(def ^:private registry-fn-class-name
  (.getName (class classes/registry)))

(defn pinned-registry-fn?
  "True when `f` is the default class registry captured as a fn OBJECT
   rather than through its var. Such a fn outlives a hot reload and keeps
   reading the state of the code that made it (1.0.8 remounted over a
   sensorium whose registry fn still answered 1.0.7's classes, so
   :never-started was never perceived). Pure."
  [f]
  (and (fn? f) (not (var? f))
       (= registry-fn-class-name (.getName (class f)))))

(defn current-sensorium?
  "True when `s` is an instance of the Sensorium class loaded now, holds
   every field `->sensorium` produces, its log carries an epoch (a log
   made before epochs existed does not), and it reads the class registry
   through its var (`pinned-registry-fn?`)."
  [s]
  (and (instance? Sensorium s)
       (every? #(some? (get s %)) sensorium-fields)
       (string? (epoch s))
       (not (pinned-registry-fn? (:registry-fn s)))))

(defn upgrade-sensorium
  "`s` as a current Sensorium. A current one is returned unchanged. Anything
   else (a record of an earlier Sensorium class, a map, nil) keeps every
   field it has, so its log, receptor, registry and clock carry over, and
   gains fresh ones for the fields it lacks. A registry fn pinned to the
   code that made it (`pinned-registry-fn?`) is replaced by the var, so a
   remount's classes are perceived at once. A kept log keeps its epoch; one
   from before epochs gains the fresh epoch, set once in its own cell (the
   cell is kept, not copied, so sinks still bound to the old instance feed
   the same log). An instance from before the pulse or the per-reader
   tunings gains the shared legacy cell of each, the one those same sinks
   and readers use. Otherwise touches no global state."
  [s]
  (if (current-sensorium? s)
    s
    (let [fresh (assoc (->sensorium) :pulse* legacy-pulse* :tunings* legacy-tunings*)
          up    (map->Sensorium
                 (into {} (map (fn [k] [k (let [v (when (map? s) (get s k))]
                                             (if (and (some? v)
                                                      (not (and (= :registry-fn k)
                                                                (pinned-registry-fn? v))))
                                               v
                                               (get fresh k)))]))
                       sensorium-fields))]
      (swap! (:log* up) (fn [l] (if (string? (slog/epoch l)) l (assoc l :epoch (epoch fresh)))))
      up)))

;; =============================================================================
;; The process-wide sensorium
;; =============================================================================

(defonce ^:private default* (delay (->sensorium)))

(defonce ^:private current* (atom nil))

(defn default-sensorium
  "The process sensorium, always of the current shape. On cold publication
   restore the durable snapshot before exposing the candidate through
   current*: readers must never observe its temporary fresh epoch. A reload
   with a kept value upgrades it once and shares its log and cursors."
  []
  (locking current*
    (let [c @current*]
      (if (current-sensorium? c)
        c
        (let [base (if (some? c) c @default*)
              up   (upgrade-sensorium base)]
          (when (nil? c)
            (attach-store! up (sstore/default-store)))
          (reset! current* up)
          (when-not (identical? up base)
            (log/info "[sixth-sense] upgraded a stale process sensorium to the current shape"
                      {:from (some-> base class .getName)}))
          up)))))
