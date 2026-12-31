;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip-queue.pump
  "The pump of the line of waiting spawns (hive-agent.swarm.wip-queue): it takes
   from the line who may start, starts them through the host, and tells what
   became of those who will not start."
  (:require [clojure.string :as str]
            [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.wip :as wip]
            [hive-agent.swarm.wip-queue.places :as places]
            [hive-agent.swarm.wip-queue.reading :as reading]
            [hive-agent.swarm.wip.reason :as reason]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Taking from the line, under the lock
;; =============================================================================

(defn- why-never
  "Why `request` must not start any more, or nil."
  [{:keys [ended]} {:keys [limits now present? blind?]} {:keys [spawner parent at]}]
  (cond
    (> (- now at) (:max-wait-ms limits))
    (str "it waited " (reason/minutes (:max-wait-ms limits)) " for a place, the longest a spawn may wait")

    (= :killed (ended parent))
    (str "its parent " parent " was killed")

    (some-> spawner ended)
    (str spawner ", who asked for it, " ({:killed "was killed" :ended "has ended"} (ended spawner)))

    (not (or blind?
             (nil? spawner)
             (str/starts-with? spawner "coordinator")
             (present? (kinship/canonical-id spawner))))
    (str spawner " has no registry row any more, so nobody can say what the new ling may do")))

(defn- take-startable!
  "Take from the line who may start now, with their places reserved, and those
   who never will: {:start [request] :drop [{:request r :reason s}]}."
  [{:keys [state*] :as port}]
  (when (seq (:waiting @state*))
    (let [{:keys [now waiting] :as host} (reading/observe! port)
          judged   (map #(hash-map :request % :reason (why-never port host %)) waiting)
          {:keys [start refuse waiting]} (reading/look host (map :request (remove :reason judged)))
          requests (mapv :request start)]
      (run! #(reading/reserve! port now true %) requests)
      (swap! state* assoc :waiting waiting)
      {:start requests
       :drop  (into (filterv :reason judged) refuse)})))

(defn- take-broken!
  "Take the broken places out of the state, and answer them."
  [{:keys [state*]}]
  (let [broken (places/broken @state*)]
    (when (seq broken) (swap! state* places/free (keys broken)))
    (vals broken)))

;; =============================================================================
;; Telling
;; =============================================================================

(defn- say!
  "Send `shout`, which is about a ling and not from it, so the host leaves the
   status of that ling alone: \"x started\" would set a finished x to work again,
   and its row would hold a place for good. A shout that fails is logged: telling
   costs nobody a start."
  [{:keys [shout!]} shout]
  (try (shout! (assoc shout :status-neutral? true))
       (catch Throwable t (log/warn t "[wip-queue] nobody was told:" (:message shout)))))

(defn- tell!
  "Shout `message` about `request` to the nearest ancestor that still runs.
   Marked deliberate, because progress that is not reads as telemetry and wakes
   nobody."
  [{:keys [ended] :as port} {:keys [id parent above project]} event-type message]
  (say! port (cond-> {:agent-id    id
                      :event-type  event-type
                      :parent-id   (or (first (remove ended (cons parent above))) parent)
                      :task        "queued spawn"
                      :message     message
                      :deliberate? true}
               project (assoc :project-id project))))

(defn- dropped
  "What to tell when the spawn `id` will not start: [event-type message]."
  [id error]
  [:error (str "The queued spawn " id " was not started and no longer waits: " error)])

(defn- tell-dropped!
  "Tell why the spawn will not start. Touches no place: another ling may hold
   one under this name."
  [port {:keys [id] :as request} error]
  (let [[event-type message] (dropped id error)]
    (tell! port request event-type message)))

(defn- tell-broken!
  "Tell of a `place` that nobody could read: a fault of this code, not of a ling."
  [port place]
  (log/error "[wip-queue] dropped a broken place" place)
  (say! port {:agent-id    (str (:id place "spawn-queue"))
              :event-type  :error
              :parent-id   (:spawner place)
              :task        "spawn queue"
              :message     (str "The spawn queue dropped a broken place, " (pr-str place)
                                ". It holds nobody back. Please report it.")
              :deliberate? true}))

;; =============================================================================
;; One start
;; =============================================================================

;; Each of the next three changes the places as one kind of answer asks for, and
;; answers what to tell then, [event-type message], or nil. Call them under the
;; lock.

(defn- wait-again!
  "Put `request`, which the host cannot start for the passing reason `hold`,
   back at its old place, to be tried again in `retry-ms`. The parent is told
   when the reason is a new one. One that was cancelled during its start does
   not come back."
  [{:keys [state* now-ms]} {:keys [id ticket] was :hold :as request} {:keys [retry-ms error hold]}]
  (let [{:keys [waiting reserved]} @state*
        hold (or hold :host)
        held (assoc request :hold hold :not-before (+ (now-ms) retry-ms))
        {[twice] :refuse line :waiting} (when-not (get-in reserved [ticket :cancelled?])
                                          (wip/enqueue waiting held))]
    (swap! state* #(cond-> (places/free % [ticket]) line (assoc :waiting line)))
    (cond
      twice                   (dropped id (:reason twice))
      (and line (not= was hold))
      [:progress (str "The queued spawn " id " keeps its place and is tried again: " error)])))

(defn- give-up!
  "Free the place of a start that failed."
  [{:keys [state*]} {:keys [id ticket]} error]
  (swap! state* places/free [ticket])
  (dropped id error))

(defn- has-started!
  "Hold the place of `request`, which started, until the registry shows its row."
  [{:keys [state* now-ms]} {:keys [id ticket]}]
  (swap! state* places/change ticket assoc :starting? false :until (+ (now-ms) places/reservation-ms))
  (log/info "[wip-queue] started" id)
  [:progress (str "The queued spawn " id " started.")])

(defn- too-shallow
  "Why `request` may not start now although it was asked rightly, or nil: it
   would sit nearer to the root than at the ask, and could spawn that much
   deeper than its grant allows. Happens when nobody knows who asked and the row
   of the parent it names is gone."
  [{:keys [authority]} {:keys [id depth spawner params]}]
  (let [{now :depth} (authority spawner params)]
    (when (and depth now (< now depth))
      (str id " was asked at depth " depth " and would start at depth " now
           ", from where it could spawn deeper than it may"))))

(defn- answer-of
  "What the host answers to the start of `request`. It is not asked when the card
   is taken by now, or the place in the tree has changed."
  [{:keys [start! card-taken] :as port} request]
  (try (if-let [why (or (card-taken request) (too-shallow port request))]
         {:error why}
         (start! request))
       (catch Throwable t {:error (str "the start failed: " (ex-message t))})))

(defn- settle!
  "Do what the `answer` to the start of `request` asks for, in one step, and tell
   it. When the line gave up on the start before it answered, its place is gone,
   its drop is told, and only a ling that runs after all is news."
  [{:keys [state*] :as port} {:keys [id ticket] :as request} {:keys [ok? retry-ms error] :as answer}]
  (let [[event-type message]
        (locking state*
          (let [late? (places/abandoned? @state* ticket id)]
            (swap! state* places/forget ticket)
            (cond
              ok?      (has-started! port request)
              late?    nil
              retry-ms (wait-again! port request answer)
              :else    (give-up! port request error))))]
    (when event-type (tell! port request event-type message))))

(defn- start-one!
  "Start `request`, whose place is reserved."
  [port request]
  (settle! port request (answer-of port request)))

;; =============================================================================
;; The pump
;; =============================================================================

(defn- launch!
  "Run the start of `request` beside this one. When that cannot even begin, it
   is a start that failed."
  [{:keys [async!] :as port} request]
  (try (async! #(start-one! port request))
       (catch Throwable t (settle! port request {:error (str "the start failed: " (ex-message t))}))))

(defn- take-overdue!
  "Give up on the starts that have not answered in time, and answer their places."
  [{:keys [state* now-ms]}]
  (let [overdue (places/overdue @state* (now-ms))]
    (when (seq overdue) (swap! state* places/abandon overdue))
    (vals overdue)))

(defn- tell-overdue!
  [port {:keys [child-of] :as place}]
  (tell-dropped! port (assoc place :parent child-of)
                 (str "the host has not answered for " (reason/minutes places/start-ms)
                      ". Should it start after all, you are told")))

(defn pump!
  "Give up on the starts that do not answer, start everyone in the line who may
   start now, then tell those who will not. Answers the ids of the started."
  [{:keys [state*] :as port}]
  (let [{:keys [overdue start drop broken]}
        (locking state*
          (let [overdue (take-overdue! port)]
            (assoc (take-startable! port) :overdue overdue :broken (take-broken! port))))]
    (run! (partial launch! port) start)
    (run! (partial tell-overdue! port) overdue)
    (doseq [{:keys [request reason]} drop] (tell-dropped! port request reason))
    (run! (partial tell-broken! port) broken)
    (mapv :id start)))

(m/=> pump! [:=> [:cat :map] [:vector :string]])
