;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.flow
  "A live stream of loop facts, and a human message into a running loop.

   The one seam a vessel-side consumer (hive-olympus) uses without knowing
   the event system. It resolves this namespace lazily (`requiring-resolve`),
   so nothing here is a compile dependency of anyone.

     (subscribe! key f)   f receives one FlowEvent per loop fact, on its OWN
                          bounded worker: a subscriber never runs on the
                          loop thread, and a delivery that finds its queue
                          full is dropped and counted (`sub-queue-cap`).
                          After `max-failures` throws in a row it is dropped.
     (unsubscribe! key)
     (recent agent-id n)  the last N FlowEvents of AGENT-ID from a bounded
                          per-agent ring, so a panel opened mid-run is not
                          empty. A ring is evicted `linger-ms` after the
                          agent's session ended.
     (say! {:agent-id :text :origin})
                          queue TEXT for the agent's running loop. Answers
                          {:sent? true} or {:sent? false :reason kw}
                          (:blank-text :text-too-long :unknown-agent
                          :no-origin :bad-origin :not-running :send-failed).
                          ORIGIN is a structured value
                          {:origin/kind :human|:agent|:coordinator
                           :origin/principal str}; a call that names no
                          origin is REFUSED (:no-origin) \u2014 there is no
                          \"human\" default \u2014 and the principal must match
                          `principal-pattern`, so it cannot forge the header.
                          The injected user message and its transcript entry
                          render the header from that origin
                          (hive-agent.loop.inbox/user-message).

   Where each kind comes from (no new emit site but :loop/message-queued,
   the one fact no event carried):
     :turn-started    :loop/turn-started
     :llm-request     :llm/request-started
     :llm-response    :transcript/entry-recorded, assistant row (or the
                      error row), text and tool names
     :tool-requested  the same row, one per tool call, arguments through the
                      transcript's redaction path (entry/tool-call-summaries)
     :tool-completed  :transcript/entry-recorded, tool row
     :message-in      :loop/message-queued (say!, a coordinator dispatch, a
                      NATS inbox delivery), with its origin. It means
                      QUEUED: :loop/message-delivered and :loop/message-dropped
                      (hive-agent.loop.bb-agentic) say whether the loop read
                      it or the run ended with it still waiting.
     :outcome         :loop/session-ended; a parked run names the successor
                      that continues it (:flow/successor-id)
   Every :flow/text and :flow/thinking is passed through the same
   secret-shape redaction tool arguments get (entry/redact-secrets), so a
   secret a tool printed is masked before it reaches a ring, a subscriber or
   a vessel buffer.
   A transcript the store decorators refused emits no entry, so its messages
   and tools never reach the flow either (fail closed); `ingest!` gates on
   that refusal for EVERY kind, on both the bb path and the loop.core path,
   since both reach the one observer.

   Every projection is a pure fn (ctx payload) -> FlowEvent; `project` folds
   one event vector into the FlowEvents it carries. The effects (the ring,
   the subscribers, the clock, the loop registry) live on a flow value built
   by `make-flow` from ports, so tests drive it with stubs; the arities
   without a flow use the process-wide one, built from config.edn
   [:services :agent :flow].
   Text is clipped to `clip-chars`, its full length beside it as :flow/chars.
   Memory is bounded twice over: each ring holds at most `ring-size` events
   AND at most `ring-bytes` bytes, the rings together at most `total-bytes`,
   and each subscriber at most `sub-queue-cap` pending events (see
   `defaults`)."
  (:require [clojure.string :as str]
            [hive-agent.config :as config]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.flow.reload :as reload]
            [hive-agent.flow.worker :as worker]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.loop.park-owner :as park-owner]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.loop.transcript.decorators :as decorators]
            [hive-agent.loop.transcript.entry :as entry]
            [hive-agent.swarm.run-facts :as run-facts]
            [hive-contracts.agent.ports :as agentic]
            [malli.core :as m]
            [taoensso.timbre :as log])
  (:import (clojure.lang PersistentQueue)
           (java.util.concurrent Executors ExecutorService ScheduledExecutorService
                                 ThreadFactory TimeUnit)))

;; =============================================================================
;; The FlowEvent value
;; =============================================================================

(def kinds
  "Every FlowEvent kind."
  [:turn-started :llm-request :llm-response :tool-requested :tool-completed
   :message-in :outcome])

(def ^:private Count [:int {:min 0}])

(defn- kind-schema
  "The map schema of a FlowEvent of KIND: the common keys, then FIELDS."
  [kind & fields]
  (into [:map
         [:flow/kind [:= kind]]
         [:flow/agent-id :string]
         [:flow/run-id :string]
         [:flow/turn :int]
         [:flow/at :int]]
        fields))

(def FlowEvent
  "One loop fact as a vessel sees it."
  [:multi {:dispatch :flow/kind}
   [:turn-started (kind-schema :turn-started)]
   [:llm-request (kind-schema :llm-request
                              [:flow/model {:optional true} :string]
                              [:flow/attempt {:optional true} :int])]
   [:llm-response (kind-schema :llm-response
                               [:flow/text :string]
                               [:flow/chars Count]
                               [:flow/tools [:vector :string]]
                               [:flow/error? :boolean]
                               [:flow/thinking {:optional true} :string])]
   [:tool-requested (kind-schema :tool-requested
                                 [:flow/tool :string]
                                 [:flow/args :string]
                                 [:flow/call-id {:optional true} :string])]
   [:tool-completed (kind-schema :tool-completed
                                 [:flow/tool :string]
                                 [:flow/text :string]
                                 [:flow/chars Count]
                                 [:flow/error? :boolean]
                                 [:flow/call-id {:optional true} :string])]
   [:message-in (kind-schema :message-in
                             [:flow/from :string]
                             [:flow/text :string]
                             [:flow/chars Count])]
   [:outcome (kind-schema :outcome
                          [:flow/status :keyword]
                          [:flow/turns {:optional true} :int]
                          [:flow/successor-id {:optional true} :string])]])

(def Ctx
  "What a projection is handed beside the payload: the agent, its run, the
   last turn seen, the instant and the clip bound."
  [:map
   [:agent-id :string]
   [:run-id [:maybe :string]]
   [:turn :int]
   [:at :int]
   [:clip [:int {:min 1}]]])

(def principal-pattern
  "The shape an origin's principal (the `:from` a message names) must have: a
   short token of word characters, '@', '.' ':' or '-'. A newline or a ']'
   cannot pass, so a principal can never forge a second header line."
  #"^[\w@.:-]{1,64}$")

(def max-text-chars
  "Longest say! text accepted; a longer one is refused :text-too-long."
  4000)

(def say-reasons
  "Every :reason a SayResult may carry."
  #{:blank-text :unknown-agent :not-running :send-failed
    :no-origin :bad-origin :text-too-long})

(def SayResult
  "What `say!` answers."
  [:map
   [:sent? :boolean]
   [:reason {:optional true} (into [:enum] say-reasons)]
   [:successor-id {:optional true} :string]])

;; =============================================================================
;; Projections: one pure fn per kind
;; =============================================================================

(defn clip
  "S as {:flow/text :flow/chars}: the secret-shaped tokens of S masked (the
   redaction tool arguments get, entry/redact-secrets), then the text cut to
   N chars (an ellipsis marks a cut), and the full length. Pure."
  [s n]
  (let [s (str (entry/redact-secrets (str s)))
        c (count s)]
    {:flow/text  (if (<= c n) s (str (subs s 0 n) "\u2026"))
     :flow/chars c}))

(defn- base
  "The common keys of a FlowEvent of KIND at TURN (else the last turn seen)."
  [ctx kind turn]
  {:flow/kind     kind
   :flow/agent-id (str (:agent-id ctx))
   :flow/run-id   (str (or (:run-id ctx) "unknown"))
   :flow/turn     (long (or turn (:turn ctx) 0))
   :flow/at       (long (:at ctx))})

(defn turn-started
  "A :loop/turn-started payload as a FlowEvent. Pure."
  [ctx {:keys [turn]}]
  (base ctx :turn-started turn))

(defn llm-request
  "An :llm/request-started payload as a FlowEvent. Pure."
  [ctx {:keys [turn model attempt]}]
  (cond-> (base ctx :llm-request turn)
    (some? model)    (assoc :flow/model (str model))
    (int? attempt)   (assoc :flow/attempt (long attempt))))

(defn- tool-summaries
  "The redacted {:id :name :arguments} of the raw TOOL-CALLS."
  [tool-calls]
  (entry/tool-call-summaries {:tool_calls (vec tool-calls)}))

(defn llm-response
  "An assistant (or error) row of :transcript/entry-recorded as a FlowEvent:
   the model's text, clipped, and the names of the tools it called. Pure."
  [ctx {:keys [turn role content tool-calls thinking error?]}]
  (cond-> (merge (base ctx :llm-response turn)
                 (clip content (:clip ctx))
                 {:flow/tools  (mapv :name (tool-summaries tool-calls))
                  :flow/error? (or (true? error?) (= "system" (some-> role name)))})
    (not (str/blank? (str thinking)))
    (assoc :flow/thinking (:flow/text (clip thinking (:clip ctx))))))

(defn tool-requested
  "One tool call SUMMARY (entry/tool-call-summaries: arguments already
   redacted and bounded) of the assistant row at TURN as a FlowEvent. Pure."
  [ctx turn {:keys [id name arguments]}]
  (cond-> (assoc (base ctx :tool-requested turn)
                 :flow/tool (str name)
                 :flow/args (str arguments))
    (some? id) (assoc :flow/call-id (str id))))

(defn tool-completed
  "A tool row of :transcript/entry-recorded as a FlowEvent: the result
   text, clipped, and whether it failed. Pure."
  [ctx {:keys [turn tool-name tool-call-id content ok?]}]
  (cond-> (merge (base ctx :tool-completed turn)
                 (clip content (:clip ctx))
                 {:flow/tool   (str (or tool-name "unknown"))
                  :flow/error? (if (boolean? ok?)
                                 (not ok?)
                                 (not (entry/tool-ok? content)))})
    (some? tool-call-id) (assoc :flow/call-id (str tool-call-id))))

(defn message-in
  "A :loop/message-queued payload as a FlowEvent: who sent it and what, as
   QUEUED. Pure."
  [ctx {:keys [from text]}]
  (merge (base ctx :message-in nil)
         {:flow/from (str (or from "coordinator"))}
         (clip text (:clip ctx))))

(defn outcome
  "A :loop/session-ended payload as a FlowEvent. A parked run carries the id
   of the successor that continues it as :flow/successor-id (M4). Pure."
  [ctx {:keys [outcome turns successor-id]}]
  (cond-> (assoc (base ctx :outcome nil)
                 :flow/status (if (keyword? outcome) outcome :unknown))
    (int? turns) (assoc :flow/turns (long turns))
    (and (string? successor-id) (not (str/blank? successor-id)))
    (assoc :flow/successor-id successor-id)))

(defn- error-row?
  "True for the :system row bb-agentic records when a call failed."
  [{:keys [content]}]
  (str/starts-with? (str content) "LLM error:"))

(defn- entry-events
  "The FlowEvents one transcript entry carries: an assistant row is a
   response plus one request per tool call, a tool row a completion, an
   error row a failed response. User and system rows carry none: a message
   into the loop is seen when it is queued (:loop/message-queued)."
  [ctx {:keys [role turn tool-calls] :as p}]
  (case (some-> role name)
    "assistant" (into [(llm-response ctx p)]
                      (map #(tool-requested ctx turn %))
                      (tool-summaries tool-calls))
    "tool"      [(tool-completed ctx p)]
    "system"    (if (error-row? p) [(llm-response ctx p)] [])
    []))

(def ^:private projections
  "Event id -> (fn [ctx payload] -> [FlowEvent])."
  {:loop/turn-started         (fn [ctx p] [(turn-started ctx p)])
   :llm/request-started       (fn [ctx p] [(llm-request ctx p)])
   :transcript/entry-recorded entry-events
   :loop/message-queued       (fn [ctx p] [(message-in ctx p)])
   :loop/session-ended        (fn [ctx p] [(outcome ctx p)])})

(def projected-events
  "The event ids the flow reads."
  (set (keys projections)))

(defn project
  "The FlowEvents the event vector [event-id payload] carries, in order;
   [] for an event the flow does not read. Pure."
  [ctx [event-id payload]]
  (if-let [f (get projections event-id)]
    (vec (f ctx payload))
    []))

;; =============================================================================
;; The ring: bounded per agent by count AND by bytes, evicted after the
;; session ends plus a linger; the rings together bounded by a total budget
;; =============================================================================

(defn event-bytes
  "An estimate of the resident size of a FlowEvent: a per-key overhead plus
   the characters of its string values. Pure, cheap, and never smaller than
   the event's own text, so a byte budget built on it is a real bound."
  [e]
  (long (reduce (fn [n [k v]]
                  (+ n (count (str k)) 4
                     (if (string? v) (count v) 8)))
                16 e)))

(defn- trim-ring
  "Q (a queue of events) with BYTES counted, cut to at most SIZE events and
   MAX-BYTES bytes, oldest first. Answers [q bytes]. Pure."
  [q bytes size max-bytes]
  (loop [q q b (long bytes)]
    (if (and (pos? (count q)) (or (> (count q) (long size)) (> b (long max-bytes))))
      (recur (pop q) (- b (event-bytes (peek q))))
      [q (max 0 b)])))

(defn- push-event
  "RING with E appended, bounded to SIZE events and MAX-BYTES bytes (oldest
   dropped), its run, turn, last instant and byte count updated. A new event
   revives an ended ring. Pure."
  [ring size max-bytes e]
  (let [eb (event-bytes e)
        q  (conj (or (:events ring) PersistentQueue/EMPTY) e)
        [q b] (trim-ring q (+ (long (or (:bytes ring) 0)) eb) size max-bytes)]
    (-> ring
        (assoc :events q :bytes b
               :run-id (:flow/run-id e)
               :turn (max (long (or (:turn ring) 0)) (:flow/turn e))
               :last-at (:flow/at e))
        (dissoc :ended-at))))

(defn- expired?
  "True when RING's session ended more than LINGER-MS before NOW."
  [now linger-ms ring]
  (boolean (when-let [t (:ended-at ring)] (> (- now t) linger-ms))))

(defn- drop-expired
  "RINGS without the ones expired at NOW under LINGER-MS. Pure."
  [rings now linger-ms]
  (into {} (remove (fn [[_ r]] (expired? now linger-ms r))) rings))

(defn- keep-most-recent
  "At most MAX-AGENTS of RINGS, the most recently active kept. Pure."
  [rings max-agents]
  (if (> (count rings) max-agents)
    (into {} (take-last max-agents (sort-by (comp :last-at val) rings)))
    rings))

(defn- ring-bytes-of
  "The bytes ring R counts (0 when it counts none)."
  [r]
  (long (or (:bytes r) 0)))

(defn- fit-total-bytes
  "RINGS with the least recently active dropped until the rest fit BUDGET
   bytes; RINGS unchanged when BUDGET is not a positive number. Pure."
  [rings budget]
  (if-not (and budget (pos? (long budget)))
    rings
    (loop [ks  (map key (sort-by (comp :last-at val) rings))
           acc rings
           tot (reduce + 0 (map (comp ring-bytes-of val) rings))]
      (if (or (empty? ks) (<= tot (long budget)))
        acc
        (recur (rest ks) (dissoc acc (first ks))
               (- tot (ring-bytes-of (get acc (first ks)))))))))

(defn sweep
  "RINGS without the expired ones, then at most MAX-AGENTS of them (the most
   recently active kept), then the least recently active dropped until the
   surviving rings fit TOTAL-BYTES. Pure."
  [rings now {:keys [linger-ms max-agents total-bytes]}]
  (-> rings
      (drop-expired now linger-ms)
      (keep-most-recent max-agents)
      (fit-total-bytes total-bytes)))

;; =============================================================================
;; The flow value: ports, state, defaults
;; =============================================================================

(def defaults
  "Bounds a flow is built with when config names none. Resident memory is
   bounded twice over: each ring holds at most `ring-size` events AND at most
   `ring-bytes` bytes, and every ring together at most `total-bytes` (at most
   `max-agents` of them). So a process holds at most
   min(max-agents * ring-bytes, total-bytes) bytes of rings \u2014 32 MiB with
   these defaults \u2014 plus at most `sub-queue-cap` events waiting per
   subscriber, whatever a swarm emits. `sweep-interval-ms` is how often the
   rings are swept; the sweep never runs on a loop thread."
  {:ring-size    200
   :ring-bytes   262144      ;; 256 KiB per ring
   :total-bytes  33554432    ;; 32 MiB for every ring
   :linger-ms    600000
   :max-agents   256
   :clip-chars   2000
   :max-failures 3
   :sub-queue-cap 256
   :sweep-interval-ms 60000
   :max-text-chars max-text-chars})

(defn make-flow
  "A flow value over PORTS:
     :clock        (fn [] epoch-ms)              default System/currentTimeMillis
     :live-loop    (fn [agent-id] loop-or-nil)   default run-guard/live
     :known?       (fn [agent-id] bool)          default: a run of it began or
                                                 finished in this process
     :run-id-of    (fn [agent-id] run-id-or-nil) default run-facts/run-for-agent
     :finished-run (fn [agent-id] record-or-nil) default finished-runs/lookup
   and the bounds of `defaults`, any of which PORTS may override."
  [ports]
  (merge defaults
         {:clock        #(System/currentTimeMillis)
          :live-loop    run-guard/live
          :known?       #(boolean (or (finished/current-run %) (finished/lookup %)))
          :run-id-of    run-facts/run-for-agent
          :finished-run finished/lookup}
         ports
         {:rings*      (atom {})
          :subs*       (atom {})
          :last-sweep* (atom nil)
          :sweeper*    (atom nil)}))

(defn- config-bounds
  "The bounds config.edn names under [:services :agent :flow], positive
   integers only. Never throws."
  []
  (let [cfg (config/config-edn-value [:services :agent :flow])]
    (into {} (filter (fn [[k v]] (and (contains? defaults k) (pos-int? v))))
          (when (map? cfg) cfg))))

(defonce ^:private default-flow
  (delay (make-flow (config-bounds))))

(def ^:private flow-keys
  "The keys a flow this load builds carries." (set (keys (make-flow {}))))

(declare adopt!)

(defn flow
  "The process-wide flow value, rebuilt once when an earlier load of this
   namespace built it without a key this load needs (hive-agent.flow.reload)."
  []
  (reload/current! #'default-flow flow-keys #(make-flow (config-bounds)) adopt!))

(defn- start-sweeper!
  "Start FLOW's periodic ring sweep once, when it names an interval. The
   sweep runs on its own daemon thread, never on a loop thread."
  [{:keys [sweep-interval-ms rings* clock] :as fl}]
  (when (and sweep-interval-ms (pos? (long sweep-interval-ms)) (nil? @(:sweeper* fl)))
    (let [sched (Executors/newSingleThreadScheduledExecutor
                 (reify ThreadFactory
                   (newThread [_ r]
                     (doto (Thread. ^Runnable r "hive-agent-flow-sweep") (.setDaemon true)))))]
      (when (compare-and-set! (:sweeper* fl) nil sched)
        (.scheduleWithFixedDelay
         sched
         (fn [] (try (swap! rings* sweep (long (clock)) fl) (catch Throwable _ nil)))
         (long sweep-interval-ms) (long sweep-interval-ms) TimeUnit/MILLISECONDS)))
    true))

;; =============================================================================
;; Ingest: one emitted event into the ring and to the subscribers
;; =============================================================================

(defn- context
  "The ctx FLOW projects an event of AGENT-ID with."
  [{:keys [rings* clock run-id-of clip-chars]} agent-id]
  (let [ring (get @rings* agent-id)]
    {:agent-id agent-id
     :run-id   (or (try (run-id-of agent-id) (catch Throwable _ nil)) (:run-id ring))
     :turn     (long (or (:turn ring) 0))
     :at       (long (clock))
     :clip     clip-chars}))

(defn- maybe-sweep!
  "Sweep FLOW's rings at most once per `sweep-interval-ms`, so eviction stays
   off the hot path (record! no longer sorts every ring per event)."
  [{:keys [rings* last-sweep* sweep-interval-ms] :as fl} now]
  (when (and sweep-interval-ms (pos? (long sweep-interval-ms)))
    (let [last @last-sweep*]
      (when (or (nil? last) (>= (- (long now) (long last)) (long sweep-interval-ms)))
        (reset! last-sweep* now)
        (swap! rings* sweep now fl)))))

(defn- record!
  "Append E to its agent's ring in FLOW, bounded per ring by count and by
   bytes, then sweep at most once per interval."
  [{:keys [rings* ring-size ring-bytes] :as fl} e]
  (swap! rings* update (:flow/agent-id e) push-event ring-size ring-bytes e)
  (maybe-sweep! fl (:flow/at e)))

(defn- mark-ended!
  "Stamp AGENT-ID's ring as ended at NOW: it lingers, then is swept."
  [{:keys [rings*]} agent-id now]
  (swap! rings* (fn [rings]
                  (if (contains? rings agent-id)
                    (assoc-in rings [agent-id :ended-at] now)
                    rings))))

(defn- failed!
  "Count one more throw of subscriber K; drop it at MAX-FAILURES, stopping
   its worker."
  [{:keys [subs* max-failures] :as fl} k t]
  (let [after (swap! subs* (fn [m]
                             (if (contains? m k)
                               (update-in m [k :failures] (fnil inc 0))
                               m)))]
    (when (>= (get-in after [k :failures] 0) max-failures)
      (let [[before _] (swap-vals! subs* dissoc k)]
        (when-let [sub (get before k)] (worker/stop! sub)))
      (log/warn t "[flow] subscriber dropped after repeated failures" {:subscriber k}))))

(defn- deliver-one!
  "Run subscriber K's F on E, on its own worker thread. A throw is counted;
   at max-failures the subscriber is dropped and its worker stopped."
  [{:keys [subs*] :as fl} k e]
  (when-let [{:keys [f]} (get @subs* k)]
    (try (f e)
         (swap! subs* (fn [m] (if (contains? m k) (assoc-in m [k :failures] 0) m)))
         (catch Throwable t (failed! fl k t)))))

(defn- deliver!
  "Hand E to every subscriber of FLOW through its bounded worker. Never
   blocks the emitting thread: a subscriber whose queue is full has the
   delivery dropped and counted."
  [{:keys [subs*] :as fl} e]
  (doseq [[k {:keys [exec]}] @subs*]
    (when exec
      (try (.execute ^ExecutorService exec (fn [] (deliver-one! fl k e)))
           (catch Throwable _ nil)))))

(defn- agent-of
  "The agent id an event vector names, as a string, else nil."
  [[_ payload]]
  (when-let [id (and (map? payload) (:agent-id payload))]
    (str id)))

(defn ingest!
  "Project the event vector EV into FLOW: each FlowEvent it carries goes to
   its agent's ring and to every subscriber; a :loop/session-ended starts the
   agent's linger. Fail closed: an agent whose transcript a store decorator
   refused emits NOTHING, for every kind, on both the bb path and the
   loop.core path, since both reach here through the one observer. Answers
   the FlowEvents. Never throws."
  [fl ev]
  (try
    (let [agent-id (agent-of ev)]
      (if (and agent-id (contains? projected-events (first ev)))
        (if (decorators/refused? agent-id)
          []
          (let [ctx (context fl agent-id)
                evs (project ctx ev)]
            (doseq [e evs] (record! fl e) (deliver! fl e))
            (when (= :loop/session-ended (first ev)) (mark-ended! fl agent-id (:at ctx)))
            evs))
        []))
    (catch Throwable t
      (log/debug t "[flow] ingest soft-failed" {:event (first ev)})
      [])))

;; =============================================================================
;; Public API
;; =============================================================================

(def ^:private observer-key ::flow)

(defn install!
  "Feed FLOW (default: the process-wide one) from every emitted hive-agent
   event (hive-agent.events.dispatch/observe!), and start its ring sweep.
   Idempotent: one observer, one sweeper."
  ([] (install! (flow)))
  ([fl]
   (dispatch/observe! observer-key #(ingest! fl %))
   (start-sweeper! fl)
   true))

(defn uninstall!
  "Stop feeding the flow, and stop its sweeper."
  ([] (uninstall! (flow)))
  ([fl]
   (dispatch/unobserve! observer-key)
   (when-let [^ScheduledExecutorService s @(:sweeper* fl)]
     (try (.shutdownNow s) (catch Throwable _ nil))
     (reset! (:sweeper* fl) nil))
   nil))

(defn subscribe!
  "Deliver every FlowEvent to F under KEY (re-subscribing replaces it, and
   stops its old worker), and make sure the flow is fed. F runs on its OWN
   bounded worker, never on the emitting loop thread. Answers KEY."
  ([key f] (install!) (subscribe! (flow) key f))
  ([fl key f]
   (when-let [old (get @(:subs* fl) key)] (worker/stop! old))
   (let [drops (atom 0)]
     (swap! (:subs* fl) assoc key
            {:f f :failures 0 :drops drops
             :exec (worker/executor key drops (:sub-queue-cap fl))}))
   key))

(defn unsubscribe!
  "Stop delivering to KEY, and stop its worker."
  ([key] (unsubscribe! (flow) key))
  ([fl key]
   (worker/stop! (get (first (swap-vals! (:subs* fl) dissoc key)) key))
   nil))

(defn- adopt!
  "Carry OLD, a flow an earlier load of this namespace built, over to FRESH:
   its subscribers move, FRESH is fed, OLD's sweeper stops, its rings drop."
  [fresh old]
  (when-let [^ScheduledExecutorService s (some-> (:sweeper* old) deref)] (.shutdownNow s))
  (doseq [[k sub] (some-> (:subs* old) deref)
          :let [f (if (map? sub) (:f sub) sub)]
          :when (ifn? f)]
    (worker/stop! sub)
    (subscribe! fresh k f))
  (install! fresh))

(defn subscribers
  "The keys subscribed to FLOW."
  ([] (subscribers (flow)))
  ([fl] (set (keys @(:subs* fl)))))

(defn subscriber-stats
  "What FLOW knows about subscriber KEY: its failure count and the deliveries
   dropped because its queue was full, else nil."
  ([key] (subscriber-stats (flow) key))
  ([fl key]
   (when-let [sub (get @(:subs* fl) key)]
     {:failures (long (or (:failures sub) 0))
      :drops    (long (or @(:drops sub) 0))})))

(defn recent
  "The last LIMIT FlowEvents of AGENT-ID, oldest first (every one held when
   LIMIT is nil); [] for an agent with no ring, or one evicted."
  ([agent-id limit] (recent (flow) agent-id limit))
  ([{:keys [rings* clock] :as fl} agent-id limit]
   (let [rings (swap! rings* sweep (long (clock)) fl)
         evs   (vec (get-in rings [(str agent-id) :events]))]
     (if (and (int? limit) (< limit (count evs)))
       (subvec evs (- (count evs) (max 0 limit)))
       evs))))

(defn- send-to!
  "Send the attributed MSG to loop L; its answer as a SayResult, keeping the
   loop's own refusal reason (L1) and any successor id it names (M4)."
  [l msg]
  (try
    (let [r (agentic/send-message! l msg)]
      (if (:sent? r)
        {:sent? true}
        (cond-> {:sent? false
                 :reason (let [rr (:reason r)]
                           (if (contains? say-reasons rr) rr :not-running))}
          (:successor-id r) (assoc :successor-id (str (:successor-id r))))))
    (catch Throwable t
      (log/warn t "[flow] say! send failed" {:agent-id (:agent-id msg)})
      {:sent? false :reason :send-failed})))

(defn- valid-origin?
  "True when ORIGIN is a well-formed origin: a map whose :origin/kind is one
   of :human, :agent, :coordinator and whose :origin/principal matches
   `principal-pattern`. Pure."
  [origin]
  (and (map? origin)
       (contains? #{:human :agent :coordinator} (:origin/kind origin))
       (let [p (:origin/principal origin)]
         (and (string? p) (boolean (re-matches principal-pattern p))))))

(defn- successor-of
  "The successor id that continues AGENT-ID's parked run, from its finished
   record, or nil. Pure."
  [fl agent-id]
  (try
    (let [fin ((:finished-run fl) agent-id)]
      (when (and (map? fin) (:awaiter-id fin))
        (park-owner/successor-name agent-id (:awaiter-id fin) 1)))
    (catch Throwable _ nil)))

(defn say!
  "Queue TEXT for AGENT-ID's running loop, attributed to ORIGIN, a structured
   {:origin/kind :human|:agent|:coordinator :origin/principal str}. A call
   that names no origin is REFUSED (:no-origin) \u2014 the default is NOT
   \"human\" \u2014 and one whose principal does not match `principal-pattern`
   or whose kind is not one of the three is refused (:bad-origin). TEXT
   longer than `max-text-chars` is refused (:text-too-long). The loop
   announces a queued message as :loop/message-queued, which reaches the flow
   as a :message-in FlowEvent. A known agent whose run ended is refused with
   the id of the successor that continues it, when it parked (M4)."
  ([msg] (say! (flow) msg))
  ([{:keys [live-loop known? rings*] :as fl} {:keys [agent-id text origin]}]
   (let [id (some-> agent-id str)]
     (cond
       (str/blank? (str text))                       {:sent? false :reason :blank-text}
       (> (count (str text)) (long max-text-chars))  {:sent? false :reason :text-too-long}
       (str/blank? id)                               {:sent? false :reason :unknown-agent}
       (nil? origin)                                 {:sent? false :reason :no-origin}
       (not (valid-origin? origin))                  {:sent? false :reason :bad-origin}
       :else
       (if-let [l (live-loop id)]
         (send-to! l {:text (str text) :origin origin :agent-id id})
         (cond-> {:sent? false
                  :reason (if (or (contains? @rings* id) (known? id)) :not-running :unknown-agent)}
           (successor-of fl id) (assoc :successor-id (successor-of fl id))))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> clip [:=> [:cat :any [:int {:min 1}]] [:map [:flow/text :string] [:flow/chars Count]]])
(m/=> turn-started [:=> [:cat Ctx :map] FlowEvent])
(m/=> llm-request [:=> [:cat Ctx :map] FlowEvent])
(m/=> llm-response [:=> [:cat Ctx :map] FlowEvent])
(m/=> tool-requested [:=> [:cat Ctx [:maybe :int] :map] FlowEvent])
(m/=> tool-completed [:=> [:cat Ctx :map] FlowEvent])
(m/=> message-in [:=> [:cat Ctx :map] FlowEvent])
(m/=> outcome [:=> [:cat Ctx :map] FlowEvent])
(m/=> project [:=> [:cat Ctx [:tuple :keyword :any]] [:vector FlowEvent]])

(def ^:private Flow
  "A flow value (`make-flow`)."
  [:map [:rings* :any] [:subs* :any] [:clock fn?] [:live-loop fn?]
   [:known? fn?] [:finished-run fn?]])

(def ^:private Rings [:map-of :string :map])

(m/=> event-bytes [:=> [:cat :map] :int])
(m/=> sweep [:=> [:cat Rings :int
                  [:map [:linger-ms :int] [:max-agents :int]
                   [:total-bytes {:optional true} [:maybe :int]]]]
             Rings])
(m/=> make-flow [:=> [:cat [:maybe :map]] Flow])
(m/=> flow [:=> [:cat] Flow])
(m/=> ingest! [:=> [:cat Flow :any] [:vector FlowEvent]])
(m/=> install! [:function [:=> [:cat] :boolean] [:=> [:cat Flow] :boolean]])
(m/=> uninstall! [:function [:=> [:cat] :nil] [:=> [:cat Flow] :nil]])
(m/=> subscribe! [:function [:=> [:cat :any fn?] :any] [:=> [:cat Flow :any fn?] :any]])
(m/=> unsubscribe! [:function [:=> [:cat :any] :nil] [:=> [:cat Flow :any] :nil]])
(m/=> subscribers [:function [:=> [:cat] [:set :any]] [:=> [:cat Flow] [:set :any]]])
(m/=> subscriber-stats [:function
                        [:=> [:cat :any] [:maybe [:map [:failures :int] [:drops :int]]]]
                        [:=> [:cat Flow :any] [:maybe [:map [:failures :int] [:drops :int]]]]])
(m/=> recent [:function
              [:=> [:cat :any [:maybe :int]] [:vector FlowEvent]]
              [:=> [:cat Flow :any [:maybe :int]] [:vector FlowEvent]]])
(m/=> say! [:function [:=> [:cat :map] SayResult] [:=> [:cat Flow :map] SayResult]])
