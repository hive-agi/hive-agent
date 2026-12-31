;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.collect
  "Collect: where shouts ENTER sixth-sense.

   `IShoutSource` is the port (ISP: attach and detach, nothing else). A
   source pushes every shout it sees into a SINK, a 1-arity fn (normally
   `(partial state/sense! sensorium)`). Two adapters ship:

     DeliveryChannelSource  registers a hive-mcp IDeliveryChannel, so every
                            shout hive-mcp fans out (hive-mcp.nats.bridge/
                            handle-shout-fanout!, or the direct fanout when the
                            backbone is down) reaches the sink.
     PendingAskSource       watches hive-mcp's pending-asks atom: a blocking
                            `hivemind ask` is NOT fanned out (it goes to the
                            channel broadcast), so this is how an ask is heard.

   hive-mcp is NOT a compile dependency of hive-agent. Both adapters reach the
   host through injected functions resolved at runtime (`host-delivery-port`,
   `host-pending-asks`), so tests hand them stubs (DIP) and a JVM without
   hive-mcp attaches nothing."
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.log :as slog]
            [taoensso.timbre :as log]))

(defprotocol IShoutSource
  (attach! [this sink] "Start pushing shouts into `sink`. Returns this.")
  (detach! [this] "Stop. Idempotent."))

(defprotocol IAttachReport
  "What a source says about its own attachment, so a caller can tell a
   source that found no host (and should be retried) from one that is
   listening. Optional (ISP): a source without it counts as attached once
   `attach!` returned."
  (source-id [this] "A stable keyword naming the source.")
  (attached? [this] "True while the source is pushing into a sink."))

(defn source-attached?
  "`attached?` for a source that reports it, else true."
  [src]
  (if (satisfies? IAttachReport src) (boolean (attached? src)) true))

(defn source-name
  "`source-id` for a source that reports it, else its record's simple name."
  [src]
  (if (satisfies? IAttachReport src)
    (source-id src)
    (keyword (.getSimpleName (class src)))))

(defn- safe-sink
  "A sink never throws back into the host's fanout."
  [sink]
  (fn [shout]
    (try (sink shout)
         (catch Throwable t
           (log/debug t "[sixth-sense] sink rejected a shout")
           nil))))

;; =============================================================================
;; Delivery channel adapter
;; =============================================================================

(def channel-id :sixth-sense)

(defrecord SenseChannel [sink id accept?])

(defn- shout-event?
  "Fanout also carries tool notifications; those are not hivemind shouts."
  [event]
  (and (map? event)
       (some? (or (:agent-id event) (:agent_id event)))
       (nil? (:tool-name event))))

(defn agent-of
  "The speaking agent's id of a fanned-out event, as a string, or nil."
  [event]
  (when (map? event)
    (let [a (or (:agent-id event) (:agent_id event))]
      (cond (string? a) (when-not (str/blank? a) a)
            (keyword? a) (name a)
            (some? a) (str a)
            :else nil))))

(defn agent-event?
  "Any fanned-out event an agent is the source of: shouts AND tool
   notifications."
  [event]
  (some? (agent-of event)))

(defn channel-impl
  "The IDeliveryChannel method map for SenseChannel, as data, so it can be
   `extend`ed onto whatever protocol value the host supplies. A channel
   answers its own :id (default `channel-id`) and passes to its sink the
   events its :accept? admits (default `shout-event?`)."
  []
  {:channel-id (fn [this] (or (:id this) channel-id))
   :available? (fn [_] true)
   :deliver!   (fn [this event]
                 (when ((or (:accept? this) shout-event?) event) ((:sink this) event))
                 nil)})

(defn host-delivery-port
  "hive-mcp's delivery-channel registry as a port map
   {:protocol p :register! f :unregister! f}, or nil off-host."
  []
  (try
    (let [p   (requiring-resolve 'hive-mcp.protocols.delivery-channel/IDeliveryChannel)
          reg (requiring-resolve 'hive-mcp.protocols.delivery-channel/register-channel!)
          unr (requiring-resolve 'hive-mcp.protocols.delivery-channel/unregister-channel!)]
      (when (and p reg unr)
        ;; the VAR, not its value: `extend` rewrites the var root, so a
        ;; dereferenced snapshot would never show SenseChannel's impl
        {:protocol p :register! reg :unregister! unr}))
    (catch Throwable _ nil)))

(defn ->channel
  "A SenseChannel satisfying `protocol` (extended on first use), pushing into
   `sink` the events `accept?` admits, registered under `id`. `protocol` may
   be the protocol value or the var holding it; the var is read at call time
   so an earlier extend is always seen."
  ([protocol sink] (->channel protocol sink channel-id shout-event?))
  ([protocol sink id accept?]
   (when-let [protocol (if (var? protocol) @protocol protocol)]
     (when-not (satisfies? protocol (->SenseChannel nil nil nil))
       (extend SenseChannel protocol (channel-impl))))
   (->SenseChannel (safe-sink sink) id accept?)))

(defrecord DeliveryChannelSource [port-fn attached* id accept?]
  IShoutSource
  (attach! [this sink]
    (if-let [{:keys [protocol register!]} (port-fn)]
      (try
        (register! (->channel protocol sink id accept?))
        (reset! attached* id)
        (log/info "[sixth-sense] delivery channel registered" id)
        (catch Throwable t
          (log/debug t "[sixth-sense] delivery channel registration failed; not attached" id)))
      (log/debug "[sixth-sense] no host delivery registry; channel not attached" id))
    this)
  (detach! [this]
    (when-let [attached @attached*]
      (when-let [{:keys [unregister!]} (port-fn)]
        (unregister! attached))
      (reset! attached* nil))
    this)
  IAttachReport
  (source-id [_] :delivery-channel)
  (attached? [_] (some? @attached*)))

(defn delivery-channel-source
  "A source registering one delivery channel. Default: `channel-id`,
   admitting hivemind shouts only."
  ([] (delivery-channel-source host-delivery-port))
  ([port-fn] (delivery-channel-source port-fn channel-id shout-event?))
  ([port-fn id accept?] (->DeliveryChannelSource port-fn (atom nil) id accept?)))

;; =============================================================================
;; Lifecycle exits — the host's own "this ling ended" lines
;; =============================================================================

(def lifecycle-kinds
  "How a lifecycle line is recognised: one entry per line the host emits
   when a ling's run ends, matched on the shout's text. A new line is one
   more entry."
  [{:kind :loop-exit       :pattern #"^bb-ling exit\b"}
   {:kind :spawn-completed :pattern #"^Completed turns=\d+"}])

(def ^:private foldable-variants
  "Exit variants that report a ling finishing its own task. Any other
   variant (error, aborted, max-turns, repeat-break, constraint-hit) is news
   of its own and is never folded."
  #{"completed"})

(defn- field [re s] (second (re-find re s)))

(defn- ->nat [v]
  (cond (nat-int? v) (long v)
        (string? v) (parse-long v)
        :else nil))

(defn lifecycle-exit
  "The successful lifecycle exit `shout` reports, as {:kind :agent :turns
   :tool-calls :variant :run} (absent facts omitted), or nil when the shout
   is not a :completed shout, matches none of `kinds` (default
   `lifecycle-kinds`), or names a variant or :data :termination that is not
   a plain completion (hive-agent.loop.exit-signal). The run is the exit
   contract's :data :run-id, else the one the text names.
   Only what this returns is ever a fold candidate. Pure."
  ([shout] (lifecycle-exit lifecycle-kinds shout))
  ([kinds shout]
   (let [text (:message shout)
         data (:data shout)
         et   (or (:event-type shout) (:event_type shout))]
     (when (and (string? text) (contains? #{:completed "completed"} et))
       (when-let [{:keys [kind]} (some #(when (re-find (:pattern %) text) %) kinds)]
         (let [variant    (field #"variant=(\S+)" text)
               term       (some-> (:termination data) name)
               turns      (or (->nat (:turns data)) (->nat (field #"turns=(\d+)" text)))
               tool-calls (or (->nat (:tool-calls data)) (->nat (field #"tool-calls=(\d+)" text)))
               run        (or (:run-id data) (:run_id data) (:run-id shout)
                              (field #"run=(\S+)" text))]
           (when (and (or (nil? variant) (contains? foldable-variants variant))
                      (or (nil? term) (contains? foldable-variants term)))
             (cond-> {:kind kind :agent (agent-of shout)}
               turns      (assoc :turns turns)
               tool-calls (assoc :tool-calls tool-calls)
               variant    (assoc :variant variant)
               run        (assoc :run (str run))))))))))

(defn exit-detail
  "`detail` (a sense's :sense/detail, or nil) with lifecycle `exit` folded
   in, in the detail vocabulary (hive-agent.sixth-sense.detail): the exit's
   :turns, :tool-calls and :run-id win, :termination is :completed (only a
   plain completion is ever folded), and the exit's kind joins :exits, the
   lifecycle lines this sense has absorbed. Pure."
  [detail exit]
  (-> (merge detail
             (cond-> {:termination :completed}
               (:turns exit)      (assoc :turns (:turns exit))
               (:tool-calls exit) (assoc :tool-calls (:tool-calls exit))
               (:run exit)        (assoc :run-id (:run exit))))
      (update :exits (fnil conj #{}) (:kind exit))))

(defn- latest-of
  [log agent]
  (last (filter #(= agent (:sense/agent (second %))) (:entries log))))

(defn fold-target
  "The sequence number of the sense in `log` that `exit` folds into, or nil.
   It is the agent's LATEST sense, when that is a completion which has not
   absorbed an exit of this kind yet and whose run (detail :run-id), when
   both sides know one, is the exit's. Anything else (no prior sense, a
   later blocked or error sense, a second run) leaves the exit to stand as
   its own sense. Pure."
  [log exit]
  (when-let [[n sense] (latest-of log (:agent exit))]
    (let [d   (:sense/detail sense)
          run (some-> (:run-id d) str)]
      (when (and (= :sense/completed (:sense/class sense))
                 (not (contains? (:exits d) (:kind exit)))
                 (or (nil? (:run exit)) (nil? run) (= (:run exit) run)))
        n))))

(defn absorb-exit
  "`log` after hearing lifecycle `exit`, perceived as `sense`: folded into
   its target (`fold-target`) as detail, or appended as ONE sense carrying
   the same detail. The append goes through `slog/append`, so a second emit
   of a run already logged collapses there (`slog/duplicate?`). Pure."
  [log sense exit]
  (if-let [n (fold-target log exit)]
    (slog/update-sense log n #(update % :sense/detail exit-detail exit))
    (slog/append log (update sense :sense/detail exit-detail exit))))

(defn real-project
  "`p` when it names a project: a non-blank string other than \"global\"."
  [p]
  (when (and (string? p) (not (str/blank? p)) (not= "global" p)) p))

(defn exit-project
  "The project a lifecycle sense for `agent` belongs to. The host stamps
   these lines \"global\"; the agent's own earlier senses in `log` know
   better, then `resolve` (agent -> project or nil, the registry). Falls
   back to `shout-project`. Pure given `resolve`."
  [log agent shout-project resolve]
  (or (real-project shout-project)
      (some->> (:entries log) rseq
               (some (fn [[_ s]] (when (= agent (:sense/agent s)) (real-project (:sense/project s))))))
      (real-project (try (resolve agent) (catch Throwable _ nil)))
      shout-project))

(defn host-agent-project
  "The project the host swarm registry records for `agent`, or nil (off-host,
   unknown agent, unreadable registry)."
  [agent]
  (try
    (when-let [get-slave (requiring-resolve 'hive-mcp.swarm.datascript/get-slave)]
      (let [p (:slave/project-id (get-slave agent))]
        (cond (keyword? p) (name p)
              (and (string? p) (not (str/blank? p))) p
              :else nil)))
    (catch Throwable _ nil)))

;; =============================================================================
;; Pending-ask adapter
;; =============================================================================

(defn host-pending-asks
  "hive-mcp's pending-asks atom, or nil off-host."
  []
  (try
    (when-let [v (requiring-resolve 'hive-mcp.hivemind.state/pending-asks)]
      (let [a @v] (when (instance? clojure.lang.IRef a) a)))
    (catch Throwable _ nil)))

(defn ask->shout
  "A pending ask as the shout map perception expects. Pure. The asker's
   :parent-id and :project-id ride along when the host stored them, so a
   receptor tuned to a parent still hears the ask. An ask that names its
   :expires-at carries it, and its text says how long it stays answerable:
   a reply after that is told the ask expired. A plea carries its :plea-id,
   which says that the asker is not waiting for the answer."
  [ask-id {:keys [agent-id question options parent-id project-id expires-at request]} now]
  (cond-> {:agent-id   agent-id
           :event-type :ask
           :ask-id     ask-id
           :message    (str question
                            (when (seq options)
                              (str " [options: " (str/join " | " options) "]"))
                            (when (number? expires-at)
                              (str " [expires in " (max 0 (quot (- expires-at now) 1000)) "s]")))
           :timestamp  now}
    (some? parent-id)    (assoc :parent-id parent-id)
    (some? project-id)   (assoc :project-id project-id)
    (:plea-id request)   (assoc :plea-id (:plea-id request))
    (number? expires-at) (assoc :expires-at expires-at)))

(defn new-asks
  "Asks present in `new` and not in `old`. Pure."
  [old new]
  (keep (fn [[k v]] (when-not (contains? old k) [k v])) new))

(defrecord PendingAskSource [ref-fn clock watched*]
  IShoutSource
  (attach! [this sink]
    (when-let [r (ref-fn)]
      (let [sink (safe-sink sink)]
        (add-watch r ::sixth-sense
                   (fn [_ _ old new]
                     (doseq [[id ask] (new-asks old new)]
                       (sink (ask->shout id ask (clock))))))
        (reset! watched* r)))
    this)
  (detach! [this]
    (when-let [r @watched*]
      (remove-watch r ::sixth-sense)
      (reset! watched* nil))
    this)
  IAttachReport
  (source-id [_] :pending-asks)
  (attached? [_] (some? @watched*)))

(defn pending-ask-source
  ([] (pending-ask-source host-pending-asks #(System/currentTimeMillis)))
  ([ref-fn clock] (->PendingAskSource ref-fn clock (atom nil))))

(defn default-sources
  "The sources a hosted hive-agent attaches. A new source is one entry here."
  []
  [(delivery-channel-source) (pending-ask-source)])
