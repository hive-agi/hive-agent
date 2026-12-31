;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.mcp-tool
  "Boundary: the `ss` subdomain of the `swarm` supertool, contributed by the
   hive-agent addon through hive-addon.registry.commands (`swarm ss drain`).
   Dispatch, advertised params, description and the `help` answer are all
   projections of `verbs`."
  (:require [clojure.data.json :as json]
            [clojure.string]
            [clojure.walk]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.core :as core]
            [taoensso.timbre :as log]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.store :as sstore]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.git-progress :as git-progress]
            [hive-agent.sixth-sense.watch :as watch]
            [hive-agent.sixth-sense.lineage :as lineage]
            [hive-agent.sixth-sense.pack :as pack]
            [hive-agent.sixth-sense.wait-params :as wait-params]
            [hive-agent.sixth-sense.heavy-slot :as heavy-slot]
            [hive-agent.sixth-sense.scope-probe :as scope-probe]
            [malli.core :as m]
            [hive-agent.sixth-sense.leases :as leases]
            [hive-agent.tools.caller :as caller]
            [hive-agent.swarm.wip-queue :as wip-queue]))

(defn- text
  "`v` as a JSON answer. Letters stay as they are: an escape makes six characters
   of one, so an answer in Russian would be three times as long."
  [v]
  {:type "text" :text (json/write-str v :escape-unicode false)})
(defn- error [v] (assoc (text v) :isError true))

(defn- receptor->wire [r]
  (cond-> {"parent"   (:receptor/parent r)
           "projects" (some-> (:receptor/projects r) sort vec)
           "classes"  (some->> (:receptor/classes r) (map core/class->wire) sort vec)}
    (seq (:receptor/agents r)) (assoc "agents" (vec (sort (:receptor/agents r))))))

(defn list-arg
  "A list-valued receptor arg (projects, classes) as a vector of strings,
   decoded once at this boundary. A client whose cached tool schema predates
   the addon fold sends a JSON array as TEXT (\"[\\\"hive-agent\\\"]\"); read
   literally, that names no project and the filter silently answers nothing.
   Accepts a collection, a JSON array text, or comma-separated text; nil and
   blank stay nil. Pure."
  [v]
  (cond
    (nil? v)        nil
    (sequential? v) (some->> (seq (keep #(some-> % str clojure.string/trim not-empty) v)) vec)
    (coll? v)       (list-arg (vec v))
    :else
    (let [s (clojure.string/trim (str v))]
      (cond
        (clojure.string/blank? s) nil
        (clojure.string/starts-with? s "[")
        (let [x (try (json/read-str s) (catch Exception _ ::bad))]
          (if (sequential? x) (list-arg x) [s]))
        :else (list-arg (clojure.string/split s #","))))))

(defn- arg-receptor
  "Receptor args as passed over MCP, list args decoded by `list-arg`; nil
   when none given."
  [{:keys [parent projects classes agents]}]
  (let [projects (list-arg projects)
        classes  (list-arg classes)
        agents   (list-arg agents)]
    (when (or parent projects classes agents)
      (cond-> {:parent parent :projects projects :classes classes}
        agents (assoc :agents agents)))))

(def all-parents
  "The `parent` that names every swarm on the host."
  "*")

(defn caller-id
  "The calling MCP session's id (`_caller_id`, injected by the transport),
   or nil when the transport named none. Pure."
  [{:keys [_caller_id]}]
  (when (string? _caller_id)
    (not-empty (clojure.string/trim _caller_id))))

(defn scoped-receptor
  "The receptor a reading verb applies; nil only when nothing scopes the
   call, which reads through the process-wide receptor. Pure.
   `tuned` is what THIS reader tuned (a named caller's own tuning, the
   process-wide receptor for a caller without an id). A tuning is a set of
   DEFAULTS: each of parent, projects, classes and agents comes from the
   call when the call names it, else from the tuning, so adding a filter to
   a call only ever narrows what the same call without it would hear.
   A call that names no parent used to hear EVERY swarm on the host (one
   first drain measured 236K chars of other coordinators' lings). The
   parent, taken that way:
     - `all-parents` (\"*\") hears every parent;
     - a named one is taken as given;
     - none, but `agents` named: no parent constraint, the agents and
       their lineage are the scope (`receptor-for` closes them);
     - none at all: a known caller hears its OWN lings (parent = `caller`);
       no caller id known, no parent constraint, as before."
  [tuned caller params]
  (let [named  (arg-receptor params)
        blank? (fn [v] (or (nil? v) (and (string? v) (clojure.string/blank? v))
                           (and (coll? v) (empty? v))))
        all?   (fn [p] (= all-parents (some-> p str clojure.string/trim)))
        tuned  (when (seq tuned)
                 {:parent   (:receptor/parent tuned)
                  :projects (some-> (:receptor/projects tuned) seq vec)
                  :classes  (some-> (:receptor/classes tuned) seq vec)
                  :agents   (some-> (:receptor/agents tuned) seq sort vec)})
        pick   (fn [k] (let [v (get named k)] (if (blank? v) (get tuned k) v)))
        p      (pick :parent)
        agents (pick :agents)
        parent (cond (all? p)                      nil
                     (and (blank? p) (seq agents)) nil
                     (blank? p)                    caller
                     :else                         (clojure.string/trim (str p)))]
    (when (or named tuned caller)
      (cond-> {:parent parent :projects (pick :projects) :classes (pick :classes)}
        (seq agents) (assoc :agents agents)))))

(defn- receptor-for
  "`scoped-receptor` of `params` against what the calling reader tuned (a
   port without :receptor counts as untuned), its `agents` closed under the
   port's parent chain (:parents, 0-arity -> {child parent}; a port without
   one still hears the named agents and their direct children)."
  [port params]
  (let [caller (caller-id params)
        r      (scoped-receptor (when-let [r (:receptor port)] (r caller)) caller params)]
    (if-let [agents (seq (:agents r))]
      (assoc r :agents (vec (sort (lineage/closure agents (when-let [p (:parents port)] (p))))))
      r)))

(defn- with-pulse
  "`m` with \"pulse\", the port's pulse rows through `receptor`, when the
   port has a pulse and any ling is alive under that receptor."
  [port receptor m]
  (let [rows (when-let [p (:pulse port)] (p {:receptor receptor}))]
    (cond-> m (seq rows) (assoc "pulse" (vec rows)))))

(defn handle-tune
  "Set the calling reader's receptor: a named caller tunes ITSELF only (one
   coordinator's tune used to filter every other session's drain); a caller
   without an id sets the process-wide receptor. A port without :tune!
   tunes the process sensorium (api/tune!)."
  ([params] (handle-tune nil params))
  ([port params]
   (let [receptor (arg-receptor params)
         tuned    (if-let [t (:tune! port)]
                    (t (caller-id params) receptor)
                    (api/tune! receptor))]
     (text {"receptor" (receptor->wire tuned)}))))

(defn- ->long
  "MCP JSON may carry an integer as a string."
  [v]
  (cond (number? v) (long v)
        (and (string? v) (re-matches #"-?\d+" (clojure.string/trim v))) (Long/parseLong (clojure.string/trim v))
        :else nil))

(defn consumer-id
  "Whose cursor a drain advances: explicit `consumer`, else the transport's
   `_caller_id` (the MCP session, injected by bb-mcp), else \"coordinator\".
   Never `agent_id`: on swarm verbs that names a target, not the caller."
  [{:keys [consumer _caller_id]}]
  (or (some->> [consumer _caller_id]
               (keep #(when (string? %) (clojure.string/trim %)))
               (remove clojure.string/blank?)
               first)
      "coordinator"))

(defn hidden->wire
  "What a drain consumed without handing over, as JSON, or nil when it hid
   nothing: {count, orphans, after}. `orphans` name no parent, so no
   parent-scoped reader hears them; `after` is the cursor the read started
   from, the value to replay the span with (`cursor`=after, a wider
   receptor). Pure."
  [{:keys [hidden orphans from]}]
  (when (and (number? hidden) (pos? hidden))
    {"count" hidden "orphans" (or orphans 0) "after" (or from 0)}))

(defn from-oldest?
  "True when the caller asked for the retained backlog: `from` is \"oldest\"
   (or a truthy boolean). A consumer with NO stored cursor otherwise starts
   at the log's head, so a new reader hears only what is said from now on.
   Pure."
  [v]
  (cond
    (true? v) true
    (string? v) (= "oldest" (clojure.string/lower-case (clojure.string/trim v)))
    :else false))

(m/=> from-oldest? [:=> [:cat :any] :boolean])

(defn handle-drain
  "Senses `consumer-id` of `params` has not drained yet; advances its cursor
   in the port's store. Beside them, \"pulse\": the lings alive under the
   same receptor, so an empty batch still says who is working; and
   \"hidden\" when the receptor consumed senses it did not hand over, so
   scoping never loses one silently.

   A consumer with no stored cursor starts at the head; `from=\"oldest\"` asks
   for the retained backlog instead, as an explicit cursor of 0 (which never
   rewinds a consumer that already drained)."
  [{:keys [drain!] :as port} {:keys [cursor limit from] :as params}]
  (let [receptor (receptor-for port params)
        cursor   (if (from-oldest? from) 0 cursor)
        {:keys [senses cursor epoch] :as batch} (drain! {:consumer (consumer-id params)
                                                         :cursor (->long cursor)
                                                         :limit (->long limit)
                                                         :receptor receptor})
        hidden   (hidden->wire batch)]
    (text (with-pulse port receptor
            (cond-> {"senses" (mapv core/sense->wire senses) "cursor" cursor}
              epoch  (assoc "epoch" epoch)
              hidden (assoc "hidden" hidden))))))

(defn wait-outcome
  "Pure wire outcome for a drained batch: the first nonempty match wins."
  [{:keys [senses cursor epoch]}]
  (when (seq senses)
    (cond-> {"senses" (mapv core/sense->wire senses) "cursor" cursor}
      epoch (assoc "epoch" epoch))))

(defn- add-hidden
  "`acc` with what `batch` hid added: counts summed, the FIRST read's :from
   kept, so the span to replay starts where the wait started. Pure."
  [acc {:keys [hidden orphans from]}]
  (if (and (number? hidden) (pos? hidden))
    {:hidden  (+ (:hidden acc 0) hidden)
     :orphans (+ (:orphans acc 0) (or orphans 0))
     :from    (if (contains? acc :from) (:from acc) (or from 0))}
    acc))

(defn mail->sense
  "Pure: one inbox message (the host mailbox's wire map) as a sense of class
   `inbox`, carrying the full message. Mail addressed to the caller is never
   filtered by the receptor: classes and parent tuning do not apply to it."
  [caller m]
  {"id"     (str "inbox-" (get m "inbox") "-" (get m "seq"))
   "class"  "inbox"
   "agent"  (get m "from")
   "parent" caller
   "text"   (let [b (get m "body")] (if (string? b) b (json/write-str b)))
   "at"     (get m "time")
   "detail" {"inbox" m "reply" (get m "reply")}})

(defn- take-mail
  "Mail for `caller` through the port's :mail port, as inbox senses; [] when
   the port has none or no caller is known."
  [port caller]
  (if-let [take! (and caller (get-in port [:mail :take!]))]
    (mapv #(mail->sense caller %) (or (try (take! caller) (catch Throwable _ nil)) []))
    []))

(defn poll-wait
  "Bounded consume-once long poll. Clock and sleep are injected boundary ports;
   the sense port owns receptor matching and each consumer's cursor. An empty
   drain consumes hidden senses, but cannot turn a later match into a replay.
   A timeout answers {timeout true} with the port's \"pulse\" under the same
   receptor, so waiting out the bound still says who is working. Whatever
   the polls consumed without handing over is summed into \"hidden\", on a
   match and on a timeout alike: a wait hides no more silently than a drain.

   Inbox mail: when the port has a :mail port ({:take! (fn [caller] -> [msg])
   :park! (fn [caller ms] -> bool)}, the host's session mailbox) and the
   wait knows its `caller`, mail addressed to the caller is taken first and
   answered as senses of class `inbox`, whatever the receptor names. The
   sleep between polls PARKS on the mailbox, so a send wakes the wait at
   once instead of at the next poll."
  ([port opts timeout-ms] (poll-wait port opts timeout-ms nil))
  ([{:keys [drain! now-ms sleep-ms] :as port} opts timeout-ms caller]
   (let [deadline (+ (now-ms) timeout-ms)
         park!    (when caller (get-in port [:mail :park!]))]
     ;; an explicit `:cursor` (from=oldest) asks for the backlog, so it is
     ;; spent on the FIRST poll: later polls resume from the stored cursor,
     ;; never re-reading what this wait already handed over.
     (loop [hid {}, opts opts]
       (let [mail   (take-mail port caller)
             batch  (drain! opts)
             hid    (add-hidden hid batch)
             hidden (hidden->wire hid)
             outcome (wait-outcome batch)]
         (cond
           (seq mail)
           (cond-> (or outcome {"senses" [] "cursor" (:cursor batch)})
             true   (update "senses" #(into (vec mail) %))
             (:epoch batch) (assoc "epoch" (:epoch batch))
             hidden (assoc "hidden" hidden))

           outcome
           (cond-> outcome hidden (assoc "hidden" hidden))

           :else
           (let [remaining (- deadline (now-ms))]
             (if (pos? remaining)
               (do (if park!
                     (park! caller (min 1000 remaining))
                     (sleep-ms (min 1000 remaining)))
                   (recur hid (dissoc opts :cursor)))
               (with-pulse port (:receptor opts)
                 (cond-> {"timeout" true} hidden (assoc "hidden" hidden)))))))))))

(def wait-default-limit
  "Senses one `ss wait` hands over when the caller names no `limit`. The rest
   stay on the consumer's cursor for the next call (an earlier bug report: 5 senses came to 295,616 characters)."
  20)

(def wait-text-chars
  "Longest sense text a wait hands over; `ss recent` or the sense id reads the rest."
  2000)

(def wait-detail-chars
  "Longest serialized \"detail\" a wait hands over per sense; a longer one is
   replaced by {truncated true chars n}."
  4000)

(defn bound-wire
  "OUTCOME (a wait's wire map) with every sense bounded: its \"text\" cut to
   `wait-text-chars` and a \"detail\" over `wait-detail-chars` replaced by a
   marker, so one wait never overflows the client's result cap. A cut sense
   carries \"truncated\" true. Pure."
  [outcome]
  (if-not (seq (get outcome "senses"))
    outcome
    (update outcome "senses"
            (fn [ss]
              (mapv (fn [s]
                      (let [t (get s "text")
                            d (get s "detail")
                            dn (when d (count (json/write-str d)))
                            cut-t? (and (string? t) (> (count t) wait-text-chars))
                            cut-d? (and dn (> dn wait-detail-chars))]
                        (cond-> s
                          cut-t? (-> (assoc "text" (subs t 0 wait-text-chars)) (assoc "truncated" true))
                          cut-d? (-> (assoc "detail" {"truncated" true "chars" dn}) (assoc "truncated" true)))))
                    ss)))))

(defn handle-wait
  "Wait for the first admitted senses or return {timeout true}. No cursor
   override: a consumer may only receive each sense once. The consumer is
   `wait-params/wait-consumer`, the same cursor the caller's `ss drain`
   advances. An injected
   sense port may supply clock and sleep for bounded conformance tests. The
   receptor is the one `ss drain` would apply (`scoped-receptor`)."
  ([port params] (handle-wait port (merge {:now-ms #(System/currentTimeMillis)
                                          :sleep-ms #(Thread/sleep (long %))}
                                         (select-keys port [:now-ms :sleep-ms])) params))
  ([port clock params]
   (let [consumer (wait-params/wait-consumer params (consumer-id params))
         seconds  (wait-params/wait-seconds params)]
     (cond
       (nil? consumer)
       (error {"error" "consumer must be a nonblank string when given; omit it to wait on your drain cursor"})

       (or (Double/isNaN seconds) (Double/isInfinite seconds)
           (neg? seconds) (> seconds wait-params/max-seconds))
       (error {"error" "timeout_s must be between 0 and 100 seconds (timeout_ms 0..100000); call ss wait again to wait longer"})

       :else
       (text (bound-wire
              (poll-wait (merge port clock)
                         (cond-> {:consumer consumer
                                  :limit (or (->long (:limit params)) wait-default-limit)
                                  :receptor (receptor-for port params)}
                           (from-oldest? (:from params)) (assoc :cursor 0))
                         (long (* 1000 seconds))
                         (caller-id params))))))))

(defn handle-monitor
  "A ready shell command (Claude Code Monitor, tmux, a vessel) that prints one
   line per new sense under the receptor `ss drain` would apply. Reads only,
   consumes nothing. The snapshot path is the one the port's status reports
   (a port without :status: the process sensorium's), else the configured
   default.
   A coordinator asking for its monitor again is its RESEED after a compact
: when the port has :unsilence! (the
   process port does), the caller's silenced wakers (api/silence-wakers!)
   come back first, so the new tail is not held by the old mute."
  [{:keys [status unsilence!] :as port} params]
  (let [path     (or (get-in ((or status api/status)) [:snapshot :path]) (sstore/default-path))
        substr   (some-> (:text params) str clojure.string/trim not-empty)
        receptor (cond-> (receptor-for port params) substr (assoc :text substr))
        caller   (caller-id params)]
    (when (and unsilence! caller)
      (try (unsilence! [caller]) (catch Throwable _ nil)))
    (text (watch/monitor-answer {:root (watch/project-root) :path path :receptor receptor}))))

(defn handle-recent
  "Newest senses; consumes nothing."
  [{:keys [recent] :as port} {:keys [limit] :as params}]
  (text {"senses" (mapv core/sense->wire
                        (recent {:limit (->long limit) :receptor (receptor-for port params)}))}))

(defn handle-pulse
  "Who is alive and working under the receptor `ss drain` would apply: one
   row per ling heard from and not ended. Reads only. A port without a
   pulse answers none. While the limit on working lings is on, \"admission\"
   says how full the host is and how many spawns wait
   (hive-agent.swarm.wip-queue/pulse-entry, or the port's :admission)."
  [port params]
  (let [receptor  (receptor-for port params)
        admission ((or (:admission port) wip-queue/pulse-entry))]
    (text (cond-> {"pulse" (vec (when-let [p (:pulse port)] (p {:receptor receptor})))}
            admission (assoc "admission" admission)))))

(defn status->wire
  "`api/status` as JSON. Pure."
  [{:keys [sources head epoch consumers classes aliases snapshot]}]
  (cond-> {"sources"   (mapv (fn [{:keys [id attached]}] {"id" (name id) "attached" (boolean attached)}) sources)
           "head"      head
           "consumers" (into (sorted-map) consumers)
           "classes"   (mapv core/class->wire classes)
           "aliases"   aliases
           "snapshot"  {"path" (:path snapshot) "attached" (boolean (:attached snapshot))}}
    epoch (assoc "epoch" epoch)))

(defn handle-status
  "What sixth-sense listens with and how far each consumer read; read-only.
   A port without :status reports the process sensorium (api/status)."
  [{:keys [status]}]
  (text (status->wire ((or status api/status)))))

(defn truthy-param?
  "A wire boolean: true, or the text \"true\"/\"yes\"/\"1\" (any case). Pure."
  [v]
  (or (true? v)
      (and (string? v) (contains? #{"true" "yes" "1"} (clojure.string/lower-case (clojure.string/trim v))))))

(defn- supervisor-id
  "Who answers, reads or extends for its lings: the ling whose tool call is
   running (hive-agent.tools.caller/*ling-id*, stamped by its tool bridge),
   else the transport's caller id. The ling id comes first so that a
   `_caller_id` a model writes into its own arguments never makes it a
   supervisor."
  [params]
  (or (some-> caller/*ling-id* str not-empty)
      (caller-id params)))

(defn reply-opts
  "The api/reply! opts a wire `ss reply` call carries. Pure."
  [{:keys [to message] :as p}]
  (cond-> {:to to :message message}
    (truthy-param? (or (get p :deliver_to_successor) (get p "deliver_to_successor")
                       (get p :deliver-to-successor)))
    (assoc :deliver-to-successor? true)))

(defn handle-reply [p]
  (let [r (api/reply! (assoc (reply-opts p) :by (supervisor-id p)))]
    ((if (:ok r) text error) (cond-> (dissoc r :result)
                               (:original r) (update :original dissoc :result)))))

(defn heavy-cmd
  "The `cmd` of an `ss heavy` call as an argv vector: a list of strings is
   taken as given, a string runs through `bash -c`; nil when absent. Pure."
  [v]
  (cond (and (sequential? v) (seq v)) (mapv str v)
        (and (string? v) (not (clojure.string/blank? v)))
        (if (clojure.string/starts-with? (clojure.string/trim v) "[")
          (let [x (try (json/read-str v) (catch Exception _ nil))]
            (if (and (sequential? x) (seq x)) (mapv str x) ["bash" "-c" v]))
          ["bash" "-c" v])
        :else nil))

(defn heavy->wire
  "A fence answer as JSON-ready data: keywords named. Pure."
  [m]
  (clojure.walk/postwalk #(if (keyword? %) (name %) %) m))

(defn handle-heavy
  "`ss heavy`: with no `cmd` the fence's status; with `cmd`, run it in a
   heavy-run slot (waiting for the MemAvailable gate and a free slot; the
   caller is queued-on-slot meanwhile, never blocked) and answer its exit
   and output tail. The caller is who the bridge or the transport says it is
   (`supervisor-id`), never an argument: its wait stops its clock. The port may carry :heavy-run (cmd opts -> result),
   :heavy-status (opts -> status) and :heavy-no-expand? (0-arg: does the
   local systemd-run know --expand-environment=no?); defaults are
   hive-agent.sixth-sense.heavy-slot and the process-cached, bus-free
   version check of hive-agent.sixth-sense.scope-probe
   (`expand-option-known?`), never the bus-liveness probe. When the option
   is known the run passes it, so `cmd` reaches bash byte for byte; when it
   is not, the run is as before and an answer of a launched run (one with
   :exit) carries :note `heavy-slot/expand-note`."
  [port {:keys [cmd mem cwd run_timeout_s queue_timeout_s] :as params}]
  (let [argv (heavy-cmd cmd)
        cfg  (heavy-slot/configured)
        secs (fn [v] (when-let [n (->long v)] (when (pos? n) (* 1000 n))))]
    (if-not argv
      (text (heavy->wire ((or (:heavy-status port) heavy-slot/status) {:slots (:slots cfg) :min-gb (:min-gb cfg)})))
      (let [no-expand? (boolean ((or (:heavy-no-expand? port)
                                     #(scope-probe/expand-option-known? scope-probe/default-expand-option))))
            r ((or (:heavy-run port) heavy-slot/run!)
               argv
               {:slots (:slots cfg) :min-gb (:min-gb cfg)
                :mem (or (not-empty (some-> mem str clojure.string/trim)) (:mem cfg))
                :cwd (not-empty (some-> cwd str))
                :timeout-ms (secs run_timeout_s)
                :queue-timeout-ms (secs queue_timeout_s)
                :agent (supervisor-id params)
                :no-expand? no-expand?})
            r (if-let [note (when (contains? r :exit) (heavy-slot/heavy-note no-expand?))] (assoc r :note note) r)]
        ((if (:ok r) text error) (heavy->wire r))))))

(m/=> handle-heavy [:=> [:cat :map :map] :map])

(defn handle-grant
  "Extend a ling's live lease before it asks, as one of its ancestors
   (hive-agent.sixth-sense.leases/grant!). An MCP error when any part of the
   grant did not land."
  [port params]
  (let [r (leases/grant! (or (:leases port) (leases/default-port))
                         (assoc (select-keys params [:to :turns :minutes :message])
                                :caller (supervisor-id params)))]
    ((if (:ok r) text error) r)))

(defn handle-leases
  "The live turn leases the caller may read (hive-agent.sixth-sense.leases).
   Reads only. The port may carry :leases, that namespace's port map."
  [port params]
  (text {"leases" (leases/leases (or (:leases port) (leases/default-port))
                                 (supervisor-id params))}))

(defn handle-pack
  "The caller's own children in one summary (hive-agent.sixth-sense.pack).
   Reads only. The port may carry :pack, that namespace's port map."
  [port params]
  (if-let [lead (supervisor-id params)]
    (text (pack/pack (or (:pack port) (pack/default-port)) lead))
    (error {"error" "the call names no caller, so there is no pack to read"})))

(def pane-watcher-classes
  "Sense classes the hive-tmux pane watcher (hive-tmux.claude.sense) shouts.
   They are not built in here, so they are named for the `classes` param's
   description only: the set a receptor may name is open, never this list."
  ["context-high" "pane-idle" "pane-waiting" "goal-ended" "tmux-job"])

(def param-specs
  "Wire param -> JSON schema. Which verbs read one is said by `verbs`."
  {"consumer" {:type "string" :description "cursor owner (default: the calling MCP session, else \"coordinator\")"}
   "cursor"   {:type "integer" :description "read after this cursor instead of the consumer's own; never rewinds it"}
   "from"     {:type "string" :enum ["oldest"] :description "drain: a consumer with NO stored cursor starts at the head (only what is said from now on); from=\"oldest\" reads the retained backlog instead"}
   "limit"    {:type "integer" :description "max senses (recent: default 20)"}
   "timeout_s" {:type "number" :minimum 0 :maximum 100 :description "wait at most this many seconds (default 30, maximum 100, under the 120 s at which a harness backgrounds a call)"}
   "timeout_ms" {:type "integer" :minimum 0 :maximum 100000 :description "wait: the same bound in milliseconds (maximum 100000). The host also reads it as this call's read deadline, so the wait returns 1 s earlier; timeout_s wins when both are given"}
   "parent"   {:type "string" :description "receptor: only lings spawned by this agent (default: the calling MCP session when no receptor is named or tuned; \"*\" = every parent)"}
   "projects" {:type "array" :items {:type "string"} :description "receptor: project ids"}
   "agents"   {:type "array" :items {:type "string"} :description "receptor: these agents AND their whole lineage (every ling they spawned, transitively, through the swarm registry's parent chain); with no parent named, the agents replace the default caller scope"}
   "classes"  {:type "array"
               :items {:type "string"}
               :description (str "receptor: sense classes. The set is OPEN (any :sense/<name> a snapshot holds), "
                                 "so it is no enum. Built-in: "
                                 (clojure.string/join ", " (map core/class->wire (classes/class-set classes/default-registry)))
                                 ". Also shouted by other emitters, e.g. the hive-tmux pane watcher: "
                                 (clojure.string/join ", " pane-watcher-classes)
                                 ". `ss status` lists the classes this process perceives.")}
   "text"     {:type "string" :description "only senses whose text contains this substring (case-insensitive)"}
   "to"       {:type "string" :description "ask id or agent id"}
   "message"  {:type "string" :description "reply: the answer; grant: why, recorded on the ling's lease"}
   "turns"    {:type "integer" :minimum 1 :description "turns to add to the ling's lease"}
   "minutes"  {:type "integer" :minimum 1 :description "minutes to add to the ling's clock (only a run with a time budget has one)"}
   "cmd"      {:type "string" :description "heavy: the command to run in a slot: one shell string (run with bash -c), or a JSON array of argv strings; omit for the fence's status"}
   "mem"      {:type "string" :description "heavy: MemoryMax of the run's systemd scope (default HIVE_HEAVY_MEM, else 4G)"}
   "cwd"      {:type "string" :description "heavy: working directory of the run"}
   "run_timeout_s" {:type "integer" :description "heavy: kill the run (and its children) after this many seconds once it started"}
   "queue_timeout_s" {:type "integer" :description "heavy: give up when no slot was free within this many seconds"}
   "deliver_to_successor" {:type "boolean"
                           :description "reply: when `to` (or the asker of an expired/gone ask) is a ling whose run ended, forward the text to its live successor of the same lineage (a resume named <id>-w-<await>-<n> or <id>-r<n>)"}})

(declare handle-ss)

(def verbs
  "The `ss` verb registry, in help order. Dispatch, the advertised params,
   the description and the `help` answer are all projected from it, so a new
   verb is one entry. :bind takes the sense port and returns a RAW 1-arity fn
   (the swarm CLI dispatcher's leaf check is fn?)."
  [{:verb "help" :params []
    :summary "this text: every verb, its params, and how senses are consumed"
    :bind (fn [port] (fn [p] (handle-ss port (assoc p :command "help"))))}
   {:verb "drain" :params ["consumer" "cursor" "limit" "from" "parent" "agents" "projects" "classes"]
    :summary "senses this consumer has not drained yet -> {senses, cursor, epoch, pulse?}; consume-once, advances its cursor. A consumer with NO stored cursor starts at the HEAD (only what is said from now on); pass from=\"oldest\" to read the retained backlog instead. `pulse` (present when any ling is alive) lists who is working, so an empty `senses` is not silence"
    :bind (fn [port] (fn [p] (handle-drain port p)))}
   {:verb "wait" :params ["parent" "agents" "projects" "classes" "timeout_s" "timeout_ms" "consumer" "from"]
    :summary "bounded poll (timeout_s, or timeout_ms, default 30 s, max 100 s; with timeout_ms, which the host also takes as the call's read deadline, it returns 1 s early); consume-once on the SAME cursor `ss drain` advances (including hidden senses): consumer defaults to the one your drain uses, so a wait hands over only senses not yet drained or waited for, and blocks until one arrives or the timeout. A consumer with NO stored cursor starts at the HEAD (only what is said from now on); pass from=\"oldest\" to be handed the retained backlog. Returns {senses, cursor, epoch}, {timeout true, pulse?}, or {interrupted true}. Inbox mail addressed to YOUR session (swarm inbox send to=<you>) wakes the wait at once and arrives as senses of class `inbox` (detail.inbox: from, id, seq, time, body; detail.reply: how to answer), whatever classes or parent you tuned; mail a wait hands over is not repeated in the next ---INBOX--- piggyback"
    :bind (fn [port] (fn [p] (handle-wait port p)))}
   {:verb "monitor" :params ["parent" "agents" "projects" "classes" "text"]
    :summary "a ready shell command (`bb -cp <hive-agent>/bb -m hive-agent.ss-monitor ...`: babashka, no JVM, runs from any directory) for a terminal pane: it tails the snapshot read-only and prints one line per NEW matching sense -> {command, receptor, snapshot, output, note}; consumes nothing and moves no cursor. A fallback: see `watching: in-process`"
    :bind (fn [port] (fn [p] (handle-monitor port p)))}
   {:verb "pulse" :params ["parent" "projects"]
    :summary "who is alive and working -> {pulse [{agent, state, idle-ms, turn?, turns-left?, minutes-left?, context?, tools?, project?, task?}], admission?}; read-only, consumes nothing. `admission`, only while the host's limit on working lings is on: {running, queued, used, limit, state, load-per-core, swap-used-pct}; the line itself is `agent spawn-queue`"
    :bind (fn [port] (fn [p] (handle-pulse port p)))}
   {:verb "recent" :params ["limit" "parent" "agents" "projects" "classes"]
    :summary "newest senses, oldest first -> {senses}; read-only, moves no cursor"
    :bind (fn [port] (fn [p] (handle-recent port p)))}
   {:verb "status" :params []
    :summary "read-only: {sources [{id, attached}], head, epoch, consumers {id cursor}, classes, aliases (count), snapshot {path, attached}}"
    :bind (fn [port] (fn [_] (handle-status port)))}
   {:verb "tune" :params ["parent" "agents" "projects" "classes"]
    :summary "set YOUR default receptor, the filter your drain/wait/recent/pulse apply when a call names none -> {receptor}; it touches no other session. No args clears it (you then hear your own lings); parent \"*\" tunes to every parent; agents=[..] follows those agents and every ling under them"
    :bind (fn [port] (fn [p] (handle-tune port p)))}
   {:verb "heavy" :params ["cmd" "mem" "cwd" "run_timeout_s" "queue_timeout_s"]
    :summary "the heavy-run slot fence (JVM test gate, gremlins, go test, cargo): with no cmd -> {slots, held, free, gate, waiting}; with cmd, waits while host MemAvailable < 8G (HIVE_HEAVY_MIN_AVAIL_GB) and while all floor(cores/4) slots are held (HIVE_HEAVY_SLOTS), then runs it in `systemd-run --user --scope` MemoryMax=mem MemorySwapMax=0 CPUQuota=400% --expand-environment=no (cmd reaches bash unchanged) -> {ok, exit, output (tail), slot, slots, waited-ms}; on a systemd-run without that option the run is as before and the answer adds note {id expand-environment-unsupported, line}. The slots are the lock files ~/.local/bin/hive-heavy takes, so script and verb share one fence. While waiting the caller's pulse reads queued-on-slot (heavy-running while it runs), never blocked, and the wait is not charged to its time lease; a wait in the script's queue is"
    :bind (fn [port] (fn [p] (handle-heavy port p)))}
   {:verb "leases" :params []
    :summary "the live turn leases of your lineage -> {leases [{agent, parent, project, relation, used, granted, remaining, hard-cap, spare, minutes-left?, minutes-uncharged?, context-used-pct?, plea?}]}: your own, every ling under you, and the parent and siblings you could borrow turns from. `spare` is what a relative can borrow now; `minutes-left` only when the run has a clock, `minutes-uncharged` what it waited in `ss heavy` or on a rate limit for free; `context-used-pct` is estimated context use (or \"unknown\") on loops that report it; `plea` {ask-id, turns, minutes, reason, seconds-left} is an open request, answer it with `ss reply to=<ask-id>`. Read-only"
    :bind (fn [port] (fn [p] (handle-leases port p)))}
   {:verb "pack" :params []
    :summary "the lings that named you as the parent, in one summary -> {text, children [{agent, outcome, turns?, card?, run-id?, idle-min?, suspect?, queued?, parent?, earlier?}], by-outcome, landed, blocked, open, turns, incomplete?}. A child spawned under another parent is not in it; a running one whose parent has ended is listed under its nearest living ancestor (`parent`). Outcome: completed, failed, truncated, killed, parked, never-started, running, or unknown when no end is on record or something newer than the last end was heard; the newest run decides, and a chain of resumed runs is one child (`earlier`). `suspect` marks a completion that may have delivered nothing. `text` is the one message to send up: counts, every child that did not complete with its reason, then the completed ones, which alone are left out when it is long. The answer stays under about 12000 characters for 25 children; long chains with open asks can pass that. A source that did not answer is named in `incomplete`. Read-only, consumes no sense"
    :bind (fn [port] (fn [p] (handle-pack port p)))}
   {:verb "grant" :params ["to" "turns" "minutes" "message"] :required #{"to"}
    :summary "extend a running ling BEFORE it asks: turns and/or minutes, with why in message. Only an ancestor of the ling may. Answers {ok, added {turns, minutes}, used, granted, remaining, hard-cap, told}, `added` being what the lease really gained and `told` whether the ling was sent a message about it; ok is false, with error, when a part you asked for did not land. To answer a plea, use `ss reply`"
    :bind (fn [port] (fn [p] (handle-grant port p)))}
   {:verb "reply" :params ["to" "message" "deliver_to_successor"] :required #{"to" "message"}
    :summary "answer a sense: `to` an ask id answers the ask; an agent id with a pending ask answers its newest ask (the answer names it as ask-id, and lists the others still open when there are several); an agent id with none nudges that agent; deliver_to_successor=true forwards a reply that cannot reach an ended ling to its live successor (<id>-w-<await>-<n> / <id>-r<n>, same parent); a coordinator id (coordinator:<pid> or coordinator:<8-hex session-id prefix>) is typed into that Claude Code session's tmux pane (the `swarm tmux say` route), never nudged, and the say job is awaited (<=5s); the answer carries its :job-id, and a failure carries :reason (no-session, no-pane, busy, hive-tmux-absent, no-job-id, or the job's own): :delivery :sent (delivered? true) | :queued (delivered? false, poll `swarm tmux job`) | :skipped/:failed (ok false, :reason e.g. pending-human-input); when it is not delivered the answer names the session to SendMessage"
    :bind (fn [_] (fn [p] (handle-reply p)))}])

(defn usage
  "One-line usage of verb entry `v`: <required> and [optional] params."
  [{:keys [verb params required]}]
  (clojure.string/join " " (concat ["ss" verb]
                                   (map #(if (contains? required %) (str "<" % ">") (str "[" % "]")) params))))

(def params
  "`param-specs` each tagged with the verbs that read it, for the host to fold
   into the swarm tool's inputSchema (hive-mcp.tools.composite/build-merged-tool)."
  (let [readers (reduce (fn [m {:keys [verb params]}]
                          (reduce #(update %1 %2 (fnil conj []) verb) m params))
                        {} verbs)]
    (into {} (map (fn [[p vs]]
                    [p (update (param-specs p) :description
                               #(str "[ss " (clojure.string/join "|" vs) "] " %))]))
          readers)))

(def semantics
  "[term explanation] pairs: how senses are produced, kept and consumed."
  [["sense" "a ling asking, blocked, rate-limited (its LLM provider answered HTTP 429 and the call waits to retry), completed, truncated (stopped by a turn/budget/constraint limit), failed (error), dead of context, or never started; progress chatter is not a sense (except a progress message starting \"FAILED:\", an error)"]
   ["progress" "a progress shout the ling sent DELIBERATELY (the hivemind shout tool, non-blank message; the host marks it deliberate) is one progress sense; phrased as a question (its message ends in \"?\", or opens \"QUESTION:\" / \"Decision needed:\") it is an ask sense instead, so a receptor tuned to ask/blocked hears it. The per-turn bb-ling telemetry rows (\"bb-ling turn N ...\"), backoff and auth-recovery lines are not deliberate and are never progress senses; a backoff after HTTP 429 is a rate-limited sense. Heard by a receptor that names no classes; to drop it name the classes you want without progress (`ss tune classes=[\"ask\",\"blocked\",\"completed\",...]`), to hear only it `ss drain classes=[\"progress\"]`"]
   ["aliases" "event-type spellings are canonicalised before classification: done|finished|complete|success -> completed; failed|failure|fail|warn|exception -> error; question|need-input|needs-input|help|stuck|waiting|prompt-stall -> blocked; context-overflow -> context-death. `ss status` counts the registered aliases"]
   ["detail" "a sense may carry \"detail\": whitelisted facts from the shout (termination, error-type, reason, task-id, run-id, ask-id, idle-ms, kanban-task-id, task cut to 200 chars, commit); absent when none. Terminal senses of one run (same agent, class and run-id) are logged once"]
   ["lifecycle exits" "the host's own end-of-run lines (\"bb-ling exit\", \"Completed turns=N\") that report a plain completion are folded into the ling's completion sense: its detail gains turns, tool-calls, run-id and \"exits\" (the lines absorbed), and its project is the ling's real one, never \"global\". An exit with no completion before it is ONE completed sense. Error, truncated and aborted exits are never folded"]
   ["never-started" (str "a ling registered in the swarm (e.g. by agent spawn/batch-spawn) that sends NO shout, makes NO tool call and registers NO process within "
                         (quot liveness/default-window-ms 1000)
                         " s of its spawn yields exactly one never-started sense naming agent, parent and cwd; a late sign of life never yields a second. Window: config.edn [:services :agent :sixth-sense :never-started-ms] > AGENT_SS_NEVER_STARTED_MS env > "
                         liveness/default-window-ms " ms. Lings already registered when the watch starts, and lings unregistered (killed) before the window ends, are not reported")]
   ["commit" (str "OPT-IN class: a git worktree (every repo under the workspace root, listed through hive-git) whose branch head moved, or a new worktree, yields one commit sense: agent = the worktree's hive-git owner (`git ship worktree add owner=<agent>`), else the ling whose cwd is that worktree, else \"unknown\"; project = repo name; text \"<branch> <short-sha> <subject>\"; detail commit {repo, branch, head, prev-head, path}. The first poll only seeds; a removed worktree yields nothing. A receptor that names no classes does NOT hear it: `ss drain classes=[\"commit\"]` or `ss tune classes=[...,\"commit\"]`. Source id git-progress, off until config.edn [:services :agent :sixth-sense :git] {:enabled? true :interval-ms "
                  git-progress/default-interval-ms " :root \"~/PP/hive\"} (defaults: disabled, "
                  git-progress/default-interval-ms " ms, ~/PP/hive); read at start")]
   ["host-pressure" "HOST-WIDE class from the host pressure watch (source id host-pressure; reads /proc/meminfo and /proc/loadavg every 10 s, no subprocess): one sense per state change of host memory, ok >= 14G, tight < 14G, low < 10G, crit < 4G MemAvailable; a state is left upward only at its bound + 2G, so it does not flap. Agent \"host\", no parent: OPT-IN. A receptor naming no classes does not hear it; name `host-pressure` in classes to hear it, and then no parent, agents or projects the receptor names hide it. Text \"host-pressure low (was tight): MemAvailable 8.2G, swap 71.0%, load/core 4.31\"; detail host-pressure {state, prev-state, mem-available-gb, swap-used-pct, load-per-core, cores}. While crit, agent spawn and batch-spawn are refused. Config: config.edn [:services :agent :sixth-sense :host-pressure] {:enabled? :interval-ms :tight-gb :low-gb :crit-gb :margin-gb}"]
   ["heavy" "`ss heavy` is the native heavy-run slot fence (hive-agent.sixth-sense.heavy-slot), sharing /tmp/hive-heavy.<i>.lock with ~/.local/bin/hive-heavy. A ling that waits on a slot, through the verb or through the script (marker files /tmp/hive-heavy.queue/<agent>.<pid>, agent from HIVE_AGENT_ID), completes no turn: its pulse beat reads queued-on-slot (heavy-running once it runs) and the bb-ling stall watchdog does not shout blocked {reason no-progress} for it"]
   ["orphan-jvm" "HOST-WIDE class from the orphan JVM watch (source id orphan-jvm; reads /proc every 60 s, no subprocess, never kills): one sense per NEWLY orphaned nREPL or test JVM, i.e. one whose worktree has no ling live in the pulse, no CIDER session (hive-emacs registry) owned by a live agent or a coordinator, and no live or coordinator owner recorded by hive-git. ppid 1 is NOT evidence. Never judged: the live hive-mcp JVM (the one listening on 7910, or running hive-mcp.server.core), this process, a JVM younger than 10 min, and anything during the first 10 min after the watch attached. Agent \"host\", no parent: OPT-IN, heard only by a receptor that names `orphan-jvm` in classes. Text \"orphan-jvm nrepl pid 4242 (2512 MB) in /w/x, owner-guess ling-a, port 7933\"; detail orphan-jvm {pid, rss-mb, cwd, worktree, owner-guess, kind, port}. Only the RAM owner reaps. Config: config.edn [:services :agent :sixth-sense :orphan-jvm] {:enabled? :interval-ms :min-age-ms :exclude-ports}"]
   ["log" (str "bounded to " slog/default-capacity " senses, oldest dropped first; each sense gets a sequence number, a cursor is the newest one seen")]
   ["drain" "consume-once PER CONSUMER: the consumer (`consumer`, else the calling MCP session, else \"coordinator\") keeps its own cursor; a drain returns only senses after it and advances it. A consumer with NO stored cursor starts at the log's HEAD, so a new reader hears only what is said from now on; `from=\"oldest\"` reads the retained backlog instead. `cursor` replays after that point without rewinding it. Senses a receptor hides are consumed too"]
   ["wait" "consume-once on the consumer's SAME cursor as `ss drain` with that consumer, including senses hidden by the receptor. Without `consumer` it is the cursor your default `ss drain` advances, so drain and wait never hand over one sense twice; a blank explicit consumer is an error. Waits timeout_s (or timeout_ms / 1000) seconds, default 30, at most 100 (a harness backgrounds a call still running at 120 s): call again to wait longer. Interrupt returns {interrupted true} and retains the thread interrupt flag"]
   ["epoch" "names the sense log a cursor belongs to; restored with the snapshot, new only when the log itself is new (no snapshot, or a reset). A drain whose epoch differs from the one your cursor came from means that cursor is meaningless: drop it and drain from 0"]
   ["watching: in-process" "follow your lings through this tool: `ss tune` once, then `ss drain` between steps, or `ss wait` to block up to 100 s. No babashka task is a supported watcher. The `ss monitor` command is a fallback for a terminal pane: it exits 2 on bad flags and exits non-zero (1, reason on stderr) when the snapshot stays unreadable, so a background waiter never reports success while watching nothing"]
   ["recent" "a read-only window; safe to repeat, never consumes"]
   ["status" "`ss status` shows each source and whether it is attached (an unattached one is retried on the next read, at most every 5s), the log head and epoch, every consumer's cursor, the classes and the snapshot path"]
   ["receptor" "parent/projects/classes on drain|recent filter that call only; `tune` sets the default. No classes = every class except the opt-in ones (commit)"]
   ["snapshot" "log + every consumer's cursor live in one EDN file, atomically replaced on each new sense and each advancing drain, so a shell monitor may poll it read-only. Path: config.edn [:services :agent :sixth-sense :path] > AGENT_SIXTH_SENSE_PATH env > ~/.local/share/hive-agent/sixth-sense.edn"]])

(def purpose
  "One line: what the `ss` subdomain is for."
  "sixth-sense: hear what the hivemind needs from you (asks, blockers, rate limits, completions, truncations, failures, context deaths, lings that never started); `ss help` lists verbs")

(def scope-semantics
  "[term explanation] pairs for who a reader hears and who is alive; shown
   after `semantics`."
  [["pulse" "one row per ling heard from and not ended: agent, state (working, or the class of its last non-terminal sense: blocked, ask, ...), idle-ms since its last shout, and turn, tools, project, task when known; turns-left and minutes-left are what its lease still has (`ss grant` extends it); context {size, window, share} is how full its run is, in tokens (a part nobody counted reads \"unknown\"): a run at 0.85 or more is not resumed. Every shout beats it, progress included; a terminal sense (completed, truncated, error, context-death) or a never-started one ends it. Never a sense: it wakes nobody and consumes nothing. Rides on `drain` and on a `wait` timeout; `ss pulse` reads it alone. In memory only: empty after a host restart until lings shout again; a ling silent for 30 min is forgotten"]
   ["default scope" "the PARENT a drain|wait|recent|pulse hears is decided on its own: the one the call names, else the one you tuned, else YOU (parent = the calling MCP session id), whatever projects or classes narrow the call. parent \"*\" hears every swarm on the host. A transport that names no caller has no default parent, as before"]
   ["hidden" "a drain that consumed senses its receptor did not hand over says so: \"hidden\" {count, orphans, after}. `orphans` name no parent, so no parent-scoped reader ever hears them. To read the span, drain again with cursor=<after> and a wider receptor (parent \"*\"); a session resumed under a new id finds its old lings there"]
   ["tune" "sets the receptor of the CALLING session only; it used to be one value for the whole host, so one coordinator's tune filtered every other session's drain"]
   ["consumers" "a consumer the log has rolled past (it already lost senses to the capacity bound) is dropped on the next drain by anyone: it would read exactly what a new consumer reads, so nothing more is lost and `ss status` lists only live readers"]])

(def description
  "The subdomain's help text: purpose line, verb usages, semantics."
  (str "ss (" purpose "). Call as mcp__hive__swarm command=\"ss <verb>\".\n"
       "Verbs:\n"
       (clojure.string/join "\n" (map #(str "  " (usage %) "\n      " (:summary %)) verbs))
       "\nSemantics:\n"
       (clojure.string/join "\n" (map (fn [[k v]] (str "  " k ": " v))
                                      (concat semantics scope-semantics)))))

(defn handlers-for
  "verb -> 1-arity handler bound to the sense `port`, projected from `verbs`."
  [port]
  (into {} (map (fn [{:keys [verb bind]}] [verb (bind port)])) verbs))

(def command-handlers
  "The verbs bound to the process sense port (api/sense-port)."
  (handlers-for (api/sense-port)))

(defn- guarded
  "A leaf that answers a thrown error as an MCP error instead of throwing
   into the host dispatcher. An interrupted poll ends immediately and retains
   the thread's interrupt flag."
  [h]
  (fn [params]
    (try (h params)
         (catch InterruptedException _
           (.interrupt (Thread/currentThread))
           (text {"interrupted" true}))
         (catch Throwable t
           (log/warn "[ss] handler threw" (ex-message t))
           (error {"error" (ex-message t)})))))

(defn verb-of
  "The verb in `command` with a leading `ss` dropped: \"\" for a bare `ss`,
   nil for no command."
  [command]
  (some-> command str clojure.string/trim
          (clojure.string/replace #"^ss(\s+|$)" "")
          clojure.string/trim))

(defn help-answer
  "The `help` answer: `description` plus the snapshot path resolved now."
  []
  {:type "text" :text (str description "\n  snapshot path now: " (sstore/default-path))})

(defn wire-params
  "`params` with each string key also readable as its keyword: an MCP client
   may send a call's arguments string-keyed (\"timeout_ms\"), and every
   handler here destructures keywords. A keyword key wins over the same name
   given as a string. Pure."
  [params]
  (reduce-kv (fn [m k v]
               (if (and (string? k) (not (contains? m (keyword k))))
                 (assoc m (keyword k) v)
                 m))
             params
             params))

(defn handle-ss
  "Dispatch on the bare verb (\"drain\") or the subdomain-qualified one
   (\"ss drain\") against the sense `port` (default: api/sense-port), with the
   params read through `wire-params`. No verb, a bare `ss`, or `help` answers
   `help-answer`; an unknown verb an MCP error naming every verb's usage."
  ([params] (handle-ss (api/sense-port) params))
  ([port params]
   (let [params  (wire-params params)
         command (:command params)
         verb    (verb-of command)]
     (if (contains? #{nil "" "help"} verb)
       (help-answer)
       (if-let [h (get (handlers-for port) verb)]
         ((guarded h) params)
         (error {"error"     "unknown command"
                 "command"   command
                 "available" (mapv :verb verbs)
                 "usage"     (mapv usage verbs)
                 "help"      "ss help"}))))))

(def subdomain "ss")

(defn- live-leaf
  "A leaf for `verb` that looks `handle-ss` up in this namespace AS IT IS AT
   CALL TIME. The command registry keeps the leaf handed to it at mount; an
   in-place reload (clj-reload) removes and recreates this namespace, minting
   new Vars, so a leaf closed over the mount-time Vars would keep running the
   old code. Nil `verb` routes the
   params' own command (a bare `ss`, an unknown verb)."
  [verb]
  (fn [params]
    (let [handle (ns-resolve (the-ns 'hive-agent.sixth-sense.mcp-tool) 'handle-ss)]
      (handle (cond-> params verb (assoc :command verb))))))

(def swarm-contribution
  "Contribution map for hive-addon.registry.commands/contribute! mounting the
   verbs as `swarm ss <verb>`. :_handler routes a bare `ss` and an unknown verb
   through `handle-ss`. Every leaf resolves `handle-ss` per call (`live-leaf`),
   so a reload of this namespace is live without re-contributing. :summary is
   the one-line purpose a host may list; :description the full help. No
   top-level MCP tool: the client sees only the fixed supertools."
  {subdomain
   {:handler     (into {:_handler (guarded (live-leaf nil))}
                       (map (fn [{:keys [verb]}] [(keyword verb) (guarded (live-leaf verb))]))
                       verbs)
    :params      params
    :summary     purpose
    :description description}})
