;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.classes
  "The REGISTRY of sense classes (OCP): what a shout can be perceived as,
   and the ALIAS table of event-type spellings.

   A class is ONE registration of a pure predicate over a shout map. Adding a
   class never edits a cond or a case: call `register-class!` (or `with-class`
   on a registry value) and `classify` follows.

   Two strata:
     - pure: a registry is a plain map {class-kw SenseClassSpec}; `with-class`,
       `without-class`, `classify` are functions of that value.
     - the process-wide registry and alias table: the built-ins (read from
       their var on every call) overlaid by one atom each of RUNTIME
       registrations, touched only by `register-class!`/`unregister-class!`
       and `register-alias!`/`unregister-alias!`, read by
       `registry`/`aliases`. A hot reload refreshes the built-ins and keeps
       the registrations.

   Before any predicate runs, the shout's event type is canonicalised through
   the alias table (\"done\" -> :completed, \"failed\" -> :error, ...); a new
   spelling is `register-alias!`, never an edit here.

   Per-turn progress chatter (:started, telemetry :progress, :wrap_notify, a
   plain tell) matches no class and so is never a sense; a :progress shout
   the agent sent deliberately (:deliberate? true) is :sense/progress."
  (:require [clojure.string :as str]
            [hive-agent.sixth-sense.schema :as schema]
            [malli.core :as m]))

;; =============================================================================
;; Event-type aliases (OCP: a new spelling is one registration)
;; =============================================================================

(def builtin-aliases
  "Spellings of the canonical ling event types that emitters (lings, hive-mcp,
   hand-written shouts) actually use. alias -> canonical event type. Data, so
   the defaults can be inspected and tested; `register-alias!` adds one."
  (merge
   (zipmap [:done :finished :complete :success] (repeat :completed))
   (zipmap [:failed :failure :fail :warn :exception] (repeat :error))
   (zipmap [:question :need-input :needs-input :help :stuck :waiting
            :prompt-stall :prompt_stall]
           (repeat :blocked))
   {:context-overflow :context-death}))

(defn with-alias
  "Alias table with `alias` meaning event type `canonical`. Pure."
  [aliases alias canonical]
  (when-not (and (keyword? alias) (keyword? canonical))
    (throw (ex-info "an event-type alias maps a keyword to a keyword"
                    {:alias alias :canonical canonical})))
  (assoc aliases alias canonical))

(defn without-alias [aliases alias] (dissoc aliases alias))

(defn overlay
  "`base` with `registrations` laid over it: a registration maps a key to its
   value, or to `::removed` to take a base entry away. Pure. The live alias
   table and class registry are both `(overlay built-ins registrations)`, so
   the built-ins are read from their var on every call and a hot reload that
   changes them takes effect at once, while what callers registered at
   runtime survives it."
  [base registrations]
  (reduce-kv (fn [m k v] (if (= ::removed v) (dissoc m k) (assoc m k v)))
             base registrations))

;; Only RUNTIME registrations live here, never the built-ins: a defonce cell
;; survives a remount, and a cell seeded with the built-ins kept the set of
;; the code that first created it (1.0.8 remounted over 1.0.7 and never
;; perceived :never-started or :truncated).
(defonce ^:private alias-registrations* (atom {}))

(defn aliases "The live alias table." [] (overlay builtin-aliases @alias-registrations*))

(defn register-alias!
  "Register an event-type spelling process-wide: shouts typed `alias` are
   classified as `canonical`. Returns `alias`."
  [alias canonical]
  (with-alias {} alias canonical)
  (swap! alias-registrations* assoc alias canonical)
  alias)

(defn unregister-alias! [alias] (swap! alias-registrations* assoc alias ::removed) alias)

(defn reset-aliases!
  "Back to the built-in aliases (tests, REPL)."
  []
  (reset! alias-registrations* {}))

(defn- canonical
  "`et` through `aliases`: exact first, then its lower-cased spelling."
  [aliases et]
  (when et
    (or (get aliases et)
        (get aliases (keyword (namespace et) (str/lower-case (name et))))
        et)))

(defn raw-event-type
  "The shout's event type as a keyword, whatever shape it arrived in: a
   keyword locally, a string after a JSON hop (\"conversation/ask\" keeps its
   namespace). A raw ask carries :type instead of :event-type. No aliasing."
  [shout]
  (let [et (or (:event-type shout) (:event_type shout) (:type shout))]
    (cond
      (keyword? et) et
      (and (string? et) (not (str/blank? et))) (keyword (str/trim et))
      :else nil)))

;; =============================================================================
;; Pure helpers over a shout (the hivemind fanout payload)
;; =============================================================================

(defn event-type
  "The shout's CANONICAL event type: `raw-event-type` through the alias
   table (`aliases`, default the live one), so \"done\", :finished and
   \"success\" all read :completed."
  ([shout] (event-type (aliases) shout))
  ([aliases shout] (canonical aliases (raw-event-type shout))))

(defn- kw-ish
  "A keyword from a keyword or (JSON) string, else nil."
  [v]
  (cond (keyword? v) v
        (and (string? v) (not (str/blank? v))) (keyword (str/replace (str/trim v) #"^:" ""))
        :else nil))

(defn- event-in? [types] (fn [shout] (contains? types (event-type shout))))

(def ^:private context-death-patterns
  "Context-window exhaustion as providers word it (mirrors
   hive-agent.llm.errors' overflow bank, which is private there)."
  [#"(?i)prompt is too long"
   #"(?i)context.length.exceeded"
   #"(?i)maximum context length"
   #"(?i)context window"
   #"(?i)context-overflow"
   #"(?i)input is too long"])

(defn- shout-text
  [shout]
  (str/join " " (keep #(let [v (get shout %)] (when (string? v) v))
                      [:message :task :error])))

(defn context-death?
  "An error whose cause is the model's context running out, or an explicit
   :context-death / :context-overflow event."
  [shout]
  (let [et (event-type shout)]
    (boolean
     (or (#{:context-death :context-overflow} et)
         (and (#{:error :failed} et)
              (or (= :context-overflow (kw-ish (or (get-in shout [:data :error/type])
                                                    (get-in shout [:data :error-type])
                                                    (get-in shout [:data :error_type]))))
                  (let [s (shout-text shout)]
                    (some #(re-find % s) context-death-patterns))))))))

;; =============================================================================
;; Pure registry value
;; =============================================================================

(defn registration-key
  "Where `spec` is registered: its :id when it has one (a further way to
   perceive a class that is already registered), else its :sense/class."
  [spec]
  (or (:id spec) (:sense/class spec)))

(defn with-class
  "Registry with `spec` registered under its `registration-key` (replacing
   any prior registration under that key). Throws on an invalid spec: a bad
   registration is a programming error, found at load time."
  [registry spec]
  (when-not (schema/valid-class-spec? spec)
    (throw (ex-info "invalid sense class spec" {:spec (dissoc spec :perceives?)})))
  (assoc registry (registration-key spec) spec))

(defn without-class
  "Registry without the registration under `k` (a class, or a spec's :id)."
  [registry k]
  (dissoc registry k))

(defn class-set
  "Every sense class `registry` can perceive, sorted."
  [registry]
  (into (sorted-set) (map :sense/class) (vals registry)))

(defn classify-spec
  "The registration that perceives `shout` under `registry`, or nil. The
   shout's event type is canonicalised through `aliases` (default: the live
   table) first, so every predicate sees :event-type as the canonical
   keyword. When several predicates hold, the highest :priority wins (ties
   broken by class name, so the answer never depends on map order)."
  ([registry shout] (classify-spec registry (aliases) shout))
  ([registry aliases shout]
   (let [et    (event-type aliases shout)
         shout (cond-> shout et (assoc :event-type et))]
     (->> (vals registry)
          (filter (fn [{:keys [perceives?]}]
                    (try (boolean (perceives? shout)) (catch Throwable _ false))))
          (sort-by (juxt (comp - #(or % 0) :priority) (comp str :sense/class) (comp str :id)))
          first))))

(defn classify
  "The class `shout` is perceived as under `registry`, or nil (see
   `classify-spec`)."
  ([registry shout] (classify registry (aliases) shout))
  ([registry aliases shout]
   (:sense/class (classify-spec registry aliases shout))))

(def ^:private normal-terminations #{:completed :done})

(defn truncated?
  "Stopped by a limit rather than finished: a :truncated event, or a
   :completed one whose [:data :termination] names something other than a
   normal finish (:max-turns, :budget, :constraint-hit, ...)."
  [shout]
  (let [et (event-type shout)]
    (boolean
     (or (= :truncated et)
         (and (= :completed et)
              (when-let [t (kw-ish (get-in shout [:data :termination]))]
                (not (normal-terminations t))))))))

(defn progress-failure?
  "A :progress shout whose message starts \"FAILED:\" (how hive-mcp's SAA
   orchestrator reports a failed step)."
  [shout]
  (and (= :progress (event-type shout))
       (let [m (:message shout)]
         (and (string? m) (str/starts-with? (str/triml m) "FAILED:")))))

(defn deliberate?
  "Did the agent CHOOSE to send `shout` (the hivemind shout tool marks it
   :deliberate? true), as opposed to runtime telemetry shouted on its behalf
   (the per-turn \"bb-ling turn N\" rows, backoff and auth-recovery lines)?
   Accepts the JSON spelling \"true\"."
  [shout]
  (let [v (get shout :deliberate? (get shout :deliberate))]
    (or (true? v) (= "true" v))))

(defn deliberate-progress?
  "A :progress shout the agent sent deliberately, with a non-blank message."
  [shout]
  (and (= :progress (event-type shout))
       (deliberate? shout)
       (let [m (:message shout)]
         (and (string? m) (not (str/blank? m))))))

(def question-patterns
  "How a deliberate progress message reads as a question to the coordinator:
   its last visible character is a question mark, or it opens with an asking
   prefix. Data, so the heuristic can be inspected and tested; a question
   mark mid-message (\"tried X? no, continuing\") is not one."
  [#"\?[\s\)\]\"'`*_]*$"
   #"(?i)^\s*(question|ask|decision needed|needs?[- ](a )?decision|needs[- ]human)\s*[:\-]"])

(defn question-shaped?
  "Is `message` phrased as a question (`question-patterns`)?"
  [message]
  (boolean (and (string? message)
                (some #(re-find % message) question-patterns))))

(defn question-progress?
  "A deliberate progress shout phrased as a question: the ling is asking,
   whatever event type it picked. A \"FAILED:\" step stays an error."
  [shout]
  (and (deliberate-progress? shout)
       (not (progress-failure? shout))
       (question-shaped? (:message shout))))

(defn rate-limited?
  "A ling's LLM call is held back by its provider's rate limit: the
   :llm/backoff progress line hive-agent.llm.request-fsm shouts after HTTP
   429, or the :llm/queued line hive-agent.llm.concurrency-gate shouts while
   the call waits for a subscription slot. Without this class the wait read
   as a silent hang. Accepts the JSON
   spellings."
  [shout]
  (and (= :progress (event-type shout))
       (let [{:keys [reason status]} (:data shout)
             reason (kw-ish reason)]
         (or (= :llm/queued reason)
             (and (= :llm/backoff reason)
                  (= 429 (if (number? status) (long status) (some-> status str str/trim parse-long))))))))

(defn output-limit-continuing?
  "A ling's reply was cut at the output-token limit for the first time in a
   row: the :llm/output-limit progress line hive-agent.loop.bb-agentic
   (truncation-notice) shouts while the run continues. Without this class
   the cut read as per-turn telemetry and the coordinator heard nothing
   until the run died. Accepts the JSON
   spellings."
  [shout]
  (and (= :progress (event-type shout))
       (= :llm/output-limit (kw-ish (get-in shout [:data :reason])))))

(def builtin-specs
  "The classes sixth-sense ships with. Each is a registration, nothing more;
   the list is data so the defaults can be inspected and tested. A spec with
   an :id is a further way to perceive a class registered elsewhere."
  [{:sense/class :sense/ask
    :doc "A ling asks the coordinator for a decision."
    :perceives? (event-in? #{:ask :conversation/ask :hivemind-ask})}
   {:sense/class :sense/ask
    :id :sense.ask/question-progress
    :doc "A deliberate progress shout phrased as a question (ends in \"?\", or opens \"QUESTION:\"): the ling is asking, whatever event type it picked."
    :perceives? question-progress?}
   {:sense/class :sense/blocked
    :doc "A ling cannot proceed."
    :perceives? (event-in? #{:blocked})}
   {:sense/class :sense/rate-limited
    :doc "A ling's LLM provider answered HTTP 429 and the call is waiting to retry; the text names the wait and the attempt. Not terminal: the ling's next turn reads as working again."
    :perceives? rate-limited?}
   {:sense/class :sense/completed
    :doc "A ling finished its task."
    :terminal? true
    :perceives? (event-in? #{:completed})}
   {:sense/class :sense/truncated
    :id :sense.truncated/output-limit-continuing
    :doc "A ling's reply was cut at the output-token limit for the first time in a row; the run continues with a larger budget. Not terminal: the ling still works."
    :priority 5
    :perceives? output-limit-continuing?}
   {:sense/class :sense/truncated
    :doc "A ling was stopped by a limit (turns, budget, a constraint) before finishing."
    :priority 5
    :terminal? true
    :perceives? truncated?}
   {:sense/class :sense/error
    :doc "A ling failed."
    :terminal? true
    :perceives? (event-in? #{:error :failed})}
   {:sense/class :sense/error
    :id :sense.error/progress-failed
    :doc "A progress shout reporting a failed step (\"FAILED: ...\"); a step, not the run's end."
    :perceives? progress-failure?}
   {:sense/class :sense/progress
    :doc "A progress shout the ling sent deliberately (the hivemind shout tool, with a message); per-turn telemetry is not one."
    :priority -1
    :perceives? deliberate-progress?}
   {:sense/class :sense/context-death
    :doc "A ling ran out of context; it is dead, not merely failed."
    :priority 10
    :terminal? true
    :perceives? context-death?}
   {:sense/class :sense/parked
    :doc "A ling ended its run on purpose to wait for an event (the park tool). Not a failure and not a completion: the awaiter resumes it at its chat-point tip; :detail carries :run-id and :awaiter-id."
    :terminal? true
    :perceives? (event-in? #{:parked})}
   {:sense/class :sense/never-started
    :doc "A spawned ling showed no sign of life within the liveness window."
    :perceives? (event-in? #{:never-started})}
   {:sense/class :sense/worktree-collision
    :doc "Two agents or cider sessions of different owners work in one worktree (hive-agent.sixth-sense.worktree-collision); :detail names the path and the owners. One lane must leave it."
    :perceives? (event-in? #{:worktree-collision})}
   {:sense/class :sense/duplicate-gate
    :doc "One PR head was asked to be gated twice (hive-git ship land gate=local|dispatch); the second start shared the running gate's result."
    :perceives? (event-in? #{:duplicate-gate})}
   {:sense/class :sense/commit
    :doc "A worktree's branch head moved (a ling committed). Opt-in: a receptor hears it only when it names the class."
    :perceives? (event-in? #{:commit})}
   {:sense/class :sense/host-pressure
    :doc "The host's memory pressure changed state (ok, tight <14G, low <10G, crit <4G MemAvailable, with hysteresis); detail host-pressure carries state, prev-state, MemAvailable, swap % and load per core. Host-wide and opt-in: heard only by a receptor that names the class, whatever parent or agents it names."
    :perceives? (event-in? #{:host-pressure})}
   {:sense/class :sense/orphan-jvm
    :doc "An nREPL or test JVM whose worktree has no live ling in the pulse, no live cider owner and no claiming coordinator (ppid 1 is not evidence); detail orphan-jvm carries pid, rss-mb, cwd, worktree, owner-guess, kind and port. Report only: the RAM owner reaps. Host-wide and opt-in: heard only by a receptor that names the class, whatever parent or agents it names."
    :perceives? (event-in? #{:orphan-jvm})}])

(def default-registry
  (reduce with-class {} builtin-specs))

;; =============================================================================
;; Process-wide registry (the only mutable cell in this ns)
;; =============================================================================

(defonce ^:private class-registrations* (atom {}))

(defn registry
  "The live registry value: the built-ins of the code loaded NOW, with the
   runtime registrations laid over them."
  []
  (overlay default-registry @class-registrations*))

(defn register-class!
  "Register a sense class process-wide. This is the whole of what adding a
   class costs."
  [spec]
  (with-class {} spec)
  (swap! class-registrations* assoc (registration-key spec) spec)
  (:sense/class spec))

(defn unregister-class!
  "Remove the registration under `k` (a class, or a spec's :id)."
  [k]
  (swap! class-registrations* assoc k ::removed)
  k)

(defn reset-registry!
  "Back to the built-ins (tests, REPL)."
  []
  (reset! class-registrations* {}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def EventType
  "An event type as a shout carries it: keyword locally, string after JSON."
  [:maybe [:or :keyword :string]])

(def GenShout
  "A shout map: the fields the predicates read, JSON spellings included."
  [:map
   [:event-type {:optional true} EventType]
   [:event_type {:optional true} EventType]
   [:type {:optional true} EventType]
   [:message {:optional true} [:maybe :string]]
   [:task {:optional true} [:maybe :string]]
   [:error {:optional true} [:maybe :string]]
   [:deliberate? {:optional true} [:maybe [:or :boolean :string]]]
   [:deliberate {:optional true} [:maybe [:or :boolean :string]]]
   [:data {:optional true} [:maybe :map]]])

(def Aliases [:map-of :keyword :keyword])

(def Registry
  "A registry value: registration key -> SenseClassSpec."
  [:map-of {:gen/elements [default-registry {}]} :keyword schema/SenseClassSpec])

(def ClassSpec
  [:and {:gen/elements builtin-specs} schema/SenseClassSpec])

(m/=> with-alias [:=> [:cat Aliases :keyword :keyword] Aliases])
(m/=> without-alias [:=> [:cat Aliases :any] Aliases])
(m/=> overlay [:=> [:cat [:maybe :map] [:maybe :map]] [:maybe :map]])
(m/=> aliases [:=> [:cat] Aliases])
(m/=> register-alias! [:=> [:cat :keyword :keyword] :keyword])
(m/=> unregister-alias! [:=> [:cat :keyword] :keyword])
(m/=> reset-aliases! [:=> [:cat] :map])
(m/=> raw-event-type [:=> [:cat GenShout] [:maybe :keyword]])
(m/=> event-type [:function [:=> [:cat GenShout] [:maybe :keyword]]
                  [:=> [:cat Aliases GenShout] [:maybe :keyword]]])
(m/=> context-death? [:=> [:cat GenShout] :boolean])
(m/=> registration-key [:=> [:cat ClassSpec] :keyword])
(m/=> with-class [:=> [:cat Registry ClassSpec] Registry])
(m/=> without-class [:=> [:cat Registry :keyword] Registry])
(m/=> class-set [:=> [:cat Registry] [:set schema/SenseClass]])
(m/=> classify-spec [:function [:=> [:cat Registry GenShout] [:maybe schema/SenseClassSpec]]
                     [:=> [:cat Registry Aliases GenShout] [:maybe schema/SenseClassSpec]]])
(m/=> classify [:function [:=> [:cat Registry GenShout] [:maybe schema/SenseClass]]
                [:=> [:cat Registry Aliases GenShout] [:maybe schema/SenseClass]]])
(m/=> truncated? [:=> [:cat GenShout] :boolean])
(m/=> output-limit-continuing? [:=> [:cat GenShout] :boolean])
(m/=> progress-failure? [:=> [:cat GenShout] :boolean])
(m/=> deliberate? [:=> [:cat GenShout] :boolean])
(m/=> deliberate-progress? [:=> [:cat GenShout] :boolean])
(m/=> question-shaped? [:=> [:cat [:maybe :string]] :boolean])
(m/=> question-progress? [:=> [:cat GenShout] :boolean])
(m/=> rate-limited? [:=> [:cat GenShout] :boolean])
(m/=> registry [:=> [:cat] Registry])
(m/=> register-class! [:=> [:cat ClassSpec] schema/SenseClass])
(m/=> unregister-class! [:=> [:cat :keyword] :keyword])
(m/=> reset-registry! [:=> [:cat] :map])
