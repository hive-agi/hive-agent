;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.exit-signal
  "LingExit -> the terminal hivemind signal a coordinator hears.

   A ling run ends exactly once, and the coordinator (through sixth-sense)
   must be told HOW, in one shared vocabulary. Two emit paths announce the
   same exit (the bb loop's own exit shout, and the headless adapter's
   spawn/dispatch completion); both project through this namespace so they
   can never disagree about the event type.

   Contract (shared with hive-mcp's shout path and sixth-sense perception):
     :completed      normal finish
     :truncated      stopped by a limit; :data {:termination <kw>}, e.g.
                     :max-turns, :repeat-break or :time-budget (the run's
                     wall-clock budget ran out)
     :error          failure; :data {:error/type <kw when known> :error-type
                     <same, survives JSON> :error <text>}; also a run that
                     ended on empty replies ({:termination :empty-reply
                     :error/type :empty-reply}), and a kill by
                     anyone outside deliberate-killers (:error/type :evicted
                     for a session-registry eviction, else the killer)
     :context-death  model context exhausted; :data {:error/type :context-overflow}
     :aborted        killed by the coordinator; :data {:killed-by ...}
     :parked         the run ended on purpose to wait for an event (the park
                     tool); :data {:termination :parked :awaiter-id <id>
                     :run-id <chat-point run id>}. Not a failure and not a
                     completion: nothing retries it, and `agent spawn
                     resume={run_id}` continues it at its tip.
   Every terminal shout carries :run-id (one value per run, so duplicate
   emits collapse) and :parent-id / :project-id / :task-id /
   :kanban-task-id when known.

   Stratification: L0 vocabulary tables, one port (ICausedAbort, which a
   loop implements), L1 calculations. No I/O, no atoms, no logging.
   Every decision is a table, so a new termination or error type is one
   registration entry (OCP), never an edit to a conditional chain."
  (:require [malli.core :as m]))

;; =============================================================================
;; L0 — Vocabulary
;; =============================================================================

(def terminal-events
  "Every event type a ling's terminal shout may carry."
  #{:completed :truncated :error :context-death :aborted :parked})

(def failure-events
  "Terminal events that announce a failed run. :parked is not one: a parked
   run chose to wait for an event and is resumed at its chat-point tip."
  #{:error :context-death})

(def result-discriminators
  "Ordered [result-key termination] pairs: the FIRST key present (truthy) on a
   run's result map names why the run stopped. Order is precedence: an error
   outranks a timeout, which outranks an abort, and so on. A result carrying
   none of them completed normally. Register a new ending by adding a pair."
  [[:error              :error]
   [:timeout            :timeout]
   [:aborted?           :aborted]
   [:parked?            :parked]
   [:max-turns?         :max-turns]
   [:constraint         :constraint-hit]
   [:repeat-break?      :repeat-break]
   [:empty-reply?       :empty-reply]
   [:empty-final-reply? :empty-final-reply]
   [:time-budget?       :time-budget]
   [:context-budget?    :context-budget]
   [:truncated?         :output-limit]])

(def termination->event
  "Total map from a termination to its terminal shout event. A limit that
   stopped the run is :truncated, never :completed."
  {:completed      :completed
   :max-turns      :truncated
   :constraint-hit :truncated
   :budget         :truncated
   :repeat-break   :truncated
   ;; The run's wall-clock budget ran out (hive-agent.loop.time-budget): a
   ;; limit stopped it, after one wrap-up turn whose report is the result.
   :time-budget    :truncated
   :context-budget :truncated
   ;; The model kept hitting the output limit (finish_reason length): a
   ;; limit stopped it, the history is whole, resume continues it.
   :output-limit   :truncated
   :aborted        :aborted
   ;; The run ended on purpose to wait for an event (the park tool): not a
   ;; failure, not a completion, resumable at its chat-point tip.
   :parked         :parked
   :error          :error
   :timeout        :error
   ;; The model kept answering with nothing: the run did no work, so it is
   ;; a failure, never a completion and not merely a limit.
   :empty-reply    :error
   ;; The run finished but its final answer is blank: nothing to report.
   :empty-final-reply :error})

(def error-type->event
  "Error types whose failure has a name of its own. Consulted before
   termination->event: a context overflow is a :context-death, whatever
   rail reported it."
  {:context-overflow :context-death})

(def deliberate-killers
  "Who may end a run as a deliberate kill, announced :aborted (never a
   sense: the killer already knows). Any other killer (a session-registry
   eviction, a reaper) ended a live ling nobody asked to stop, so the
   coordinator must hear it: :error. Register a deliberate killer here."
  #{:coordinator})

(def killer->error-type
  "The :error/type an undeliberate kill announces, by killer. An
   unregistered killer names itself."
  {:session-registry :evicted})

(def routing-keys
  "Keys a terminal shout's :data carries from the exit when present: which
   run, whose ling, which project, which task."
  [:run-id :parent-id :project-id :task-id :kanban-task-id])

(def delivery-keys
  "Keys a COMPLETED exit payload carries from the adapter's boundary to its
   terminal shout's :data: the delivery :evidence gathered in the ling's cwd
   and the :suspect verdict on it (hive-agent.loop.delivery). The bb loop's
   own exit shout has neither."
  [:evidence :suspect])

(def exit-keys
  "Keys an exit payload carries from the run to its terminal shout: why it
   stopped, who killed it, its error type, the loop's own run id (shared with
   the loop's exit shout, so the two emits collapse into one sense), the
   delivery-keys and the routing-keys. Every event builder on the
   spawn/dispatch exit path keeps exactly these. A builder that whitelists
   fewer turns a coordinator kill into an :error, files the run under
   \"global\", leaves two senses for one run, or hides a completion that
   delivered nothing."
  (-> [:termination :error/type :error-type :killed-by :ling-run-id :awaiter-id :ling-id]
      (into delivery-keys)
      (into routing-keys)))

(defn delivery-scope
  "The delivery-keys of `m` that carry a value. Pure."
  [m]
  (into {} (keep (fn [k] (when-some [v (get m k)] [k v]))) delivery-keys))

(def error-text-max
  "Longest error text a terminal shout carries."
  500)

(def cause-keys
  "Keys of a failure's cause (the error map the run died on) that its
   terminal shout lifts to the top of :data, so the coordinator reads which
   call failed, on which rail, against which provider and model."
  [:recovery/rail :provider :model :status])

;; =============================================================================
;; Port — an abort that names its cause
;; =============================================================================

(defprotocol ICausedAbort
  "An agentic loop that can be ended with a stated cause, so its one exit
   shout says why. IAgenticLoop/abort! cannot carry one; a loop that
   implements this treats abort! as a coordinator kill."
  (abort-with! [loop cause]
    "End the run now. `cause` is {:killed-by <who>} for a kill (exit
     :aborted), or {:termination <kw> :error <text>} for any other ending
     imposed from outside (e.g. :timeout, exit :error). Returns
     {:aborted? true :result <the delivered result>}."))

;; =============================================================================
;; L1 — Calculations
;; =============================================================================

(defn short-error
  "`s` as a shout-sized error text: at most error-text-max characters, an
   ellipsis marking a cut. nil stays nil. Pure."
  [s]
  (when (some? s)
    (let [s (str s)]
      (if (<= (count s) error-text-max)
        s
        (str (subs s 0 (dec error-text-max)) "…")))))

(defn cause-data
  "The shout-sized projection of a failure `cause` (an error map such as a
   provider Err detail): {:cause {:error :message :recovery/rail :provider
   :model :status}} plus the cause-keys at the top level. nil values are
   dropped; a non-map cause gives {}. Pure."
  [cause]
  (if-not (map? cause)
    {}
    (let [c (into {} (remove (comp nil? val))
                  {:error         (:error cause)
                   :message       (some-> (:message cause) short-error)
                   :recovery/rail (:recovery/rail cause)
                   :provider      (:provider cause)
                   :model         (:model cause)
                   :status        (:status cause)})]
      (cond-> (select-keys c cause-keys)
        (seq c) (assoc :cause c)))))

(defn routing-scope
  "The routing-keys of `m` that carry a value: the scope every shout of a
   run carries so the coordinator can route it and name its task. Pure."
  [m]
  (into {} (keep (fn [k] (when-some [v (get m k)] [k v]))) routing-keys))

(defn exit-scope
  "The exit-keys of `m` that carry a value: what an event builder on the
   exit path must keep from its payload so the terminal shout still names
   the run's ending, killer, run id and routing scope. Pure."
  [m]
  (into {} (keep (fn [k] (when-some [v (get m k)] [k v]))) exit-keys))

(defn result->termination
  "Why the run behind `result` stopped, read from its discriminator keys
   (see result-discriminators). Pure."
  [result]
  (or (some (fn [[k termination]] (when (get result k) termination))
            result-discriminators)
      :completed))

(defn- keywordish
  "Accept a keyword or its JSON string spelling."
  [x]
  (cond (keyword? x) x
        (and (string? x) (seq x)) (keyword x)
        :else nil))

(defn known-error-type
  "`t` as an error type worth announcing: a keyword, and not :unknown."
  [t]
  (let [k (keywordish t)]
    (when (and k (not= :unknown k)) k)))

(defn- killer
  "Who killed the run behind `exit`: its :killed-by, or :coordinator for an
   abort that names none (IAgenticLoop/abort! is a coordinator kill)."
  [exit]
  (or (keywordish (:killed-by exit)) :coordinator))

(defn- aborted?
  [exit]
  (= :aborted (keywordish (:termination exit))))

(defn deliberate-kill?
  "True when `exit` is an abort by one of the deliberate-killers. Pure."
  [exit]
  (and (aborted? exit) (contains? deliberate-killers (killer exit))))

(defn undeliberate-kill?
  "True when `exit` is an abort nobody asked for: a live ling ended by a
   killer outside deliberate-killers (e.g. a session-registry eviction).
   Pure."
  [exit]
  (and (aborted? exit) (not (deliberate-kill? exit))))

(defn- exit-error-type
  "The error type `exit` announces: its own when known, else the one an
   undeliberate kill names (killer->error-type, or the killer itself)."
  [exit]
  (or (known-error-type (:error/type exit))
      (when (undeliberate-kill? exit)
        (let [k (killer exit)] (get killer->error-type k k)))))

(defn exit-event
  "The terminal shout event for `exit`, a LingExit map
   {:termination kw :error/type kw? :killed-by kw? ...}. Only a deliberate
   kill is :aborted; an undeliberate one is an :error the coordinator hears.
   An unregistered termination shouts :error: an ending nobody named is not
   a success to announce. Pure."
  [{:keys [termination] :as exit}]
  (or (get error-type->event (exit-error-type exit))
      (when (undeliberate-kill? exit) :error)
      (get termination->event (keywordish termination))
      :error))

(defn failure?
  "True when `exit` announces a failed run. Pure."
  [exit]
  (contains? failure-events (exit-event exit)))

(defn exit-data
  "The contract :data of `exit`'s terminal shout. `exit` is
   {:termination :error/type :error :killed-by :cause + routing-keys
    + delivery-keys} (all optional). A failure's type rides twice:
   :error/type, and :error-type for the JSON hop (clojure.data.json writes
   :error/type as \"type\"). A failure's :cause (the error map it died on)
   is projected by cause-data. A :completed exit keeps its delivery-scope
   (:evidence, :suspect): only a completion can be a silent non-delivery.
   Pure; nil values are dropped."
  [exit]
  (let [event  (exit-event exit)
        fail?  (contains? failure-events event)
        etype  (exit-error-type exit)
        killed (when (aborted? exit) (killer exit))]
    (cond-> (into {:termination (or (keywordish (:termination exit)) :completed)}
                  (routing-scope exit))
      (= :completed event)
      (merge (delivery-scope exit))
      (and (= :parked event) (some? (:awaiter-id exit)))
      (assoc :awaiter-id (:awaiter-id exit))
      (and (= :parked event) (some? (:ling-id exit)))
      (assoc :ling-id (str (:ling-id exit)))
      (and fail? (:cause exit))
      (merge (cause-data (:cause exit)))
      (and etype fail?)
      (assoc :error/type etype :error-type etype)
      (and fail? (some? (:error exit)))
      (assoc :error (short-error (:error exit)))
      (and fail? (nil? (:error exit)) killed)
      (assoc :error (str "Killed by " (name killed)))
      killed
      (assoc :killed-by killed))))

(defn exit-signal
  "`exit` as {:event-type kw :data map}: the one terminal shout it deserves.
   Pure."
  [exit]
  {:event-type (exit-event exit)
   :data       (exit-data exit)})

;; =============================================================================
;; Contracts
;; =============================================================================

(def Termination (into [:enum] (keys termination->event)))
(def TerminalEvent (into [:enum] terminal-events))
(def Keywordish [:maybe [:or :keyword :string]])

(def Exit
  "A LingExit as the loop and the adapters hand it over (open: extra keys ride)."
  [:map
   [:termination {:optional true} [:maybe [:or Termination :keyword :string]]]
   [:error/type {:optional true} Keywordish]
   [:killed-by {:optional true} Keywordish]
   [:error {:optional true} :any]
   [:cause {:optional true} :any]
   ;; A parked run (the park tool) names its wait and its ling.
   [:awaiter-id {:optional true} [:maybe :string]]
   [:ling-id {:optional true} :any]])

(def ExitData
  [:map [:termination :keyword]
   [:error/type {:optional true} :keyword]
   [:error-type {:optional true} :keyword]
   [:error {:optional true} [:string {:max 500}]]
   [:killed-by {:optional true} :keyword]
   ;; Only a :parked exit carries these.
   [:awaiter-id {:optional true} :string]
   [:ling-id {:optional true} :string]])

(def ^:private AnyMap [:maybe [:map-of :keyword :any]])

(m/=> delivery-scope [:=> [:cat AnyMap] [:map-of (into [:enum] delivery-keys) some?]])
(m/=> routing-scope [:=> [:cat AnyMap] [:map-of (into [:enum] routing-keys) some?]])
(m/=> exit-scope [:=> [:cat AnyMap] [:map-of (into [:enum] exit-keys) some?]])
(m/=> short-error [:=> [:cat :any] [:maybe [:string {:max 500}]]])
(m/=> cause-data
  [:=> [:cat :any]
   [:map [:cause {:optional true}
          [:map [:error {:optional true} :any] [:message {:optional true} [:string {:max 500}]]]]]])
(m/=> result->termination [:=> [:cat AnyMap] Termination])
(m/=> known-error-type [:=> [:cat :any] [:maybe [:and :keyword [:not= :unknown]]]])
(m/=> deliberate-kill? [:=> [:cat Exit] :boolean])
(m/=> undeliberate-kill? [:=> [:cat Exit] :boolean])
(m/=> exit-event [:=> [:cat Exit] TerminalEvent])
(m/=> failure? [:=> [:cat Exit] :boolean])
(m/=> exit-data [:=> [:cat Exit] ExitData])
(m/=> exit-signal [:=> [:cat Exit] [:map {:closed true} [:event-type TerminalEvent] [:data ExitData]]])
