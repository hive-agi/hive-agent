;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.hivemind.messaging (hive-mcp): ask!, respond-ask! and
;; their pure builders. hive-mcp keeps delegate shims that pass its host ports.

(ns hive-agent.swarm.hivemind.ask
  "An agent asks the human a question and blocks until it is answered.

   The ask carries the question, optional :context (what the human needs to
   read before answering) and the answer it expects (`answer-kinds`):

     :confirm  a yes/no gate
     :choice   one of the ask's options; typed text is still accepted
     :text     whatever the human types

   The answer is always a string. The asker resumes with it as the result of
   its blocked call. Its spawner and every agent the ask copies (:cc) are
   shouted the same answer, so it reaches their piggyback without anyone
   polling.

   Strata, bottom up:
     pure      entry, announcement, shout and popup-question builders
     ports     host effects, passed in as a map so tests hand stubs and this
               namespace does not compile-depend on hive-mcp or hive-notify:
                 :asks        the pending-asks atom (ask-id -> entry)
                 :broadcast!  (fn [event]) announce to the operator surfaces
                 :shout!      (fn [agent-id event-type data]) a hivemind shout
                 :parent-of   (fn [agent-id]) the asker's spawner, or nil
                 :prompt!     optional (fn [notify-question]) -> {:answer ..}:
                              a native popup (hive-notify's ask-first!)
     boundary  ask!, respond-ask!

   Every surface (Emacs, `ss reply`, the popup) answers through respond-ask!,
   which claims the ask atomically, so they race safely: the first wins."
  (:require [clojure.core.async :refer [>!! chan timeout alt!!]]
            [clojure.string :as str]
            [hive-agent.swarm.kinship :as kinship]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Pure
;; =============================================================================

(def answer-kinds
  "The answers an ask can expect."
  #{:confirm :choice :text})

(def confirm-options
  "What a :confirm ask offers when the asker names no options."
  ["yes" "no"])

(def max-popup-choices
  "The most buttons a popup shows; an ask with more options is asked as text."
  8)

(defn answer-kind
  "Pure: the answer kind an ask expects. A recognised explicit `kind`
   (keyword or string) wins. Otherwise options make it a :choice and no
   options make it :text."
  [kind options]
  (let [k (when (and kind (not (str/blank? (name kind)))) (keyword (name kind)))]
    (cond
      (contains? answer-kinds k) k
      (seq options) :choice
      :else :text)))

(defn ask-options
  "Pure: the options an ask offers for answer kind `kind`. A :confirm with
   no options offers yes/no; a :text ask offers none."
  [kind options]
  (case kind
    :confirm (if (seq options) (vec options) confirm-options)
    :text nil
    (some-> (seq options) vec)))

(defn pending-ask-entry
  "Pure: the pending-asks entry for one ask. Carries who asked, for which
   project and spawner, and when: what a timeout needs to tell the asker's
   reader that the ask went unanswered. :context is what the human reads
   before answering, :expects the answer kind, :cc the other agents told
   the answer."
  [{:keys [agent-id question options response-chan project-id parent-id asked-at
           context expects cc]}]
  (cond-> {:question question
           :options options
           :agent-id agent-id
           :response-chan response-chan
           :asked-at asked-at}
    project-id (assoc :project-id project-id)
    parent-id (assoc :parent-id parent-id)
    (not (str/blank? context)) (assoc :context context)
    expects (assoc :expects expects)
    (seq cc) (assoc :cc (vec (distinct cc)))))

(defn ask-event
  "Pure: the :hivemind-ask announcement for ask `ask-id`. Surfaces read
   :expects to pick an input: a yes/no prompt, a choice list, or a text
   field. :context and :cc are omitted when absent."
  [ask-id entry]
  (merge {:type :hivemind-ask
          :ask-id ask-id
          :agent-id (:agent-id entry)
          :question (:question entry)
          :options (:options entry)
          :timestamp (:asked-at entry)}
         (select-keys entry [:context :expects :cc :project-id :parent-id])))

(defn ask-timeout-shout
  "Pure: the :blocked shout data announcing that ask `ask-id` timed out.
   Status-neutral: by the time this is heard the asker has already resumed
   with the timeout answer, so the shout must not park its slave :blocked.
   -> data for (shout! agent-id :blocked data)"
  [ask-id {:keys [question project-id parent-id asked-at]} timeout-ms]
  (cond-> {:reason :ask-timeout
           :ask-id ask-id
           :message (str "Ask timed out after " timeout-ms "ms with no answer: "
                         question)
           :timeout-ms timeout-ms
           :status-neutral? true}
    asked-at (assoc :asked-at asked-at)
    project-id (assoc :project-id project-id)
    parent-id (assoc :parent-id parent-id)))

(defn answer-reply
  "Pure: what the asker's blocked call receives. :decision is kept beside
   :answer because every existing caller reads :decision."
  [ask-id answer by]
  {:decision answer :answer answer :by by :ask-id ask-id})

(defn answer-shout
  "Pure: the directed :progress shout that tells `recipient` how ask `ask-id`
   was answered. It lands in the recipient's piggyback. An ask that names a
   :headline is quoted by it: its question may be a page of instructions to
   whoever answers.
   -> data for (shout! asker :progress data)"
  [ask-id {:keys [headline agent-id project-id] :as entry} answer by recipient]
  (cond-> {:to recipient
           :message (str agent-id " asked \"" (or headline (:question entry)) "\". " by " answered: " answer)
           :ask-id ask-id
           :question (or headline (:question entry))
           :answer answer
           :by by
           :asked-by agent-id
           :deliberate? true
           :status-neutral? true}
    project-id (assoc :project-id project-id)))

(defn answer-recipients
  "Pure: the agents shouted the answer: the asker's spawner and every agent
   the ask copied, never the asker itself (its blocked call receives it) nor
   the one who answered, `by`."
  ([entry] (answer-recipients entry nil))
  ([{:keys [cc agent-id parent-id]} by]
   (let [knows (into #{} (keep kinship/canonical-id) [agent-id by])]
     (->> (cons parent-id cc)
          (remove nil?)
          (remove (comp knows kinship/canonical-id))
          distinct
          vec))))

(defn- popup-choices
  "[[choice-id label] ...] for `options`, ids :o1 :o2 ... as hive-notify wants."
  [options]
  (vec (map-indexed (fn [i label] [(keyword (str "o" (inc i))) (str label)]) options)))

(defn popup-question
  "Pure: the hive-notify question that puts `entry` in a native popup within
   `timeout-ms`. A :text ask, or a choice with too many options for buttons,
   asks for typed text; the others show one button per option."
  [{:keys [agent-id question context options expects]} timeout-ms]
  (let [buttons? (and (not= :text expects) (seq options)
                      (<= (count options) max-popup-choices))]
    (cond-> {:summary    (str agent-id " asks: " question)
             :timeout-ms timeout-ms}
      (or context (and (seq options) (not buttons?)))
      (assoc :body (str/join "\n\n" (remove str/blank?
                                            [context
                                             (when (and (seq options) (not buttons?))
                                               (str "Suggested: " (str/join " | " options)))])))
      buttons?       (assoc :choices (popup-choices options))
      (not buttons?) (assoc :input :text))))

(defn popup-answer
  "Pure: the ask's answer in a popup's `raw` answer: the label of the chosen
   button, the typed text, or nil for no answer."
  [notify-question raw]
  (cond
    (keyword? raw) (some (fn [[id label]] (when (= id raw) label)) (:choices notify-question))
    (string? raw)  (when-not (str/blank? raw) raw)
    :else          nil))

;; =============================================================================
;; Boundary: effects through the ports
;; =============================================================================

(defn- best-effort!
  "Run `f` with `args`; a failure is logged, never thrown. An ask must not
   turn a missing surface into an exception."
  [what f & args]
  (when f
    (try (apply f args)
         (catch Exception e
           (log/debug "Hivemind ask" what "failed (non-fatal):" (.getMessage e))
           nil))))

(declare respond-ask!)

(defn- popup!
  "Put the ask in a native popup and answer it with what the human gave.
   Runs on its own thread; when another surface answers first, respond-ask!
   finds the ask claimed and this does nothing."
  [{:keys [prompt!] :as ports} ask-id entry timeout-ms]
  (let [q (popup-question entry timeout-ms)]
    (when-let [answer (popup-answer q (:answer (best-effort! "popup" prompt! q)))]
      (respond-ask! ports ask-id answer :by "human"))))

(defn ask!
  "Ask the human `question`, blocking until an answer or `timeout-ms`.

   Opts: :timeout-ms (default 300000), :project-id, :parent-id (resolved
   through the :parent-of port when absent), :context, :expects (see
   `answer-kinds`), :cc (agent ids also told the answer).

   With a :prompt! port the ask also pops up natively, alongside the
   :hivemind-ask announcement.

   Returns {:decision :answer :by :ask-id}, or {:timeout true :ask-id}. On
   timeout the asker is shouted :blocked {:reason :ask-timeout ...} before
   the entry is dropped, so an agent that stalled waiting leaves a trace."
  [{:keys [asks broadcast! shout! parent-of prompt!] :as ports} agent-id question options
   & {:keys [timeout-ms project-id parent-id context expects cc]
      :or {timeout-ms 300000}}]
  (let [ask-id (str (random-uuid))
        response-chan (chan 1)
        kind (answer-kind expects options)
        entry (pending-ask-entry {:agent-id agent-id
                                  :question question
                                  :options (ask-options kind options)
                                  :response-chan response-chan
                                  :project-id project-id
                                  :parent-id (or parent-id
                                                 (best-effort! "parent lookup" parent-of agent-id))
                                  :asked-at (System/currentTimeMillis)
                                  :context context
                                  :expects kind
                                  :cc cc})]
    (swap! asks assoc ask-id entry)
    (best-effort! "broadcast" broadcast! (ask-event ask-id entry))
    (let [popup (when prompt! (future (popup! ports ask-id entry timeout-ms)))]
      (try
        (log/info "Hivemind ask:" agent-id kind question)
        (let [result (alt!!
                       response-chan ([v] v)
                       (timeout timeout-ms) {:timeout true :ask-id ask-id})]
          (when (:timeout result)
            (best-effort! "timeout shout" shout! agent-id :blocked
                          (ask-timeout-shout ask-id entry timeout-ms)))
          result)
        (finally
          (swap! asks dissoc ask-id)
          (when popup (future-cancel popup)))))))

(defn respond-ask!
  "Answer pending ask `ask-id` with `answer`, any string: one of its options,
   yes/no, or text the human typed. The first answer wins: the entry is
   claimed atomically, so a second answer (Emacs, `ss reply` and the popup
   racing) returns false instead of blocking on a full channel. The asker's
   spawner and every agent the ask copied are shouted the answer, unless one
   of them is `by`, who gave it. Returns true when the ask was pending."
  [{:keys [asks shout!]} ask-id answer & {:keys [by] :or {by "human"}}]
  (let [[before _] (swap-vals! asks dissoc ask-id)]
    (if-let [{:keys [response-chan agent-id] :as entry} (get before ask-id)]
      (do
        (>!! response-chan (answer-reply ask-id answer by))
        (doseq [recipient (answer-recipients entry by)]
          (best-effort! "answer shout" shout! agent-id :progress
                        (answer-shout ask-id entry answer by recipient)))
        (log/info "Hivemind response:" ask-id answer)
        true)
      (do
        (log/warn "No pending ask for id:" ask-id)
        false))))
