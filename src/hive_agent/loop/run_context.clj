;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.run-context
  "How full a run's context is: its size in tokens, the window of its model and
   the share of the one in the other.

   The size is what the provider counted for the last answered request, cached
   tokens included, plus an estimate of what was added since. The count is on
   the recorded answer itself (hive-agent.loop.chat-point/with-prompt-tokens),
   so a run that ended says it as well as one that works. The window comes from
   resources/hive_agent/models/windows.edn.

   Whatever is not known is nil here and \"unknown\" on the wire. It is never
   guessed, and nothing is refused because of it."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.compress.mask :as mask]
            [hive-agent.llm.output-budget :as output-budget]
            [hive-agent.loop.chat-point :as cp]
            [malli.core :as m]
            [hive-agent.llm.message :as msg])
  (:import [java.util Locale]))

;; =============================================================================
;; L1: pure
;; =============================================================================

(defn- added-tokens
  "Estimated tokens of MESSAGES no provider has counted yet. `mask` takes four
   characters for a token; current Claude models take 2.5 (their models
   overview), and an estimate that is too small lets a run die."
  [messages]
  (quot (* 8 (long (mask/messages-tokens messages))) 5))

(defn size
  "Tokens a request with MESSAGES holds, or nil when no answer among them was
   counted."
  [messages]
  (let [[added counted] (split-with (complement cp/prompt-tokens) (rseq (vec messages)))]
    (when-let [answer (first counted)]
      (+ (long (cp/prompt-tokens answer))
         (long (added-tokens (cons answer added)))))))

(def ^:private windows
  (delay (some-> (io/resource "hive_agent/models/windows.edn") slurp edn/read-string)))

(defn- bare-id [model]
  (some-> (output-budget/bare-model model) (str/replace #"-\d{8}$" "")))

(defn window
  "The window of the :model that :provider serves, or nil when it is not in the
   table. Without a provider, the one its providers agree on."
  [{:keys [model provider]}]
  (let [serves? (fn [{:keys [providers]}]
                  (or (nil? provider) (contains? providers (keyword provider))))
        found   (into #{} (comp (filter serves?) (keep #(get (:models %) (bare-id model)))) @windows)]
    (when (= 1 (count found)) (first found))))

(defn fullness
  "{:size :window :share} of a request of SIZE tokens to TARGET {:model
   :provider}; each nil when not known."
  [target size]
  (let [w (window target)]
    {:size size :window w :share (when (and size w) (/ (double size) (long w)))}))

(defn ->wire
  "A `fullness` as JSON says it."
  [{:keys [size window share]}]
  {"size"   (or size "unknown")
   "window" (or window "unknown")
   "share"  (if share (/ (Math/floor (* 100.0 (double share))) 100.0) "unknown")})

(defn- at-least? [{:keys [share]} limit]
  (boolean (and share (>= (double share) (double limit)))))

(defn- in-words [{:keys [size window]}]
  (String/format Locale/ROOT "%,d of %,d tokens (%d%%)"
                 (to-array [(long size) (long window) (quot (* 100 (long size)) (long window))])))

;; =============================================================================
;; L1: what the ling hears
;; =============================================================================

(def notice-share
  "The share of its window at which a ling is told to write down its state."
  0.7)

(def ^:private notice-mark "[CONTEXT]")

(defn- told? [message]
  (and (= "user" (msg/role message))
       (str/starts-with? (msg/text-of (msg/content message)) notice-mark)))

(def handover-share
  "At or above this share a normal request becomes a final report."
  0.85)

(defn level
  "Classify a measured fullness; an unknown measurement is not a limit."
  [{:keys [share] :as full}]
  (cond
    (nil? share) :unknown
    (at-least? full handover-share) :handover
    (at-least? full notice-share) :warn
    :else :ok))

(def report-tokens
  "Maximum requested output for the context report; leave this much room."
  2048)

(def wrap-up-notice
  (str "[CONTEXT_BUDGET] The context lease is exhausted. This is your FINAL turn; "
       "tool calls will not run. Report the worktree, the commits and uncommitted work, "
       "what you actually verified, and the exact next step for a fresh ling. "
       "Some newly added content may have been omitted from this request; "
       "do not claim to have seen it."))

(def omitted-text
  "What takes the place of a message's content in a shortened handover wire."
  "[Omitted to fit the context handover]")

(defn- omit-content
  "MESSAGE with its content replaced, when it is a tool result or user text;
   an assistant message with its tool calls is kept exactly."
  [message]
  (if (contains? #{"tool" "user"} (msg/role message))
    (-> (dissoc message "content" :content)
        (assoc :content omitted-text))
    message))

(defn- omit-added-content
  "Shrink the unsent suffix without changing the assistant's tool calls or
   removing the matching tool-result envelopes. The recording is untouched."
  [history]
  (let [history (vec history)
        added (take-while (complement cp/prompt-tokens) (rseq history))
        cut (- (count history) (count added))]
    (into (subvec history 0 cut)
          (map omit-content)
          (reverse added))))

(defn handover-request
  "Plan a final report when HISTORY is at the handover bound. The original
   history plus the notice is recorded; the wire history alone may omit
   content added since the last counted answer. If even that will not fit,
   :send is nil, and the caller hands over without a model request."
  [target history]
  (when (= :handover (level (fullness target (size history))))
    (let [history (vec history)
          notice (cp/user-message wrap-up-notice)
          recorded (conj history notice)
          fits? #(<= (+ (size %) report-tokens) (window target))]
      {:recorded recorded
       :send (if (fits? recorded)
               recorded
               (let [shortened (conj (omit-added-content history) notice)]
                 (when (fits? shortened) shortened)))})))

(def unknown-mark "[CONTEXT_WINDOW]")

(defn- told-unknown? [message]
  (and (= "user" (msg/role message))
       (str/starts-with? (msg/text-of (msg/content message)) unknown-mark)))

(def unknown-window-notice
  "What a ling is told once when its model's window is not known, so its
   context fullness can never be measured. The history is the memory of it."
  (str unknown-mark " The context window of this run's model is not known here, so"
       " this run cannot say how full its context is; a run whose context fills dies"
       " without warning. Keep tool output small and write down your state on the card"
       " as you go. You are told this once."))

(defn- ends-in-tool-result?
  "True when HISTORY's last message is a tool result, where every other notice
   of the loop goes; a first call ending in the task message is left alone."
  [history]
  (and (seq history) (= "tool" (msg/role (peek (vec history))))))

(defn with-notice
  "HISTORY, about to be sent to TARGET, with the one notice that the run gets
   at its state: a warning when it is close to its window, and one line when
   the window itself is not known, said only on a call whose history ends in
   a tool result so a fresh run's first task message is never followed by a
   second user message. The history is the memory of it, so a resumed run is
   not told again."
  [target history]
  (let [full (fullness target (size history))
        lvl  (level full)]
    (cond
      (and (= :unknown lvl) (nil? (:window full))
           (ends-in-tool-result? history)
           (not-any? told-unknown? history))
      (conj (vec history) (cp/user-message unknown-window-notice))

      (and (= :warn lvl) (not-any? told? history))
      (conj (vec history)
            (cp/user-message
             (str notice-mark " This run holds " (in-words full) " of what its model can read, and a run"
                  " that gets close to the end is not resumed after a park. Commit ready work now,"
                  " keep tool output small, and write down your state on the card now"
                  " (what is done, what is open, the next step) in the workspace of your card, then"
                  " finish and report, or hand the rest over to a fresh ling with the same card."
                  " You are told this once.")))

      :else history)))

;; =============================================================================
;; L2: over the chat-point store
;; =============================================================================

(defn- counted-messages
  "The messages of run RUN-ID up to AT, back to a counted answer: ancestors are
   read only as far as they are needed."
  [store run-id at]
  (let [runs (cp/ancestry store run-id)
        cuts (cons at (map #(select-keys (:run/parent %) [:seq]) runs))]
    (reduce (fn [later [run cut]]
              (let [messages (into (mapv :message (cp/cut (cp/run-messages store (:run/id run)) cut)) later)]
                (if (some cp/prompt-tokens messages) (reduced messages) messages)))
            []
            (map vector runs cuts))))

(defn of-run
  "How full the recorded run RUN-ID is: {:run-id :model :size :window :share},
   nil for what is not known. nil for a run the store does not hold. What a list
   of parked runs can show beside each (`->wire`)."
  ([run-id]
   (of-run ((requiring-resolve 'hive-agent.config/resolve-chat-point-store)) run-id))
  ([store run-id]
   (when-let [run (cp/get-run store run-id)]
     (let [target (select-keys (:run/meta run) [:model :provider])]
       (merge {:run-id run-id :model (:model target)}
              (fullness target (size (counted-messages store run-id nil))))))))

(defn refuse-full!
  "Throw when the run that RESUME {:run-id :at :prompt} names fills LIMIT (a
   share) or more of the window of TARGET {:model :provider}, the model it would
   go on with; without one, the model it ran on. The refusal is final: the same
   resume can only be refused again. A size or a window that is not known, and
   an unknown run, which the resume itself refuses, pass."
  [store {:keys [run-id at prompt]} target limit]
  (when-let [{meta :run/meta} (cp/get-run store run-id)]
    (let [target   (if (:model target) target (select-keys meta [:model :provider]))
          messages (cond-> (counted-messages store run-id at)
                     (not (str/blank? (str prompt))) (conj (cp/user-message prompt)))
          full     (fullness target (size messages))
          card     (:kanban-task-id meta)]
      (when (at-least? full limit)
        (throw (ex-info
                (str "Run " run-id " is too full to be resumed: it holds " (in-words full) " of what "
                     (:model target) " can read, and the limit for a resume is "
                     (Math/round (* 100.0 (double limit))) "%. Start a fresh ling with the same card"
                     (when card (str " (" card ")")) " and its workspace instead; trying again cannot help.")
                (merge {:error :run-context/full :final? true :retryable? false
                        :run-id run-id :model (:model target) :limit limit}
                       (when card {:kanban-task-id card})
                       full))))))
  nil)

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> level [:=> [:cat :map] [:enum :unknown :ok :warn :handover]])

(m/=> omit-added-content [:=> [:cat [:vector :map]] [:vector :map]])

(m/=> handover-request [:=> [:cat :map [:sequential :map]] [:maybe [:map [:recorded [:vector :map]] [:send [:maybe [:vector :map]]]]]])

(def Tokens [:int {:min 0 :max 1000000000}])

(def Target
  [:map
   [:model {:optional true} [:maybe [:or :string :keyword]]]
   [:provider {:optional true} [:maybe [:or :string :keyword]]]])

(def Fullness
  [:map [:size [:maybe Tokens]] [:window [:maybe pos-int?]] [:share [:maybe number?]]])

(def Share [:and number? [:fn #(< 0 % 1.0000001)]])

(m/=> size [:=> [:cat [:maybe [:sequential :map]]] [:maybe Tokens]])
(m/=> window [:=> [:cat Target] [:maybe pos-int?]])
(m/=> fullness [:=> [:cat Target [:maybe Tokens]] Fullness])
(m/=> ->wire [:=> [:cat Fullness] [:map-of :string :any]])
(m/=> with-notice [:=> [:cat Target [:sequential :map]] [:sequential :map]])
(m/=> of-run [:function
              [:=> [:cat :string] [:maybe Fullness]]
              [:=> [:cat :any :string] [:maybe Fullness]]])
(m/=> refuse-full! [:=> [:cat :any [:map [:run-id :string]] Target Share] :nil])
