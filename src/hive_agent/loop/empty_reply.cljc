(ns hive-agent.loop.empty-reply
  "Empty-reply guard: an assistant reply that carries no text and no tool
   calls (nothing, whitespace, or reasoning alone) did no work, so it must
   not end a run as a completion.

   The bb-ling kernel answers such a reply with a short nudge and asks again,
   at most `retries` times in a row (default `default-retries`; 0 ends the
   run on the first empty reply). Still empty after that, the run ends as
   :outcome/empty-reply, announced :error {:termination :empty-reply}, and
   its result names the last tool result the model was answering.

   A text-only reply is NOT empty: it stays the normal way a run completes.

   Nor is a reply the provider cut at the output-token limit (finish_reason
   length / max_tokens, `truncated?`): the model was still working when the
   limit stopped it. Such a reply never counts toward the empty-reply exit.
   The kernel answers it with `continuation` (go on, split large writes), and
   the next call carries the tally's `output-boost` so the provider adapter
   asks for a larger output budget. At most `truncation-retries` cut replies
   in a row are continued; past that the run ends as :outcome/truncated
   (`truncated-result-text`), a limit and not a failure: the history is
   whole, so a resume continues it. The FIRST cut of a run of them
   (`first-truncation?`) is announced once, so the coordinator hears it
   while the run still continues.

   Stratification: L0 vocabulary, L1 calculations. No I/O. bb-clean."
  (:require [clojure.string :as str]
            [hive-agent.loop.repeat-break :as rb]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; L0: Vocabulary
;; =============================================================================

(def default-retries
  "Nudged retries an empty reply gets when nothing configures otherwise."
  2)

(def truncation-retries
  "Continuations a run of output-limit stops gets before the run ends. Each
   one asks for a larger output budget, so this is generous on purpose."
  6)

(def nudge-text
  "What the model is told after an empty reply."
  "Your last reply was empty. Continue the task: call a tool or report.")

(def continuation-text
  "What the model is told after a reply cut off at the output-token limit."
  (str "Your last reply hit the output-token limit and was cut off before it "
       "finished; nothing in it was executed. Continue from where you stopped. "
       "Split large writes: put a big file or edit into several smaller tool "
       "calls (one form or section per call) instead of one huge call, and keep "
       "your reasoning brief."))

(def length-reasons
  "finish_reason values meaning the provider stopped at the output-token
   limit: OpenAI-style length, Anthropic max_tokens, Responses
   max_output_tokens."
  #{"length" "max_tokens" "max_output_tokens"})

(def error-type
  "The :error/type an empty-reply exit announces."
  :empty-reply)

(def preview-max
  "Longest tool-result preview an empty-reply result carries."
  300)

(def empty-tally
  "No empty replies yet, no cut ones, no tool result seen: the fold's seed."
  {:count 0 :truncated 0 :last-tool-result nil})

;; =============================================================================
;; L1: Calculations
;; =============================================================================

(defn length-stop?
  "True when `response`'s finish_reason is an output-limit stop
   (`length-reasons`), whatever else it carries. Pure."
  [response]
  (and (map? response)
       (contains? length-reasons (some-> (:finish_reason response) str))))

(defn truncated?
  "True when `response` carries no error and no tool calls and its
   finish_reason is an output-limit stop (`length-stop?`): the model was cut
   off mid-reply, which is neither an empty reply nor a completion. (The
   provider adapter drops the tool calls of a cut reply before they run,
   since their arguments may be cut too, so a cut reply arrives here without
   them.) Pure."
  [response]
  (and (length-stop? response)
       (nil? (:error response))
       (empty? (:tool_calls response))))

(defn empty-reply?
  "True when `response` did nothing: no error, no tool calls, no text (nil,
   blank, or not a string; reasoning alone does not count), and it was not
   cut off at the output limit (`truncated?`). Pure."
  [response]
  (and (map? response)
       (nil? (:error response))
       (empty? (:tool_calls response))
       (not (truncated? response))
       (let [c (:content response)]
         (or (not (string? c)) (str/blank? c)))))

(defn retries
  "`n` as a retry count: a non-negative integer, else `default-retries`. Pure."
  [n]
  (if (and (integer? n) (not (neg? n))) n default-retries))

(defn- preview
  [s]
  (let [s (str/trim (str s))]
    (if (<= (count s) preview-max) s (str (subs s 0 preview-max) "…"))))

(defn- reasoning-chars
  [response]
  (let [r (:reasoning response)]
    (cond
      (string? r) (count (str/trim r))
      (seq (:reasoning_details response))
      (reduce + (map #(count (str (:text %))) (:reasoning_details response)))
      :else 0)))

(defn reply-shape
  "What an empty `response` still carried: the provider's :finish_reason,
   how many reasoning characters it sent, and its output-token count, each
   only when present. Pure."
  [response]
  (let [n   (reasoning-chars response)
        out (get-in response [:usage :completion_tokens])]
    (cond-> {}
      (some? (:finish_reason response)) (assoc :finish-reason (str (:finish_reason response)))
      (pos? n)                          (assoc :reasoning-chars n)
      (some? out)                       (assoc :output-tokens out))))

(defn stop-reading
  "Plain reading of an empty reply's shape: an output-limit stop, a refusal,
   thinking only, a turn ended with nothing, or no stop reason at all. Pure."
  [{:keys [finish-reason reasoning-chars]}]
  (cond
    (length-reasons finish-reason)                         "output-limit stop"
    (#{"content_filter" "refusal" "safety"} finish-reason) "refusal"
    (and reasoning-chars (pos? reasoning-chars))           "thinking only"
    (nil? finish-reason)                                   "provider sent no stop reason"
    :else                                                  "turn ended with nothing"))

(defn- describe-shape
  [{:keys [finish-reason reasoning-chars output-tokens] :as shape}]
  (str "; last empty reply: finish_reason=" (or finish-reason "none")
       " (" (stop-reading shape) ")"
       ", reasoning " (or reasoning-chars 0) " chars"
       (when (some? output-tokens) (str ", " output-tokens " output tokens"))))

(defn step
  "The tally after `response`. An empty reply counts one more under :count
   and records its shape (reply-shape) as :last-empty; any other reply resets
   :count. A cut reply (`truncated?`) is not empty: it counts one more under
   :truncated and records its shape as :last-empty too, so an exit names it;
   any other reply resets :truncated. A reply that is neither drops
   :last-empty. The preview of the last tool result the response carries
   (repeat-break/tool-results) is kept either way. Pure."
  [tally response]
  (let [last-tool (some-> (last (rb/tool-results response)) :content preview)
        tally     (cond-> tally last-tool (assoc :last-tool-result last-tool))]
    (cond
      (truncated? response)
      (-> tally (assoc :count 0) (update :truncated (fnil inc 0))
          (assoc :last-empty (reply-shape response)))

      (empty-reply? response)
      (-> tally (update :count inc) (assoc :truncated 0)
          (assoc :last-empty (reply-shape response)))

      :else
      (assoc tally :count 0 :truncated 0 :last-empty nil))))

(defn exhausted?
  "True when the tally's empty replies have used up `retries` nudges: the
   (retries + 1)th empty reply in a row ends the run. Pure."
  [retries tally]
  (> (:count tally) retries))

(defn truncation-exhausted?
  "True when the tally has seen more cut replies in a row than
   `truncation-retries` continuations allow. Pure."
  [tally]
  (> (or (:truncated tally) 0) truncation-retries))

(defn output-boost
  "How many replies in a row the tally saw cut at the output limit: the
   :llm/output-boost the next call carries, so the provider adapter asks for
   a larger max_tokens. 0 when the last reply was not cut. Pure."
  [tally]
  (or (:truncated tally) 0))

(defn first-truncation?
  "True when the tally's last reply was the FIRST of a run of replies cut at
   the output limit: the one turn whose cut is announced. Pure."
  [tally]
  (= 1 (or (:truncated tally) 0)))

(defn truncated-result-text
  "The result text of a run that ended on cut replies (`truncation-exhausted?`):
   how many in a row, the last tool result the model was answering, and what
   the last cut reply carried. A limit, not a failure: resumable. Pure."
  [{:keys [truncated last-tool-result last-empty]}]
  (let [n (or truncated 0)]
    (str "[TRUNCATED] the model hit the output-token limit " n
         (if (= 1 n) " time" " times")
         " in a row (each continued with a larger budget); the run is resumable"
         (if last-tool-result
           (str "; last tool result: " last-tool-result)
           "; no tool result yet")
         (when last-empty (describe-shape last-empty)))))

(defn nudge
  "The message the model sees on its next call after an empty reply."
  []
  {:role "user" :content nudge-text})

(defn continuation
  "The message the model sees on its next call after a reply cut off at the
   output-token limit."
  []
  {:role "user" :content continuation-text})

(defn result-text
  "The result text of a run that ended on empty or cut replies: the count,
   the last tool result the model was answering, and what the last such
   reply still carried (finish_reason, reasoning, output tokens) with its
   plain reading. Pure."
  [{:keys [count truncated last-tool-result last-empty]}]
  (let [cut? (pos? (or truncated 0))
        n    (if cut? truncated count)]
    (str "[EMPTY_REPLY] the model sent " n " "
         (if cut? "cut-off" "empty") " "
         (if (= 1 n) "reply" "replies")
         " in a row "
         (if cut?
           "(each stopped at the output-token limit, continued with a larger budget)"
           "(no text, no tool calls)")
         (if last-tool-result
           (str "; last tool result: " last-tool-result)
           "; no tool result yet")
         (when last-empty (describe-shape last-empty)))))

;; =============================================================================
;; Contracts (JVM only: bb reads this file without malli)
;; =============================================================================

#?(:bb nil
   :clj
   (do
     (def FinishReason
       "A provider stop reason, string or keyword as adapters hand it over."
       [:maybe [:or [:enum "stop" "tool_calls" "content_filter" "refusal" "safety"
                     "length" "max_tokens" "max_output_tokens"]
                :string :keyword]])

     (def Response
       "An assistant response as the kernel folds it (open: adapters add keys)."
       [:map
        [:content {:optional true} [:maybe :string]]
        [:tool_calls {:optional true} [:maybe [:sequential [:map-of :keyword :any]]]]
        [:error {:optional true} :any]
        [:finish_reason {:optional true} FinishReason]
        [:reasoning {:optional true} [:maybe :string]]
        [:reasoning_details {:optional true}
         [:maybe [:sequential [:map [:text {:optional true} [:maybe :string]]]]]]
        [:usage {:optional true} [:maybe [:map [:completion_tokens {:optional true} [:maybe :int]]]]]])

     (def Shape
       "What an empty or cut reply still carried (reply-shape)."
       [:map {:closed true}
        [:finish-reason {:optional true} :string]
        [:reasoning-chars {:optional true} pos-int?]
        [:output-tokens {:optional true} :int]])

     (def Tally
       "The empty-reply fold's state."
       [:map
        [:count [:int {:min 0}]]
        [:truncated {:optional true} [:maybe [:int {:min 0}]]]
        [:last-tool-result {:optional true} [:maybe :string]]
        [:last-empty {:optional true} [:maybe Shape]]])

     (def Message [:map {:closed true} [:role [:= "user"]] [:content [:string {:min 1}]]])

     (m/=> length-stop? [:=> [:cat :any] :boolean])
     (m/=> truncated? [:=> [:cat :any] :boolean])
     (m/=> empty-reply? [:=> [:cat :any] :boolean])
     (m/=> retries [:=> [:cat :any] [:int {:min 0}]])
     (m/=> reply-shape [:=> [:cat Response] Shape])
     (m/=> stop-reading [:=> [:cat Shape]
                         [:enum "output-limit stop" "refusal" "thinking only"
                          "provider sent no stop reason" "turn ended with nothing"]])
     (m/=> step [:=> [:cat Tally Response] Tally])
     (m/=> exhausted? [:=> [:cat [:int {:min 0}] Tally] :boolean])
     (def CutTally
       "The part of a tally the output-limit reads look at: only :truncated."
       [:map [:truncated {:optional true} [:maybe [:int {:min 0}]]]])

     (m/=> truncation-exhausted? [:=> [:cat CutTally] :boolean])
     (m/=> output-boost [:=> [:cat CutTally] [:int {:min 0}]])
     (m/=> first-truncation? [:=> [:cat CutTally] :boolean])
     (m/=> truncated-result-text [:=> [:cat Tally]
                                  [:and {:gen/schema :string :gen/fmap #(str "[TRUNCATED] " %)}
                                   :string [:fn #(str/starts-with? % "[TRUNCATED] ")]]])
     (m/=> nudge [:=> [:cat] Message])
     (m/=> continuation [:=> [:cat] Message])
     (m/=> result-text [:=> [:cat Tally]
                        [:and {:gen/schema :string :gen/fmap #(str "[EMPTY_REPLY] " %)}
                         :string [:fn #(str/starts-with? % "[EMPTY_REPLY] ")]]])))
