;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.entry
  "What a transcript entry records about a ling's THOUGHTS and BEHAVIOUR.
   Pure: no I/O, no clock, no store.

   Before this namespace a persisted entry kept role, content (10k), cost and
   the tool-call names with raw arguments. Three things were lost:

     - the reasoning a provider returned (Anthropic thinking, OpenAI/Codex
       reasoning summaries, OpenAI-compatible reasoning_content), although the
       wire codecs already normalise it onto the assistant message as
       :reasoning / :reasoning_details (hive-agent.llm.reasoning)
     - which call a tool-result row answers: no call id, no tool name, no
       ok/error, no duration
     - any protection for secrets passed as tool arguments

   Here:
     thinking-of          the readable reasoning text of a message, bounded
     redact-arguments     a tool-call arguments string with secret values masked,
                          bounded
     tool-call-summaries  [{:id :name :arguments}] for a message's tool calls
     tool-result-facts    {:tool-call-id :tool-name :ok? :duration-ms} for a
                          tool-result message, given the calls it may answer
     exchange-entries     the fold a bb-ling turn records: the request messages
                          not yet recorded, then the assistant (or error) turn,
                          each as an entry-recorded payload

   Encrypted reasoning (redacted_thinking, Responses encrypted_content) is
   opaque and never stored; only its readable summary is."
  (:require [clojure.string :as str]))

;; =============================================================================
;; Bounds
;; =============================================================================

(def max-thinking-chars
  "Longest reasoning text kept per entry."
  8000)

(def max-argument-chars
  "Longest tool-call arguments string kept per call."
  2000)

(def failure-prefix
  "How a failed tool result's content begins (the tool bridge's convention,
   shared with hive-agent.loop.repeat-break)."
  "Error:")

(def duration-meta-key
  "Metadata key on a tool-result message holding the call's wall time in ms.
   Stamped by the tool bridge; metadata, so no wire codec ever sends it."
  :tool/duration-ms)

(defn bounded
  "S cut to N chars, with an ellipsis marker when cut. nil stays nil."
  [s n]
  (when (some? s)
    (let [s (str s)]
      (if (<= (count s) n) s (str (subs s 0 n) "…[truncated]")))))

(defn- mget
  "K read as a keyword or a string key."
  [m k]
  (when (map? m)
    (let [v (get m k)] (if (some? v) v (get m (name k))))))

;; =============================================================================
;; Thinking
;; =============================================================================

(defn- detail-text
  "The readable text of one reasoning detail: a reasoning.text block's text,
   an encrypted block's summary. nil when it carries none."
  [d]
  (let [t (or (mget d :text) (mget d :summary))]
    (when-not (str/blank? (str t)) (str t))))

(defn thinking-of
  "The readable reasoning text message M carries, bounded, or nil.
   Reads, in order: an explicit :thinking, :reasoning, :reasoning_content,
   then the readable parts of :reasoning_details."
  [m]
  (let [direct  (some #(let [v (mget m %)] (when-not (str/blank? (str v)) (str v)))
                      [:thinking :reasoning :reasoning_content])
        details (when-not direct
                  (some->> (mget m :reasoning_details)
                           (keep detail-text)
                           seq
                           (str/join "\n\n")))]
    (bounded (or direct details) max-thinking-chars)))

;; =============================================================================
;; Redaction
;; =============================================================================

(def secret-key-pattern
  "Argument keys whose values are never persisted."
  #"(?i)(api[_-]?key|apikey|token|secret|password|passwd|passphrase|authorization|auth[_-]?header|bearer|cookie|private[_-]?key|access[_-]?key|credential)")

(def ^:private json-string-pair
  ;; Possessive quantifiers: a backtracking alternation recurses per char and
  ;; overflows the stack on long values.
  #"\"([^\"\\]*+)\"\s*+:\s*+\"((?:[^\"\\]++|\\.)*+)\"")

(def ^:private secret-shapes
  "Values masked wherever they appear, whatever key holds them."
  [#"sk-[A-Za-z0-9_\-]{16,}"
   #"gh[pousr]_[A-Za-z0-9]{20,}"
   #"(?i)bearer\s+[A-Za-z0-9._\-]{16,}"
   #"-----BEGIN [A-Z ]*PRIVATE KEY-----[\s\S]*?-----END [A-Z ]*PRIVATE KEY-----"])

(defn redact-secrets
  "S with every secret-shaped token masked, anywhere it appears: the same
   masking tool arguments get (a bare sk-.../ghp_.../bearer/PRIVATE KEY
   shape), without the argument-key pass and without the argument bound.
   Applied to every :flow/text and :flow/thinking so a secret a tool printed
   is masked before it reaches a ring, a subscriber or a vessel buffer. nil
   passes through."
  [s]
  (when (some? s)
    (let [s (if (string? s) s (str s))]
      (reduce #(str/replace %1 %2 "<redacted>") s secret-shapes))))

(defn redact-arguments
  "ARGS (a tool call's raw JSON arguments string) with the value of every
   secret-named key masked and secret-shaped tokens masked anywhere, then
   bounded. nil and \"\" pass through."
  [args]
  (when (some? args)
    (let [s      (if (string? args) args (pr-str args))
          keyed  (str/replace s json-string-pair
                              (fn [[whole k _v]]
                                (if (re-find secret-key-pattern k)
                                  (str "\"" k "\":\"<redacted>\"")
                                  whole)))
          shaped (redact-secrets keyed)]
      (bounded shaped max-argument-chars))))

;; =============================================================================
;; Tool calls and their results
;; =============================================================================

(defn tool-call-summaries
  "[{:id :name :arguments}] for the tool calls of message M, arguments
   redacted and bounded."
  [m]
  (mapv (fn [tc]
          (let [f (or (mget tc :function) tc)]
            {:id        (some-> (mget tc :id) str)
             :name      (str (or (mget f :name) "unknown"))
             :arguments (or (redact-arguments (mget f :arguments)) "")}))
        (or (mget m :tool_calls) [])))

(defn calls-by-id
  "{call-id {:name :arguments}} over the assistant messages in MSGS."
  [msgs]
  (into {}
        (comp (mapcat tool-call-summaries)
              (filter :id)
              (map (juxt :id identity)))
        msgs))

(defn tool-ok?
  "False when tool-result content begins with the bridge's failure prefix."
  [content]
  (not (str/starts-with? (str/triml (str content)) failure-prefix)))

(defn tool-result-facts
  "{:tool-call-id :tool-name :ok? :duration-ms} for tool-result message M,
   naming the tool from CALLS (calls-by-id). nil for any other message.
   :duration-ms is read from M's metadata and absent when not stamped."
  [m calls]
  (when-let [id (mget m :tool_call_id)]
    (let [id (str id)
          ms (get (meta m) duration-meta-key)]
      (cond-> {:tool-call-id id
               :tool-name    (or (:name (get calls id)) (mget m :name) "unknown")
               :ok?          (tool-ok? (mget m :content))}
        (number? ms) (assoc :duration-ms (long ms))))))

;; =============================================================================
;; The fold a bb-ling turn records
;; =============================================================================

(defn- content-text [c]
  (cond (string? c)     c
        (sequential? c) (str/join "\n" (keep #(mget % :text) c))
        (nil? c)        ""
        :else           (str c)))

(defn message-entry
  "The entry-recorded payload fields for one history message M. CALLS lets a
   tool result name its tool. Additive over the old {:role :content
   :tool-calls} triple."
  [m calls]
  (let [thinking (thinking-of m)
        facts    (tool-result-facts m calls)]
    (cond-> {:role       (keyword (or (some-> (mget m :role) name) "user"))
             :content    (content-text (mget m :content))
             :tool-calls (vec (or (mget m :tool_calls) []))}
      thinking (assoc :thinking thinking)
      facts    (merge facts))))

(defn exchange-entries
  "The payloads one turn records, in order: the request messages beyond the
   RECORDED high-water mark, then the response (assistant, or a :system row
   naming the error), then RESULTS, the tool result messages of the
   response's own calls, as tool rows. Tool results are named from the calls
   in the whole request and the response. Pure."
  ([msgs recorded response] (exchange-entries msgs recorded response nil))
  ([msgs recorded response results]
   (let [msgs  (vec msgs)
         calls (calls-by-id (conj msgs response))
         fresh (map #(message-entry % calls) (drop recorded msgs))
         last  (if (:error response)
                 {:role       :system
                  :content    (str "LLM error: " (:error response))
                  :tool-calls []}
                 (assoc (message-entry response calls) :role :assistant))]
     (-> (vec fresh)
         (conj last)
         (into (map #(message-entry % calls)) results)))))
