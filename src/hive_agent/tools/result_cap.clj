(ns hive-agent.tools.result-cap
  "A ceiling on the text one tool result puts into a ling's history.

   Every tool result is replayed on every later turn, so one oversized result
   (a bash `cat` of a log, a read_file of a generated file, a delegated tool
   that answers megabytes) grows every request after it. Past the provider's
   request limit the request is refused on every retry and on every resume of
   that history. The cap keeps the head of the result and says how much was
   cut and how to read the rest."
  (:require [malli.core :as m]))

(def default-max-chars
  "Characters one tool result may keep in history (about 25k tokens).
   Env HIVE_AGENT_TOOL_RESULT_MAX_CHARS overrides it."
  100000)

(defn max-chars
  "The configured ceiling: the env override when it parses to a positive
   number, else default-max-chars."
  []
  (or (some-> (System/getenv "HIVE_AGENT_TOOL_RESULT_MAX_CHARS") parse-long
              (#(when (pos? %) %)))
      default-max-chars))

(defn cap-text
  "S cut to LIMIT characters with a note naming the original size, or S
   unchanged when it fits. Pure."
  [s limit]
  (if (and (string? s) (> (count s) limit))
    (str (subs s 0 limit)
         "\n\n[TRUNCATED: this tool result was " (count s) " characters; only the first "
         limit " are kept in history. Narrow the call (read_file offset/limit, a"
         " tighter grep, head/tail in bash) to see the rest.]")
    s))

(defn cap-message
  "A tool result message {:role \"tool\" :content s ...} with its :content
   capped (cap-text). Other values pass through."
  ([msg] (cap-message msg (max-chars)))
  ([msg limit]
   (if (string? (:content msg))
     (update msg :content cap-text limit)
     msg)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Limit
  "A positive character ceiling."
  [:int {:min 1}])

(def ToolMessage
  "A tool result message as the bridge builds it (open: the bridge rides
   :tool_call_id, :name and friends along). A non-string :content (a
   delegated tool's structured answer) passes through uncapped."
  [:map [:role {:optional true} :string]
   [:content {:optional true} [:or [:maybe :string] [:map-of :keyword :string]]]])

(m/=> max-chars [:=> [:cat] Limit])
(m/=> cap-text [:=> [:cat [:maybe :string] Limit] [:maybe :string]])
(m/=> cap-message [:function
                   [:=> [:cat ToolMessage] ToolMessage]
                   [:=> [:cat ToolMessage Limit] ToolMessage]])
