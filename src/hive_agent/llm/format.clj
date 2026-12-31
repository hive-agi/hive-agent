;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.format
  "Pure format adapters between OpenRouter/OpenAI and Anthropic Messages API.

   Internal canonical format is OpenRouter/OpenAI:
     Messages: {:role ... :content ... :tool_calls [...]}
     Tools:    {:type \"function\" :function {:name :parameters}}

   Anthropic wire format:
     Messages: {:role ... :content [{:type \"text\" :text ...}]} with tool_use/tool_result blocks
     Tools:    {:name :description :input_schema}
     System:   separate top-level parameter, not in messages array

   All functions here are pure — no I/O, no state."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.schema :as schema]
            [malli.core :as m]
            [hive-agent.llm.cache :as cache]
            [hive-agent.llm.reasoning :as reasoning]))

;; =============================================================================
;; OpenRouter → Anthropic: Messages
;; =============================================================================

(defn- content->blocks
  "Convert OpenRouter string content to Anthropic content blocks."
  [content]
  (cond
    (string? content) (if (str/blank? content)
                        []
                        [{:type "text" :text content}])
    (sequential? content) content ;; already blocks
    (nil? content) []
    :else [{:type "text" :text (str content)}]))

(defn- tool-call->tool-use-block
  "Convert OpenRouter tool_call to Anthropic tool_use content block."
  [tc]
  (let [function (msg/mget tc :function)
        args     (msg/mget function :arguments)]
    {:type "tool_use"
     :id (msg/mget tc :id)
     :name (msg/mget function :name)
     :input (if (string? args)
              (try (json/read-str args :key-fn keyword)
                   (catch Exception _ {}))
              (or args {}))}))

(defn- convert-assistant-message
  "Convert OpenRouter assistant message to Anthropic format.
   Merges text content and tool_calls into a single content array, with the
   message's Anthropic thinking blocks replayed where the model produced them."
  [m]
  (let [text-blocks (content->blocks (msg/content m))
        tool-blocks (mapv tool-call->tool-use-block (msg/tool-calls m))]
    {:role "assistant"
     :content (reasoning/anthropic-assistant-content m text-blocks tool-blocks)}))

(defn- convert-tool-result-message
  "Convert OpenRouter tool result message to Anthropic tool_result content block.
   Returns a content block, not a full message — caller groups into user message."
  [m]
  (let [c (msg/content m)]
    {:type "tool_result"
     :tool_use_id (msg/tool-call-id m)
     :content (if (string? c)
                c
                (json/write-str c))}))

(defn message-origin
  "Best guess at which producer appended the bad message at `idx` of `msgs`,
   read off its neighbour: a nil entry, a role-less entry trailing a tool
   batch (the tool bridge / piggyback path), or anything else (an injected
   turn: a notice, a dispatch, a seeded history). Pure."
  [msgs idx]
  (let [m    (nth msgs idx nil)
        prev (when (pos? idx) (nth msgs (dec idx) nil))]
    (cond
      (nil? m)                           :origin/nil-entry
      (or (= "tool" (msg/role prev))
          (and (= "assistant" (msg/role prev))
               (seq (msg/tool-calls prev)))) :origin/tool-batch
      :else                              :origin/injected)))

(defn- reject-unroutable-role!
  "Throw on a message whose role the Anthropic wire cannot carry. Forwarding
   it produces an opaque HTTP 400; this fails locally, naming the offender,
   its keys and the producer it most likely came from."
  [msgs idx]
  (let [m      (nth msgs idx nil)
        origin (message-origin msgs idx)]
    (throw (ex-info (str "Message " idx " declares role " (pr-str (msg/mget m :role))
                         " (keys " (pr-str (when (map? m) (vec (keys m))))
                         ", likely origin " (name origin)
                         (when (= :origin/tool-batch origin)
                           ": a tool result without its role")
                         "): the canonical format admits only "
                         (pr-str (sort msg/known-roles)) ".")
                    {:reason      :messages/unroutable-role
                     :index       idx
                     :role        (msg/mget m :role)
                     :keys        (when (map? m) (vec (keys m)))
                     :origin      origin
                     :known-roles msg/known-roles}))))

(defn- conj-wire-message
  "Append a converted message unless its content array is empty — Anthropic
   rejects a message carrying no content blocks."
  [result m]
  (if (seq (:content m))
    (conj result m)
    result))

(defn openrouter->anthropic-messages
  "Convert OpenRouter message array to Anthropic format.

   Returns {:system <string|nil> :messages <vec>} where:
   - system messages are extracted to top-level
   - assistant messages have tool_calls merged into content blocks
   - tool results are grouped into user messages with tool_result blocks
   - consecutive tool results are merged into a single user message
   - messages left with no content blocks are dropped

   Total over key style: every field is read through `hive-agent.llm.message`,
   so a producer emitting string keys converts identically to one emitting
   keyword keys.

   Throws `:messages/unroutable-role` when a message declares a role outside
   `msg/known-roles` (ex-data :origin names the producer it most likely came
   from, see `message-origin`), and `:messages/empty-after-conversion` when a
   non-empty input carries no content at all."
  [messages]
  (let [msgs        (vec messages)
        system-parts (->> msgs
                          (filter #(= "system" (msg/role %)))
                          (map (fn [m]
                                 {:text    (msg/text-of (msg/content m))
                                  :stable? (boolean (or (:cache/stable m)
                                                        (get m "cache/stable")))}))
                          (remove #(str/blank? (:text %)))
                          vec)
        system-text (not-empty (str/join "\n\n" (map :text system-parts)))
        non-system  (vec (remove #(= "system" (msg/role %)) msgs))
        converted
        (loop [i 0, result []]
          (if (>= i (count non-system))
            result
            (let [m (nth non-system i)]
              (case (msg/role m)
                "user"
                (recur (inc i)
                       (conj-wire-message result {:role "user"
                                                  :content (content->blocks (msg/content m))}))

                "assistant"
                (recur (inc i)
                       (conj-wire-message result (convert-assistant-message m)))

                ;; Tool results: collect consecutive tool results into one user message
                "tool"
                (let [run (vec (take-while #(= "tool" (msg/role %)) (subvec non-system i)))]
                  (recur (+ i (count run))
                         (conj-wire-message result {:role "user"
                                                    :content (mapv convert-tool-result-message run)})))

                (reject-unroutable-role! non-system i)))))]
    (when (and (seq non-system) (empty? converted))
      (throw (ex-info "Every message was dropped for empty content, nothing left to send."
                      {:reason :messages/empty-after-conversion
                       :input-count (count msgs)})))
    {:system       system-text
     :system-texts system-parts
     :messages     converted}))

;; Contract — inert data until a scoped malli.instrument enables it. The return
;; schema is the whole point of the seam: `ConversionResult` admits only
;; user/assistant roles and non-empty content vectors, so the two shapes that
;; produced BB-LING-400 are type errors here, not provider errors later.
(m/=> openrouter->anthropic-messages
      [:=> [:cat [:sequential :any]] schema/ConversionResult])

;; =============================================================================
;; Anthropic → OpenRouter: Response
;; =============================================================================

(defn- extract-text-content
  "Extract text from Anthropic content blocks."
  [content-blocks]
  (let [texts (->> content-blocks
                   (filter #(= "text" (:type %)))
                   (map :text))]
    (when (seq texts)
      (str/join "" texts))))

(defn- tool-use-block->tool-call
  "Convert Anthropic tool_use content block to OpenRouter tool_call."
  [{:keys [id name input]}]
  {:id id
   :type "function"
   :function {:name name
              :arguments (if (string? input)
                           input
                           (json/write-str input))}})

(defn anthropic-usage
  "Anthropic usage as OpenAI-shaped usage. `prompt_tokens` is the WHOLE prompt:
   Anthropic's `input_tokens` counts only the part after the last cache
   breakpoint, so the cache write and read counts are added to it and also
   carried through under their own keys."
  [usage]
  (let [in  (long (or (:input_tokens usage) 0))
        out (long (or (:output_tokens usage) 0))
        cw  (long (or (:cache_creation_input_tokens usage) 0))
        cr  (long (or (:cache_read_input_tokens usage) 0))]
    (merge {:prompt_tokens     (+ in cw cr)
            :completion_tokens out
            :total_tokens      (+ in cw cr out)}
           (select-keys usage [:cache_creation_input_tokens :cache_read_input_tokens]))))

(defn anthropic->openrouter-response
  "Convert Anthropic Messages API response to OpenRouter format.

   Input (Anthropic):
     {:content [{:type \"text\" :text \"...\"} {:type \"tool_use\" :id :name :input}]
      :usage {:input_tokens N :output_tokens N}
      :model \"claude-...\"
      :stop_reason \"end_turn\"|\"tool_use\"}

   Output (OpenRouter):
     {:role \"assistant\"
      :content \"text content\"
      :tool_calls [{:id :type :function {:name :arguments}}]
      :usage {:prompt_tokens N :completion_tokens N :total_tokens N}
      :model \"claude-...\"}"
  [{:keys [content usage model stop_reason]}]
  (let [text (extract-text-content content)
        tool-uses (->> content
                       (filter #(= "tool_use" (:type %)))
                       (mapv tool-use-block->tool-call))]
    (cond-> (let [ds    (reasoning/anthropic-content->details content)
                  shown (->> ds (keep :text) (remove str/blank?) (str/join "\n\n"))]
              (cond-> {:role "assistant" :content (or text "")}
                (seq ds)                 (assoc :reasoning_details ds)
                (not (str/blank? shown)) (assoc :reasoning shown)))
      (seq tool-uses)
      (assoc :tool_calls tool-uses)

      usage
      (assoc :usage (anthropic-usage usage) :usage-raw usage)

      model
      (assoc :model model)

      stop_reason
      (assoc :finish_reason (case stop_reason
                              "end_turn" "stop"
                              "tool_use" "tool_calls"
                              "max_tokens" "length"
                              stop_reason)))))

;; =============================================================================
;; OpenRouter → Anthropic: Tools
;; =============================================================================

(defn openrouter->anthropic-tool
  "Convert single OpenRouter tool definition to Anthropic format.

   Input:  {:type \"function\" :function {:name :description :parameters {schema}}}
   Output: {:name :description :input_schema {schema}}"
  [{:keys [function]}]
  {:name (:name function)
   :description (:description function)
   :input_schema (:parameters function)})

(defn openrouter->anthropic-tools
  "Convert vec of OpenRouter tool definitions to Anthropic format.
   When enable-cache? is true, marks the last tool with cache_control —
   tools sit at the front of the prefix, so this is the cheapest breakpoint
   in the request. The 3-arity carries the policy that decides its TTL."
  ([tools] (openrouter->anthropic-tools tools false))
  ([tools enable-cache?] (openrouter->anthropic-tools tools enable-cache? nil))
  ([tools enable-cache? policy]
   (let [converted (mapv openrouter->anthropic-tool tools)]
     (if enable-cache?
       (cache/mark-tools converted policy)
       converted))))

;; =============================================================================
;; Prompt Caching
;; =============================================================================

(defn apply-system-cache
  "Add cache_control to the LAST system prompt text block only.
   Anthropic caches the prefix UP TO a marker, so one breakpoint after the
   final system block caches tools+system whole.

   Facade over `hive-agent.llm.cache/mark-system`; the 2-arity carries the
   policy that decides the marker's TTL."
  ([system-blocks] (apply-system-cache system-blocks nil))
  ([system-blocks policy] (cache/mark-system system-blocks policy)))

(defn apply-message-cache-breakpoints
  "Place rolling cache breakpoints in an Anthropic message array.

   Facade over `hive-agent.llm.cache/mark-messages`. The 1-arity keeps the
   historical budget of 2 message markers (1 system + 1 tools + 2 = the 4
   Anthropic allows); the 3-arity takes the policy and the budget the caller
   computed with `cache/message-budget`."
  ([messages] (apply-message-cache-breakpoints messages nil 2))
  ([messages policy budget] (cache/mark-messages messages policy budget)))

;; =============================================================================
;; Anthropic SSE → OpenRouter Deltas
;; =============================================================================

(defn- stop-reason->finish-reason
  "Anthropic's `stop_reason` as the canonical finish reason. An unlisted one is
   passed through rather than guessed at."
  [stop-reason]
  (case stop-reason
    "end_turn"   "stop"
    "tool_use"   "tool_calls"
    "max_tokens" "length"
    stop-reason))

(defn- content-block-delta
  "A `content_block_delta` event: the text, tool-input JSON, thinking or
   signature fragment the block at `:index` just delivered."
  [{:keys [delta index]}]
  (case (:type delta)
    "text_delta"
    {:role "assistant" :content (:text delta)}

    "input_json_delta"
    {:role "assistant" :_input_json_delta (:partial_json delta)
     :_block_index index}

    "thinking_delta"
    {:role "assistant" :_thinking_delta (or (:thinking delta) "")
     :_block_index index}

    "signature_delta"
    {:role "assistant" :_signature_delta (:signature delta)
     :_block_index index}

    nil))

(defn- message-delta
  "A `message_delta` event: the finish reason, when the reply named one."
  [{:keys [delta]}]
  (cond-> {:role "assistant"}
    (:stop_reason delta)
    (assoc :finish_reason (stop-reason->finish-reason (:stop_reason delta)))))

(defn- content-block-start
  "A `content_block_start` event: opens the block buffer the codec fills from
   the deltas that follow it."
  [{:keys [content_block index]}]
  (case (:type content_block)
    "tool_use"
    {:role "assistant"
     :_tool_use_start {:id (:id content_block) :name (:name content_block)}
     :_block_index index}

    ("thinking" "redacted_thinking")
    {:role "assistant"
     :_thinking_start content_block
     :_block_index index}

    nil))

(def ^:private sse-event-handlers
  "Anthropic SSE event type -> (fn [event-data] -> delta-or-nil). An unlisted
   event type produces no delta: it carries nothing the codec needs."
  {"content_block_delta" content-block-delta
   "message_delta"       message-delta
   "content_block_start" content-block-start})

(defn anthropic-sse-event->delta
  "Convert a single Anthropic SSE event to OpenRouter-format delta.

   Anthropic event types:
     message_start       — {:type :message :usage}
     content_block_start — {:type :content_block :index :content_block}
     content_block_delta — {:type :delta :index :delta}
     content_block_stop  — {:type :index}
     message_delta       — {:type :delta :usage}
     message_stop        — end of stream

   Thinking blocks come back as buffer instructions (`:_thinking_start`,
   `:_thinking_delta`, `:_signature_delta`) the codec assembles into one
   `:reasoning_details` entry at the block's stop.

   Returns delta map or nil (for events that don't produce output)."
  [event-type data]
  (when-let [handle (get sse-event-handlers event-type)]
    (handle data)))
