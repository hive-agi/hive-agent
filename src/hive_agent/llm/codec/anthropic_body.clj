;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.codec.anthropic-body
  "Pure codec for Anthropic Messages API ⇄ OpenRouter canonical format.

   Extracted from `hive-agent.llm.anthropic` so request/response shaping is
   independent of HTTP transport, auth resolution, and the ILLMProvider record.

   Contains:
   - Protocol constants (anthropic-version, beta header tokens)
   - Request body construction (build-system-blocks, build-request-body)
   - Response parsing (parse-response)
   - SSE tool-buffer helpers (buffer-tool-start!, buffer-json-fragment!,
     assemble-tool-call, flush-tool-buffer!)
   - SSE event dispatch (parse-sse-pair, dispatch-delta!, process-sse-line)

   Auth-dependent code (header building, OAuth dispatch) stays in
   `hive-agent.llm.anthropic`."
  (:require [clojure.core.async :as async]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.format :as fmt]
            [hive-dsl.result :refer [rescue-fn]]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.cache :as cache]
            [hive-agent.llm.output-budget :as output-budget]
            [hive-agent.llm.reasoning :as reasoning]))

;; =============================================================================
;; Protocol Constants
;; =============================================================================

(def anthropic-version "2023-06-01")
(def default-max-tokens
  "max_tokens a request carries when its caller sets none: room for hidden
   thinking plus the reply (hive-agent.llm.output-budget/anthropic-first-call-tokens),
   capped by the model's own output limit in build-request-body."
  output-budget/anthropic-first-call-tokens)

;; Beta headers
(def oauth-beta "oauth-2025-04-20")
(def claude-code-beta "claude-code-20250219")
(def prompt-caching-beta "prompt-caching-2024-07-31")

(def claude-code-spoof-prompt
  "You are Claude Code, Anthropic's official CLI for Claude.")

;; =============================================================================
;; Request Body (with prompt caching)
;; =============================================================================

(defn build-system-blocks
  "Build system prompt blocks, optionally with cache markers.

   `system` is either the joined system text or the `:system-texts` parts that
   `openrouter->anthropic-messages` hoisted. A part flagged `:stable?` takes a
   breakpoint of its own, so a reconstructed prompt's byte-identical head is
   READ from cache on the turn the volatile sections behind it are rewritten.

   3-arity: when spoof? is true, prepends the Claude Code identity block.
   4-arity: `policy` decides the marker's TTL (see `hive-agent.llm.cache`)."
  ([system enable-cache?]
   (build-system-blocks system enable-cache? false nil))
  ([system enable-cache? spoof?]
   (build-system-blocks system enable-cache? spoof? nil))
  ([system enable-cache? spoof? policy]
   (let [parts  (->> (cond
                       (string? system)     [{:text system :stable? false}]
                       (sequential? system) (vec system)
                       :else                [])
                     (remove #(str/blank? (:text %)))
                     vec)
         spoof  (when (and spoof? (not= (mapv :text parts) [claude-code-spoof-prompt]))
                  [{:type "text" :text claude-code-spoof-prompt}])
         offset (count spoof)
         blocks (into (vec spoof)
                      (map (fn [p] {:type "text" :text (:text p)}) parts))
         stable (some->> parts
                         (keep-indexed (fn [i p] (when (:stable? p) i)))
                         seq
                         last
                         (+ offset))]
     (when (seq blocks)
       (if enable-cache?
         (cache/mark-system blocks policy stable)
         blocks)))))

(defn build-request-body
  "Build Anthropic Messages API request from OpenRouter-format params.
   Applies prompt caching to system, tools, and message breakpoints.

   Strips the `anthropic/` provider prefix from `:model` if present —
   OpenRouter routes via prefixed ids (`anthropic/claude-opus-4-7`) but the
   Anthropic Messages API expects the bare model id (`claude-opus-4-7`),
   else returns 404. The router routes prefixed ids here via
   `anthropic-model?`, so this is the single seam where the format
   translation happens.

   The message array is passed through `message-integrity/normalize` FIRST,
   so every Anthropic-family provider (anthropic, bedrock, vertex) sends a
   tool-pair-balanced array whatever produced it — compressed context,
   uncompressed history, or a resumed transcript.

   WHERE the cache breakpoints land is `hive-agent.llm.cache`'s decision, not
   this codec's: `:cache-policy` (a partial policy map, or nil for the default)
   picks the TTL of the stable prefix and how many rolling breakpoints the
   conversation gets. The message budget is what the stable prefix left over,
   so the 4-marker ceiling holds by construction rather than by accident.

   :max_tokens never exceeds the model's output limit
   (hive-agent.llm.output-budget/model-cap), and an explicit thinking
   budget is fitted inside it (output-budget/fit-thinking)."
  [{:keys [messages model tools max_tokens temperature top_p stop enable-cache spoof-system? cache-policy reasoning]
    :or {enable-cache true}}]
  (let [{:keys [system system-texts messages]} (fmt/openrouter->anthropic-messages
                                                (mi/normalize messages))
        pol           (cache/policy (if enable-cache cache-policy false))
        system-blocks (build-system-blocks (if (seq system-texts) system-texts system)
                                           enable-cache spoof-system? pol)
        budget        (cache/message-budget pol {:system?        (boolean (seq system-blocks))
                                                 :tools?         (boolean (seq tools))
                                                 :system-markers (cache/marker-count system-blocks)})
        cached-msgs   (cache/mark-messages messages pol budget)
        api-model     (some-> model (str/replace #"^anthropic/" ""))]
    (-> (cond-> (merge {:model api-model
                        :max_tokens (min (long (or max_tokens default-max-tokens))
                                         (long (output-budget/model-cap api-model)))
                        :messages cached-msgs}
                       (reasoning/anthropic-request-config reasoning))
          system-blocks (assoc :system system-blocks)
          (seq tools)   (assoc :tools (fmt/openrouter->anthropic-tools tools enable-cache pol))
          temperature   (assoc :temperature temperature)
          top_p         (assoc :top_p top_p)
          stop          (assoc :stop_sequences (if (sequential? stop) stop [stop])))
        ;; Thinking shares max_tokens with the reply: an explicit budget is
        ;; kept inside it with room left for the visible output.
        output-budget/fit-thinking)))

(defn cache-block-count
  "Count cache_control markers across :system, :tools and :messages of a
   built Anthropic request body. Anthropic rejects more than 4 per request
   (BB-LING-400 root cause). Pure — request-built observability."
  [body]
  (+ (cache/marker-count (:system body))
     (cache/marker-count (:tools body))
     (cache/marker-count (:messages body))))

;; =============================================================================
;; Response Parsing
;; =============================================================================

(defn parse-response
  "Parse Anthropic response body to OpenRouter format."
  [body-str]
  (-> body-str
      (json/read-str :key-fn keyword)
      fmt/anthropic->openrouter-response))

;; =============================================================================
;; SSE Streaming — Tool Buffer Operations
;; =============================================================================

(defn buffer-tool-start!
  "Record a new tool_use block start, and count it for thinking positions."
  [tool-buffers delta]
  (let [{:keys [id name]} (:_tool_use_start delta)]
    (vswap! tool-buffers #(-> %
                              (assoc (:_block_index delta) {:id id :name name :json-parts []})
                              (update ::tool-count (fnil inc 0))))))

(defn buffer-json-fragment!
  "Accumulate a partial JSON fragment for a tool_use block."
  [tool-buffers delta]
  (vswap! tool-buffers update-in [(:_block_index delta) :json-parts]
          conj (:_input_json_delta delta)))

(defn assemble-tool-call
  "Assemble a completed tool_call from buffered fragments. Pure."
  [{:keys [id name json-parts]}]
  {:id id
   :type "function"
   :function {:name name
              :arguments (let [s (str/join "" json-parts)]
                           (if (str/blank? s) "{}" s))}})

(defn buffer-thinking-start!
  "Record a thinking or redacted_thinking block start, at the current count
   of tool_use blocks."
  [tool-buffers delta]
  (vswap! tool-buffers
          (fn [b] (assoc b (:_block_index delta)
                         {:kind :thinking :block (:_thinking_start delta) :text-parts []
                          :position (get b ::tool-count 0)}))))

(defn buffer-thinking-text!
  "Accumulate a thinking_delta for its block."
  [tool-buffers delta]
  (when (get @tool-buffers (:_block_index delta))
    (vswap! tool-buffers update-in [(:_block_index delta) :text-parts]
            conj (:_thinking_delta delta))))

(defn buffer-signature!
  "Record the signature_delta that closes a thinking block."
  [tool-buffers delta]
  (when (get @tool-buffers (:_block_index delta))
    (vswap! tool-buffers assoc-in [(:_block_index delta) :signature]
            (:_signature_delta delta))))

(defn assemble-thinking-detail
  "The reasoning detail of a buffered thinking block. Pure."
  [{:keys [block text-parts signature position]}]
  (reasoning/anthropic-block->detail
    (cond-> block
      (= "thinking" (:type block))
      (assoc :thinking (str (:thinking block) (str/join "" text-parts))
             :signature (or signature (:signature block))))
    position))

(defn flush-tool-buffer!
  "Emit the assembled tool_call, or thinking detail, and remove its buffer."
  [tool-buffers idx ch]
  (when-let [buf (get @tool-buffers idx)]
    (async/>!! ch (if (= :thinking (:kind buf))
                    {:role "assistant" :reasoning_details [(assemble-thinking-detail buf)]}
                    {:role "assistant" :tool_calls [(assemble-tool-call buf)]}))
    (vswap! tool-buffers dissoc idx)))

;; =============================================================================
;; SSE Streaming — Event Dispatch
;; =============================================================================

(defn parse-sse-pair
  "Parse SSE event+data pair. Returns [event-type data-map] or nil."
  [event-type data-line]
  (when (and event-type (str/starts-with? data-line "data: "))
    (let [json-str (subs data-line 6)]
      (when-not (= json-str "[DONE]")
        ((rescue-fn #(vector event-type (json/read-str % :key-fn keyword)))
         json-str)))))

(defn dispatch-delta!
  "Route a parsed SSE delta to the appropriate handler. Thinking text is
   buffered for the block's detail and also streamed as `:reasoning`."
  [delta tool-buffers ch]
  (cond
    (:_tool_use_start delta)   (buffer-tool-start! tool-buffers delta)
    (:_input_json_delta delta) (buffer-json-fragment! tool-buffers delta)
    (:_thinking_start delta)   (buffer-thinking-start! tool-buffers delta)
    (:_signature_delta delta)  (buffer-signature! tool-buffers delta)
    (contains? delta :_thinking_delta)
    (let [text (:_thinking_delta delta)]
      (buffer-thinking-text! tool-buffers delta)
      (when-not (str/blank? text)
        (async/>!! ch {:role "assistant" :reasoning text})))
    delta                      (async/>!! ch delta)))

(defn process-sse-line
  "Classify an SSE line, dispatch effects, return next event type."
  [line current-event tool-buffers ch]
  (cond
    (str/starts-with? line "event: ")
    (subs line 7)

    (str/starts-with? line "data: ")
    (do
      (when-let [[etype data] (parse-sse-pair current-event line)]
        (when-let [delta (fmt/anthropic-sse-event->delta etype data)]
          (dispatch-delta! delta tool-buffers ch))
        (when (= current-event "content_block_stop")
          (flush-tool-buffer! tool-buffers (:index data) ch)))
      nil)

    :else current-event))