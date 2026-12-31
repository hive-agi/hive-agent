;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.codec.responses
  "Pure codec between the canonical (OpenRouter-format) chat shape and the
   OpenAI Responses API as the ChatGPT Codex backend speaks it.

   Request: `build-body`. Stream: `step` folds one parsed SSE event into a
   state and returns the canonical deltas it produced; `accumulate` folds
   deltas into one assistant message."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.reasoning :as reasoning]))

(defmethod reasoning/effort-projection :responses
  [_wire _model level]
  (when (some? level)
    {:effort (reasoning/clamp-effort [:low :medium :high :xhigh :max :ultra] level)}))

(def responses-lite-models
  "Codex models served only in the Responses Lite shape."
  #{"gpt-5.6-sol" "gpt-5.6-terra" "gpt-5.6-luna" "gpt-6-astra"})

(defn lite? [model]
  (contains? responses-lite-models (str/lower-case (str model))))

;; =============================================================================
;; Request
;; =============================================================================

(defn- tool-call->item [tc]
  {:type      "function_call"
   :call_id   (msg/mget tc :id)
   :name      (msg/mget (msg/mget tc :function) :name)
   :arguments (let [a (msg/mget (msg/mget tc :function) :arguments)]
                (cond (string? a) a (nil? a) "{}" :else (json/write-str a)))})

(defn- image-url-of
  "The URL of an image_url content BLOCK, whether given as a string or as {:url ...}."
  [block]
  (let [u (msg/mget block :image_url)]
    (if (string? u) u (msg/mget u :url))))

(defn user-content
  "Responses input parts for user CONTENT: its text as one input_text part, then
   one input_image part per image_url block, in order."
  [content]
  (into [{:type "input_text" :text (msg/text-of content)}]
        (comp (filter #(= "image_url" (msg/mget % :type)))
              (keep image-url-of)
              (map (fn [url] {:type "input_image" :image_url url})))
        (when (sequential? content) content)))

(defn message->items
  "Input items for one canonical message. System messages yield none: they
   become the request's instructions."
  [m]
  (let [role (msg/role m)
        text (msg/text-of (msg/content m))]
    (case role
      "system" []
      "tool"   [{:type "function_call_output"
                 :call_id (msg/tool-call-id m)
                 :output text}]
      "assistant" (cond-> (reasoning/responses-input-items m)
                    (not (str/blank? text))
                    (conj {:type "message" :role "assistant"
                           :content [{:type "output_text" :text text}]})
                    true
                    (into (map tool-call->item (msg/tool-calls m))))
      [{:type "message" :role "user"
        :content (user-content (msg/content m))}])))

(defn instructions
  "System message text, joined."
  [messages]
  (->> messages
       (filter #(= "system" (msg/role %)))
       (map (comp msg/text-of msg/content))
       (remove str/blank?)
       (str/join "\n\n")))

(defn tool->function
  "A canonical tool definition as a Responses function tool. `:strict` is
   sent explicitly, false unless the definition says otherwise: in strict
   mode every property is required and no undeclared key is admitted."
  [t]
  (let [f      (or (msg/mget t :function) t)
        strict (msg/mget f :strict)]
    {:type        "function"
     :name        (msg/mget f :name)
     :description (or (msg/mget f :description) "")
     :parameters  (or (msg/mget f :parameters) {:type "object" :properties {}})
     :strict      (true? strict)}))

(defn- lite-body
  "BODY projected into the Responses Lite shape: instructions and tools move
   into developer input items, parallel tool calls off."
  [body]
  (let [instr (:instructions body)]
    (-> body
        (dissoc :instructions :tools)
        (assoc :input (cond-> [{:type "additional_tools" :role "developer"
                                :tools (vec (:tools body))}]
                        (not (str/blank? instr))
                        (conj {:type "message" :role "developer"
                               :content [{:type "input_text" :text instr}]})
                        true (into (:input body)))
               :parallel_tool_calls false
               :reasoning (assoc (or (:reasoning body) {}) :context "all_turns")))))

(defn build-body
  "Responses request body for canonical PARAMS (:model :messages :tools, and
   :reasoning {:effort :summary})."
  [{:keys [model messages tools] :as params} {:keys [cache-key]}]
  (let [body (cond-> (merge {:model       model
                             :input       (vec (mapcat message->items messages))
                             :instructions (instructions messages)
                             :tools       (mapv tool->function tools)
                             :tool_choice "auto"
                             :parallel_tool_calls false
                             :store       false
                             :stream      true}
                            (reasoning/responses-request-config (:reasoning params)))
               cache-key (assoc :prompt_cache_key cache-key))]
    (if (lite? model) (lite-body body) body)))

;; =============================================================================
;; Stream
;; =============================================================================

(def initial-state {:calls {} :emitted #{} :tool-calls? false})

(defn parse-data-line
  "Parsed JSON of an SSE `data:` line, or nil."
  [line]
  (when (str/starts-with? line "data: ")
    (let [s (subs line 6)]
      (when-not (= "[DONE]" (str/trim s))
        (try (json/read-str s :key-fn keyword) (catch Exception _ nil))))))

(defn- call-delta [{:keys [id name arguments]}]
  {:role "assistant"
   :tool_calls [{:id id :type "function"
                 :function {:name name
                            :arguments (if (str/blank? arguments) "{}" arguments)}}]})

(defn- emit-call [state item-id call]
  (if (contains? (:emitted state) (:id call))
    [state []]
    [(-> state
         (update :emitted conj (:id call))
         (assoc :tool-calls? true)
         (update :calls dissoc item-id))
     [(call-delta call)]]))

(defn- usage [response]
  (when-let [u (:usage response)]
    (let [cached (get-in u [:input_tokens_details :cached_tokens])]
      (cond-> {:prompt_tokens     (:input_tokens u)
               :completion_tokens (:output_tokens u)
               :total_tokens      (or (:total_tokens u)
                                      (+ (or (:input_tokens u) 0) (or (:output_tokens u) 0)))}
        cached (assoc :prompt_tokens_details {:cached_tokens cached})))))

(defn- emit-reasoning
  "The detail delta for a completed reasoning ITEM, once per item id."
  [state item]
  (if (contains? (:emitted state) (:id item))
    [state []]
    [(update state :emitted conj (:id item))
     [{:role "assistant" :reasoning_details [(reasoning/responses-item->detail item)]}]]))

(defn- item->deltas
  "Deltas for one output ITEM: a function_call or a reasoning item emits, and
   anything else is inert. ARGUMENTS is the function call's arguments to carry."
  [state item arguments]
  (case (:type item)
    "function_call" (emit-call state (:id item)
                               {:id (:call_id item) :name (:name item)
                                :arguments arguments})
    "reasoning"     (emit-reasoning state item)
    [state []]))

;; =============================================================================
;; Stream event handlers — one per event type, dispatched by `step`
;; =============================================================================

(defn- text-delta [state event]
  [state [{:role "assistant" :content (:delta event)}]])

(defn- reasoning-delta [state event]
  [state [{:role "assistant" :reasoning (:delta event)}]])

(defn- reasoning-part-done
  "A finished reasoning summary part is separated from the next by a blank line."
  [state _event]
  [state [{:role "assistant" :reasoning "\n\n"}]])

(defn- output-item-added
  "Announce an output item, opening the call slot its argument fragments
   stream into when it is a function call."
  [state event]
  (let [item (:item event)]
    (if (= "function_call" (:type item))
      [(assoc-in state [:calls (:id item)]
                 {:id (:call_id item) :name (:name item) :arguments (or (:arguments item) "")})
       []]
      [state []])))

(defn- call-arguments-delta
  "Append one streamed argument fragment to the call `output-item-added`
   opened, when that call is still open."
  [state event]
  [(if (get-in state [:calls (:item_id event)])
     (update-in state [:calls (:item_id event) :arguments] str (:delta event))
     state)
   []])

(defn- output-item-done
  "A finished output item: a function call carries the fragments streamed so
   far when the item itself names no arguments."
  [state event]
  (let [item (:item event)]
    (item->deltas state item
                  (or (:arguments item)
                      (get-in state [:calls (:id item) :arguments])))))

(defn- response-completed
  "The terminal event of a completed reply: fold the response's output items,
   then close the stream with a finish_reason and the usage it reports."
  [state event]
  (let [response (:response event)
        [state' item-deltas]
        (reduce (fn [[s ds] item]
                  (let [[s' d] (item->deltas s item (:arguments item))]
                    [s' (into ds d)]))
                [state []]
                (:output response))]
    [(assoc state' :done? true)
     (conj item-deltas
           (cond-> {:role "assistant"
                    :finish_reason (if (:tool-calls? state') "tool_calls" "stop")}
             (usage response) (assoc :usage (usage response) :usage-raw (:usage response))))]))

(defn- response-failed
  "A terminal event that did not complete: the stream closes naming the
   failure, and the usage the provider still reports."
  [state event]
  (let [response (:response event)]
    [(assoc state :done? true)
     [(cond-> {:error (or (get-in response [:error :message])
                          (get-in response [:incomplete_details :reason])
                          (:message event)
                          (:type event))}
        (usage response) (assoc :usage (usage response) :usage-raw (:usage response)))]]))

(def ^:private event-handlers
  "Response stream event type -> the handler folding it into [state' deltas].
   An unlisted event type is inert: bytes on the wire, no canonical delta."
  {"response.output_text.delta"               text-delta
   "response.reasoning_summary_text.delta"    reasoning-delta
   "response.reasoning_summary_part.done"     reasoning-part-done
   "response.output_item.added"               output-item-added
   "response.function_call_arguments.delta"   call-arguments-delta
   "response.output_item.done"                output-item-done
   "response.completed"                       response-completed
   "response.failed"                          response-failed
   "response.incomplete"                      response-failed
   "error"                                    response-failed})

(defn known-event?
  "True when a parsed stream EVENT is of a type `step` has a handler for."
  [event]
  (contains? event-handlers (:type event)))

(defn step
  "Fold one parsed Responses stream EVENT into STATE -> [state' deltas]."
  [state event]
  ((get event-handlers (:type event) (fn [s _e] [s []])) state event))

(defn accumulate
  "One canonical assistant message from a sequence of deltas."
  [deltas model]
  (let [out (reduce (fn [m d]
                      (cond-> m
                        (:content d)           (update :content str (:content d))
                        (:reasoning d)         (update :reasoning str (:reasoning d))
                        (:reasoning_details d) (update :reasoning_details (fnil into []) (:reasoning_details d))
                        (:tool_calls d)        (update :tool_calls (fnil into []) (:tool_calls d))
                        (:usage d)             (assoc :usage (:usage d))
                        (:usage-raw d)         (assoc :usage-raw (:usage-raw d))
                        (:finish_reason d)     (assoc :finish_reason (:finish_reason d))
                        (:error d)             (assoc :error (:error d))))
                    {:role "assistant" :content "" :model model}
                    deltas)]
    (cond-> out
      (some-> (:reasoning out) str/trim str/blank?) (dissoc :reasoning)
      (:reasoning out) (update :reasoning str/trim))))
