;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.codec.gemini
  "Pure codec between the canonical (OpenRouter-format) chat shape and the
   Google Gemini / Code Assist `v1internal` API.

   Request: `build-body` wraps `{:model :request}` (plus optional `:project`).
   Response: `parse-response` parses one complete JSON reply.
   Stream: `step` folds one parsed SSE event into [state' deltas];
   `accumulate` folds deltas into one assistant message."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.llm.reasoning :as reasoning]))

;; =============================================================================
;; Reasoning-effort projection (the open multimethod, this wire's method)
;; =============================================================================

(def gemini-4-families
  "Model-id prefix -> supported thinkingLevel values in ascending order.
   Prefix matching includes dated and suffixed variants."
  {"gemini-4-carbon"   ["LOW" "MEDIUM" "HIGH"]
   "gemini-4-neon"     ["LOW" "MEDIUM" "HIGH" "XHIGH"]
   "gemini-4-hydrogen" ["LOW" "MEDIUM" "HIGH" "XHIGH"]
   "gemini-helium"     ["LOW" "MEDIUM" "HIGH" "XHIGH"]})

(def gemini-4-default-levels
  "The `thinkingLevel` values an unlisted Gemini 4 id accepts."
  ["LOW" "MEDIUM" "HIGH"])

(def gemini-3-levels
  "The `thinkingLevel` values Gemini 3 accepts (uppercase on GenerateContent)."
  ["LOW" "HIGH"])

(def gemini-budgets
  "`thinkingBudget` tokens a canonical level projects to on the legacy Gemini
   2.5 ids (the only ids where a budget is accepted)."
  {:minimal 0 :low 1024 :medium 8192 :high 24576 :xhigh 32768 :max 32768 :ultra 32768})

(defn- thinking-levels-for
  "Accepted thinkingLevel values for MODEL, or nil when unsupported."
  [model]
  (let [m (str model)]
    (or (some (fn [[prefix levels]]
                (when (str/starts-with? m prefix) levels))
              gemini-4-families)
        (cond
          (str/starts-with? m "gemini-4") gemini-4-default-levels
          (str/starts-with? m "gemini-3") gemini-3-levels))))

(def gemini-level-ordinal
  "Each Gemini `thinkingLevel`'s position on the ascending thinking ladder."
  {"LOW" 0 "MEDIUM" 1 "HIGH" 2 "XHIGH" 3})

(def canonical->gemini-ordinal
  "The ladder position a canonical level asks for. MINIMAL shares LOW's rung
   (Gemini has no MINIMAL); MAX and ULTRA share XHIGH's."
  {:minimal 0 :low 0 :medium 1 :high 2 :xhigh 3 :max 3 :ultra 3})

(defn- clamp-level
  "The member of LEVELS whose ladder position is nearest the one CANONICAL
   asks for; ties go to the cheaper (lower) rung. LEVELS is non-empty and each
   member is a `gemini-level-ordinal` key. Pure."
  [levels canonical]
  (let [want (get canonical->gemini-ordinal canonical)]
    (apply min-key (fn [l] (Math/abs (long (- (get gemini-level-ordinal l) want))))
           levels)))

(defmethod reasoning/effort-projection :gemini
  [_wire model level]
  (when (some? level)
    (let [lv     (reasoning/canonical-effort level)
          m      (str model)
          levels (thinking-levels-for m)]
      (cond
        levels {:thinkingLevel (clamp-level levels lv)}
        (str/starts-with? m "gemini-2.5") {:thinkingBudget (get gemini-budgets lv)}
        :else nil))))

(defn thinking-config
  "The `generationConfig.thinkingConfig` fragment EFFORT projects to for
   MODEL, or nil when EFFORT is nil or MODEL has no thinking control. Pure;
   the one projection call a Gemini request makes."
  [model effort]
  (when (some? effort)
    (reasoning/effort-projection :gemini (str model) effort)))

;; =============================================================================
;; Request
;; =============================================================================

(defn- parse-args [args]
  (cond
    (map? args)    args
    (string? args) (if (str/blank? args)
                     {}
                     (try (let [v (json/read-str args :key-fn keyword)]
                            (if (map? v) v {:value v}))
                          (catch Exception _ {:raw args})))
    (nil? args)    {}
    :else          {:value args}))

(defn- tool-call-names
  "Map of tool_call_id -> function name across all assistant messages."
  [messages]
  (into {}
        (for [m messages
              :when (= "assistant" (msg/role m))
              tc (msg/tool-calls m)
              :let [id (msg/mget tc :id)
                    nm (msg/mget (msg/mget tc :function) :name)]
              :when (and id nm)]
          [id nm])))

(defn- thought-signature
  "The `:thoughtSignature` a `:functionCall` PART carries, or nil."
  [part]
  (let [s (:thoughtSignature part)]
    (when-not (str/blank? s) s)))

(def signature-path
  "Where the canonical tool_call map carries a thought signature: ECA's and
   OpenAI-compat's `[:extra_content :google :thought_signature]`."
  [:extra_content :google :thought_signature])

(defn- with-signature
  "TC carrying SIG under the canonical extra_content path, when SIG is present."
  [tc sig]
  (if sig (assoc-in tc signature-path sig) tc))

(defn- assistant-parts [m]
  (let [text (msg/text-of (msg/content m))
        tcs  (msg/tool-calls m)]
    (cond-> []
      (not (str/blank? text))
      (conj {:text text})

      (seq tcs)
      (into (map (fn [tc]
                   (let [f   (msg/mget tc :function)
                         sig (msg/mget (msg/mget tc :extra_content) :google)]
                     (cond-> {:functionCall {:name (msg/mget f :name)
                                             :args (parse-args (msg/mget f :arguments))}}
                       (msg/mget sig :thought_signature)
                       (assoc :thoughtSignature (msg/mget sig :thought_signature))))))
            tcs))))

(defn- user-parts [content]
  (if (string? content)
    [{:text content}]
    (let [t (msg/text-of content)]
      [{:text (if (str/blank? t) (json/write-str content) t)}])))

(defn message->content
  "Translate one canonical message M into a Gemini `content` entry, or nil
   for system messages (hoisted to `:systemInstruction`). TOOL-NAMES maps
   tool_call_id -> function name."
  [tool-names m]
  (let [role (msg/role m)]
    (case role
      "system" nil
      "tool"   (let [cid  (msg/tool-call-id m)
                     nm   (get tool-names cid "tool")
                     text (msg/text-of (msg/content m))]
                 {:role  "user"
                  :parts [{:functionResponse
                           {:name     nm
                            :response {:result text}}}]})
      "assistant" (let [parts (assistant-parts m)]
                    (when (seq parts)
                      {:role "model" :parts parts}))
      {:role "user" :parts (user-parts (msg/content m))})))

;; -----------------------------------------------------------------------------
;; Tool parameter schemas: JSON Schema -> the Gemini `Schema` subset
;; -----------------------------------------------------------------------------

(def schema-keys
  "The `Schema` fields a Gemini function declaration accepts. Any other JSON
   Schema keyword (`$ref`, `additionalProperties`, `contentMediaType`, `const`,
   `allOf`, `oneOf` ...) is answered with HTTP 400 `Unknown name`."
  #{:type :format :title :description :nullable :enum :properties :required
    :items :minItems :maxItems :minimum :maximum :minLength :maxLength
    :pattern :anyOf :default})

(def schema-formats
  "The `format` values Gemini accepts, by `type`. Any other is dropped."
  {"string"  #{"enum" "date-time"}
   "integer" #{"int32" "int64"}
   "number"  #{"float" "double"}})

(defn- schema-level-keys
  "S with its own keys as keywords. The names under `properties` are data and
   are left as they are."
  [s]
  (into {} (map (fn [[k v]] [(keyword (name k)) v])) s))

(defn- null-schema?
  "True when S is exactly the JSON Schema `{type: null}`."
  [s]
  (and (map? s) (= {:type "null"} (schema-level-keys s))))

(defn- split-type
  "S with a list-valued `type` resolved: \"null\" becomes `nullable`, one
   remaining type stays as `type`, several become `anyOf`."
  [s]
  (let [t (:type s)]
    (if-not (sequential? t)
      s
      (let [ts (vec (remove #{"null"} (map str t)))
            s  (cond-> (dissoc s :type)
                 (not= (count ts) (count t)) (assoc :nullable true))]
        (case (count ts)
          0 s
          1 (assoc s :type (first ts))
          (assoc s :anyOf (mapv (fn [x] {:type x}) ts)))))))

(defn- merge-all-of
  "S with every `allOf` member folded in: properties merge, `required` joins,
   any other key keeps the first value seen (S's own wins)."
  [s]
  (reduce (fn [acc m]
            (let [m (if (map? m) (schema-level-keys m) {})]
              (cond-> (merge (dissoc m :properties :required :allOf) acc)
                (or (:properties acc) (:properties m))
                (assoc :properties (merge (:properties m) (:properties acc)))

                (or (:required acc) (:required m))
                (assoc :required (vec (distinct (concat (:required acc) (:required m))))))))
          (dissoc s :allOf)
          (:allOf s)))

(defn- any-of
  "S with `oneOf` read as `anyOf`, and a `null` alternative read as
   `nullable`. A single remaining alternative is folded into S."
  [s]
  (let [alts (seq (concat (:anyOf s) (:oneOf s)))
        s    (dissoc s :anyOf :oneOf)]
    (if-not alts
      s
      (let [live (vec (remove null-schema? alts))
            s    (cond-> s (not= (count live) (count alts)) (assoc :nullable true))]
        (case (count live)
          0 s
          1 (merge (if (map? (first live)) (schema-level-keys (first live)) {}) s)
          (assoc s :anyOf live))))))

(defn- default-type
  "S with a `type` when it names none and is not an `anyOf`: Gemini refuses an
   untyped schema."
  [s]
  (cond
    (or (:type s) (:anyOf s)) s
    (:properties s)           (assoc s :type "object")
    (:items s)                (assoc s :type "array")
    :else                     (assoc s :type "string")))

(defn- normalize-schema
  "S with keyword keys, `allOf` merged, `oneOf` and a list-valued `type`
   resolved, and `const` read as a one-value `enum`."
  [s]
  (let [n (-> s schema-level-keys merge-all-of any-of split-type)]
    (if (and (contains? n :const) (not (:enum n)))
      (assoc n :enum [(:const n)])
      n)))

(defn- string-enum
  "The `enum` of S as strings, or nil when it has none."
  [s]
  (when (sequential? (:enum s))
    (not-empty (vec (keep #(when (some? %) (if (string? %) % (str %))) (:enum s))))))

(defn- property-schemas
  "The properties of S, each reduced by SANITIZE, or nil when it has none."
  [sanitize s]
  (when (map? (:properties s))
    (not-empty (into {} (map (fn [[k v]] [k (sanitize v)])) (:properties s)))))

(defn- items-schema
  "The `items` of S reduced by SANITIZE: a tuple reads as its first member,
   any other non-map value as a string. Nil when S has no `items`."
  [sanitize s]
  (let [i (:items s)]
    (cond (map? i)        (sanitize i)
          (sequential? i) (sanitize (first i))
          (some? i)       {:type "string"})))

(defn- alternatives
  "The `anyOf` members of S, each reduced by SANITIZE, or nil."
  [sanitize s]
  (when (seq (:anyOf s))
    (mapv sanitize (:anyOf s))))

(defn- declared-required
  "The `required` names of S that PROPS declares, or nil when none is left."
  [s props]
  (when (sequential? (:required s))
    (let [names (set (map name (keys props)))]
      (not-empty (vec (filter #(contains? names (name %)) (:required s)))))))

(defn- supported-format
  "S without a `format` Gemini does not accept for its `type`."
  [s]
  (if (contains? (get schema-formats (:type s)) (:format s))
    s
    (dissoc s :format)))

(defn- settle-schema
  "S in its final form: an `anyOf` carries no `type`, an unsupported `format`
   is dropped, an array names its `items`."
  [s]
  (cond-> (supported-format s)
    (:anyOf s)
    (dissoc :type)

    (and (= "array" (:type s)) (nil? (:items s)))
    (assoc :items {:type "string"})))

(defn sanitize-schema
  "The JSON Schema S as the Gemini `Schema` subset (`schema-keys`). `allOf`
   is merged, `oneOf` reads as `anyOf`, a list-valued `type` and a `null`
   alternative read as `nullable`, `const` reads as a one-value `enum`, an
   `enum` is a string enum, `required` keeps only declared properties, an
   unsupported `format` and every unknown keyword are dropped. A non-map S is
   a string. Pure."
  [s]
  (if-not (map? s)
    {:type "string"}
    (let [n     (normalize-schema s)
          enum  (string-enum n)
          props (property-schemas sanitize-schema n)
          items (items-schema sanitize-schema n)
          alts  (alternatives sanitize-schema n)
          req   (declared-required n props)]
      (-> (select-keys n schema-keys)
          (dissoc :enum :properties :items :anyOf :required)
          (cond-> enum  (assoc :enum enum :type "string")
                  props (assoc :properties props)
                  items (assoc :items items)
                  alts  (assoc :anyOf alts)
                  req   (assoc :required req))
          default-type
          settle-schema))))

(defn- declaration-parameters
  "The `parameters` of a function declaration for the JSON Schema PARAMS, or
   nil when it declares no property: Gemini refuses an object schema with no
   properties, and a declaration without `parameters` takes no argument."
  [params]
  (when (map? params)
    (let [s (sanitize-schema params)]
      (when (seq (:properties s))
        (assoc s :type "object")))))

(defn tools->gemini
  "Translate OpenRouter tool definitions to Gemini `functionDeclarations`.
   Each tool's JSON Schema is reduced to the subset Gemini accepts
   (`sanitize-schema`)."
  [tools]
  (when (seq tools)
    [{:functionDeclarations
      (mapv (fn [t]
              (let [f      (or (msg/mget t :function) t)
                    params (declaration-parameters (msg/mget f :parameters))]
                (cond-> {:name        (msg/mget f :name)
                         :description (or (msg/mget f :description) "")}
                  params (assoc :parameters params))))
            tools)}]))

(defn build-inner-body
  "Build the inner Gemini `generateContent` body from canonical PARAMS.
   `:effort`, when present, is projected to `generationConfig.thinkingConfig`
   (the :gemini method of hive-agent.llm.reasoning/effort-projection):
   thinkingLevel on Gemini 3 and 4,
   thinkingBudget on the legacy 2.5 ids; a model with no such control adds
   nothing. A caller that already projected the level passes the fragment
   (or nil) as `:thinking-config`, which is used as given."
  [{:keys [messages tools temperature top_p max_tokens stop effort model] :as params}]
  (let [norm        (mi/normalize messages)
        tool-names  (tool-call-names norm)
        system-msgs (filter #(= "system" (msg/role %)) norm)
        sys-text    (->> system-msgs
                         (map (comp msg/text-of msg/content))
                         (remove str/blank?)
                         (str/join "\n\n"))
        contents    (->> norm
                         (keep #(message->content tool-names %))
                         vec)
        thinking    (if (contains? params :thinking-config)
                      (:thinking-config params)
                      (thinking-config model effort))
        gen-config  (cond-> {}
                      temperature (assoc :temperature temperature)
                      top_p       (assoc :topP top_p)
                      max_tokens  (assoc :maxOutputTokens max_tokens)
                      stop        (assoc :stopSequences
                                         (if (sequential? stop) (vec stop) [stop]))
                      thinking    (assoc :thinkingConfig thinking))]
    (cond-> {:contents contents}
      (not (str/blank? sys-text)) (assoc :systemInstruction {:parts [{:text sys-text}]})
      (seq tools)                 (assoc :tools (tools->gemini tools))
      (seq gen-config)            (assoc :generationConfig gen-config))))

(defn build-body
  "Code Assist `v1internal` request envelope `{:model :request [:project]}`."
  [{:keys [model] :as params} {:keys [project-id]}]
  (cond-> {:model   model
           :request (build-inner-body params)}
    (not (str/blank? project-id)) (assoc :project project-id)))

;; =============================================================================
;; Response & Stream
;; =============================================================================

(defn- unwrap-response [payload]
  (or (:response payload) payload))

(def finish-reasons
  "Gemini `finishReason` -> canonical `finish_reason`, for the reasons that are
   not a plain stop. Every other value, known or new, reads as \"stop\"."
  {"MAX_TOKENS"         "length"
   "SAFETY"             "content_filter"
   "RECITATION"         "content_filter"
   "LANGUAGE"           "content_filter"
   "BLOCKLIST"          "content_filter"
   "PROHIBITED_CONTENT" "content_filter"
   "SPII"               "content_filter"
   "IMAGE_SAFETY"       "content_filter"})

(defn finish-reason-of
  "Canonical `finish_reason` of a Gemini CANDIDATE: \"tool_calls\" when
   HAS-CALLS?, nil while the candidate names no `finishReason`, else its
   `finish-reasons` entry or \"stop\". Pure."
  [candidate has-calls?]
  (cond
    has-calls?                        "tool_calls"
    (nil? (:finishReason candidate))  nil
    :else (get finish-reasons (:finishReason candidate) "stop")))

(defn- usage-of [meta]
  (when meta
    {:prompt_tokens     (or (:promptTokenCount meta) 0)
     :completion_tokens (or (:candidatesTokenCount meta) 0)
     :total_tokens      (or (:totalTokenCount meta) 0)}))

(defn- function-call->canonical
  "One canonical tool_call for the `:functionCall` map FC at IDX. SIG, the
   part's `:thoughtSignature`, is preserved under the canonical extra_content
   path so the next turn can replay it on the same `:functionCall` part --
   Gemini 2.5/3 answer 400 when a tool result's call lost its signature."
  ([idx fc] (function-call->canonical idx fc nil))
  ([idx fc sig]
   (with-signature {:id       (str "call_" idx "_" (Integer/toHexString (hash fc)))
                    :type     "function"
                    :function {:name      (:name fc)
                               :arguments (json/write-str (or (:args fc) {}))}}
                   sig)))

(defn- fn-calls-with-signatures
  "Every `[fc sig]` pair of the `:functionCall` parts of PARTS, signature
   alongside the call it belongs to."
  [parts]
  (into []
        (keep (fn [p] (when-let [fc (:functionCall p)] [fc (thought-signature p)])))
        parts))

(defn extract-message
  "Translate a complete Gemini (or Code Assist wrapped) response map into the
   canonical OpenRouter assistant map. A tool call's `:thoughtSignature` is
   kept under `[:extra_content :google :thought_signature]`."
  ([payload] (extract-message payload nil))
  ([payload fallback-model]
   (let [resp      (unwrap-response payload)
         candidate (first (:candidates resp))
         parts     (get-in candidate [:content :parts])
         thoughts  (keep #(when (:thought %) (:text %)) parts)
         texts     (keep #(when (and (:text %) (not (:thought %))) (:text %)) parts)
         calls     (fn-calls-with-signatures parts)
         tcs       (when (seq calls)
                     (vec (map-indexed (fn [i [fc sig]]
                                         (function-call->canonical i fc sig))
                                       calls)))
         usage     (usage-of (:usageMetadata resp))
         finish    (finish-reason-of candidate (boolean tcs))
         model     (or (:modelVersion resp) fallback-model)]
     (cond-> {:role    "assistant"
              :content (apply str texts)}
       (seq thoughts) (assoc :reasoning (apply str thoughts))
       tcs            (assoc :tool_calls tcs)
       finish         (assoc :finish_reason finish)
       usage          (assoc :usage usage :usage-raw (:usageMetadata resp))
       model          (assoc :model model)))))

(defn parse-response
  "Parse a complete JSON response string (Code Assist or direct Gemini)."
  ([body-str] (parse-response body-str nil))
  ([body-str fallback-model]
   (extract-message (json/read-str body-str :key-fn keyword) fallback-model)))

(def initial-state {:call-seq 0 :tool-calls? false :done? false})

(defn parse-data-line
  "Parsed JSON of an SSE `data:` line, or nil."
  [line]
  (when (str/starts-with? line "data:")
    (let [s (str/trim (subs line 5))]
      (when (and (seq s) (not= "[DONE]" s))
        (try (json/read-str s :key-fn keyword) (catch Exception _ nil))))))

(defn known-event?
  "True when a parsed stream EVENT carries something `step` reads."
  [event]
  (let [resp (unwrap-response event)]
    (boolean (or (:error event) (:candidates resp) (:usageMetadata resp)))))

(defn step
  "Fold one parsed Gemini/Code-Assist SSE EVENT into STATE -> [state' deltas].
   Every tool call keeps its `:thoughtSignature`, under
   `[:extra_content :google :thought_signature]`."
  [state event]
  (if-let [err (:error event)]
    [(assoc state :done? true)
     [{:error (or (:message err) (pr-str err))}]]
    (let [resp        (unwrap-response event)
          candidate   (first (:candidates resp))
          parts       (get-in candidate [:content :parts])
          thoughts    (apply str (keep #(when (:thought %) (:text %)) parts))
          text        (apply str (keep #(when (and (:text %) (not (:thought %))) (:text %)) parts))
          calls       (fn-calls-with-signatures parts)
          n-calls     (count calls)
          start-idx   (:call-seq state)
          tcs         (when (pos? n-calls)
                        (vec (map-indexed (fn [i [fc sig]]
                                            (function-call->canonical (+ start-idx i) fc sig))
                                          calls)))
          tool-calls? (or (:tool-calls? state) (boolean (seq tcs)))
          fr          (finish-reason-of candidate tool-calls?)
          usage       (usage-of (:usageMetadata resp))
          deltas      (cond-> []
                        (seq thoughts) (conj {:role "assistant" :reasoning thoughts})
                        (seq text)     (conj {:role "assistant" :content text})
                        (seq tcs)      (conj {:role "assistant" :tool_calls tcs})
                        (or (:finishReason candidate) usage)
                        (conj (cond-> {:role "assistant"}
                                fr    (assoc :finish_reason fr)
                                usage (assoc :usage usage :usage-raw (:usageMetadata resp)))))
          state'      (-> state
                          (update :call-seq + n-calls)
                          (assoc :tool-calls? tool-calls?
                                 :done? (boolean (:finishReason candidate))))]
      [state' deltas])))

(defn- merge-tool-call
  "Deltas of one tool call fold into it: the later :arguments text is appended
   and a signature seen on any chunk is kept."
  [old new]
  (let [sig (or (get-in new signature-path) (get-in old signature-path))
        args (some-> (get-in old [:function :arguments]) (str (get-in new [:function :arguments])))]
    (cond-> (assoc-in old [:function :arguments] args)
      sig (assoc-in signature-path sig))))

(defn- fold-tool-calls
  "TCS with DELTA-TCS merged in by :id; a call not seen before is appended."
  [tcs delta-tcs]
  (reduce (fn [acc tc]
            (let [i (first (keep-indexed (fn [i x] (when (= (:id x) (:id tc)) i)) acc))]
              (if (some? i)
                (update acc i merge-tool-call tc)
                (conj acc tc))))
          (vec tcs)
          delta-tcs))

(defn accumulate
  "One canonical assistant message from a sequence of deltas. Tool calls are
   merged by :id, keeping each call's thought signature."
  [deltas model]
  (let [out (reduce (fn [m d]
                      (cond-> m
                        (:content d)       (update :content str (:content d))
                        (:reasoning d)     (update :reasoning str (:reasoning d))
                        (:tool_calls d)    (update :tool_calls fold-tool-calls (:tool_calls d))
                        (:usage d)         (assoc :usage (:usage d))
                        (:usage-raw d)     (assoc :usage-raw (:usage-raw d))
                        (:finish_reason d) (assoc :finish_reason (:finish_reason d))
                        (:error d)         (assoc :error (:error d))))
                    {:role "assistant" :content "" :model model}
                    deltas)]
    (cond-> out
      (some-> (:reasoning out) str/trim str/blank?) (dissoc :reasoning)
      (:reasoning out) (update :reasoning str/trim))))
