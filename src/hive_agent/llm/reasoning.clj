;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.reasoning
  "The one owner of model reasoning in the canonical (OpenRouter-format) shape.

   An assistant message carries:
     :reasoning         readable reasoning text (a summary), for display only
     :reasoning_details the replayable blocks, in the order the model produced
                        them, each tagged with the :format of the wire it
                        came from

   Detail shapes:
     {:type \"reasoning.text\"      :format \"anthropic-claude-v1\" :text :signature :position}
     {:type \"reasoning.encrypted\" :format \"anthropic-claude-v1\" :data :position}
     {:type \"reasoning.encrypted\" :format \"openai-responses-v1\" :id :data :summary}

   :position is the number of tool_use blocks that preceded the block in the
   original assistant content. A wire codec replays only details of its own
   format; a detail of another format is never sent to a wire that cannot read
   it. Pure."
  (:require [clojure.string :as str]
            [hive-agent.llm.message :as msg]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def anthropic-format "anthropic-claude-v1")
(def responses-format "openai-responses-v1")

(def reasoning-keys
  "Assistant-message keys that carry reasoning."
  [:reasoning :reasoning_details :reasoning_content])

(defn details
  "The :reasoning_details of message M, [] when absent."
  [m]
  (vec (or (msg/mget m :reasoning_details) [])))

(defn of-format [fmt ds]
  (filterv #(= fmt (msg/mget % :format)) ds))

(defn keep-reasoning
  "TO with the reasoning keys FROM carries, non-empty ones only."
  [to from]
  (reduce (fn [acc k]
            (let [v (msg/mget from k)]
              (if (or (nil? v) (and (coll? v) (empty? v)) (and (string? v) (str/blank? v)))
                acc
                (assoc acc k v))))
          to reasoning-keys))

;; =============================================================================
;; Anthropic Messages
;; =============================================================================

(defn anthropic-block->detail
  "A thinking or redacted_thinking content block as a detail, else nil."
  [block position]
  (case (:type block)
    "thinking"          {:type "reasoning.text" :format anthropic-format
                         :text (or (:thinking block) "") :signature (:signature block)
                         :position position}
    "redacted_thinking" {:type "reasoning.encrypted" :format anthropic-format
                         :data (:data block) :position position}
    nil))

(defn anthropic-content->details
  "Details for every thinking block of an Anthropic response CONTENT array."
  [content]
  (loop [[b & more :as bs] content, tools 0, out []]
    (if (empty? bs)
      out
      (recur more
             (if (= "tool_use" (:type b)) (inc tools) tools)
             (if-let [d (anthropic-block->detail b tools)] (conj out d) out)))))

(defn detail->anthropic-block
  "The Anthropic content block a detail replays as."
  [d]
  (if (= "reasoning.encrypted" (msg/mget d :type))
    {:type "redacted_thinking" :data (msg/mget d :data)}
    {:type "thinking" :thinking (or (msg/mget d :text) "") :signature (msg/mget d :signature)}))

(defn anthropic-assistant-content
  "Assistant content with replayed thinking blocks back in place: those that
   preceded any tool_use first, then TEXT-BLOCKS, then each tool_use preceded
   by the thinking blocks that led up to it."
  [m text-blocks tool-blocks]
  (let [ds       (of-format anthropic-format (details m))
        at       (fn [p] (->> ds
                              (filter #(= p (or (msg/mget % :position) 0)))
                              (mapv detail->anthropic-block)))
        n        (count tool-blocks)
        trailing (->> ds
                      (filter #(> (or (msg/mget % :position) 0) n))
                      (mapv detail->anthropic-block))]
    (-> (at 0)
        (into text-blocks)
        (into (mapcat (fn [i tb] (cond-> (if (pos? i) (at i) []) true (conj tb)))
                      (range) tool-blocks))
        (into (if (pos? n) (at n) []))
        (into trailing))))

(defn anthropic-request-config
  "Body entries for REASONING opts {:effort :display :on-prefix-mismatch}, or
   nil when none were asked for. :on-prefix-mismatch is :drop or :error."
  [{:keys [effort display on-prefix-mismatch] :as opts}]
  (when (seq opts)
    (cond-> {:thinking (cond-> {:type "adaptive"}
                         display (assoc :display (name display))
                         on-prefix-mismatch
                         (assoc :block_binding
                                {:prefix_mismatch_behavior
                                 (if (= :error (keyword on-prefix-mismatch)) "error" "drop_block")}))}
      effort (assoc :output_config {:effort (name effort)}))))

(def block-binding-beta "thinking-binding-controls-2026-08-01")
(def display-updates-beta "thinking-display-updates-2026-08-18")

(defn anthropic-betas
  "Beta flags a built Anthropic BODY needs for its reasoning configuration."
  [body]
  (cond-> []
    (get-in body [:thinking :block_binding])        (conj block-binding-beta)
    (= "updates" (get-in body [:thinking :display])) (conj display-updates-beta)))

;; =============================================================================
;; Canonical effort
;; =============================================================================

(def effort-order
  "The canonical reasoning-effort levels, cheapest first. Every per-wire
   vocabulary is a subsequence of this order, so a level a wire does not name
   clamps to the nearest one it does."
  [:minimal :low :medium :high :xhigh :max :ultra])

(def effort-set
  "The canonical levels as a set."
  (set effort-order))

(def Effort
  "The canonical reasoning-effort level. One closed set; a spawn that names an
   unknown level is refused at the boundary, never silently dropped."
  (into [:enum] effort-order))

(def ^:private effort-rank
  (into {} (map-indexed (fn [i l] [l i]) effort-order)))

(defn canonical-effort
  "LEVEL as a canonical effort keyword, or throw :reasoning/invalid-effort
   when it is not one of `effort-order`. Accepts a keyword or its string
   spelling. Pure; the single validator the spawn boundary and every
   projection agree on."
  [level]
  (let [k (cond (keyword? level) level
                (string? level)  (keyword level)
                :else            nil)]
    (if (contains? effort-set k)
      k
      (throw (ex-info "Unsupported reasoning effort level."
                      {:error :reasoning/invalid-effort
                       :given level :accepted effort-order})))))

(defn clamp-effort
  "The member of ACCEPTED (an ascending non-empty subsequence of `effort-order`)
   nearest LEVEL; ties go to the cheaper level. ACCEPTED is ascending and the
   fold keeps the FIRST minimum, so a tie resolves to the cheaper level. Pure;
   the shared clamp every provider projection uses. Throws
   :reasoning/invalid-effort for an unknown LEVEL."
  [accepted level]
  (let [r    (get effort-rank (canonical-effort level))
        dist (fn [l] (Math/abs (long (- (get effort-rank l) r))))]
    (reduce (fn [best l] (if (< (dist l) (dist best)) l best))
            (first accepted)
            (rest accepted))))

(def EffortProjection
  "The contract of every `effort-projection` method: a keyword WIRE, a
   string-or-nil MODEL and a canonical LEVEL in; a request-body fragment map,
   or nil when the wire or model has no effort control, out."
  [:=> [:cat :keyword [:maybe :string] Effort] [:maybe [:map-of :keyword :any]]])

(defmulti effort-projection
  "The wire fragment canonical LEVEL projects to on WIRE for MODEL, or nil
   when the wire or model has no such control. Each provider owns its method
   and its accepted levels (an ascending subsequence of `effort-order`) in the
   namespace that builds its request; the :default method answers nil, which
   is the single key the caller's :reasoning/effort-ignored line uses. Every
   method obeys `EffortProjection`. Pure."
  (fn [wire _model _level] wire))

(defmethod effort-projection :default [_ _ _] nil)

(defn note-ignored-effort
  "Log one info line when a spawn named an effort WIRE cannot carry for MODEL
   (its projection answered nil), so the level is ignored EXPLICITLY rather
   than silently dropped. A nil LEVEL logs nothing. Returns nil. The
   projection stays pure; this is the effectful caller's line."
  [wire model level]
  (when (some? level)
    (log/info {:event :reasoning/effort-ignored
               :wire  wire
               :model model
               :effort level}))
  nil)

;; =============================================================================
;; Configuration
;; =============================================================================

(def vocabulary
  "The reasoning options each wire accepts, and the values of each."
  {:anthropic     {:effort             #{:low :medium :high :xhigh :max}
                   :display            #{:omitted :summarized :updates}
                   :on-prefix-mismatch #{:error :drop}}
   :responses     {:effort  #{:low :medium :high :xhigh :max :ultra}
                   :summary #{:auto :concise :detailed}}
   :openai-compat {:effort #{:minimal :low :medium :high :xhigh :max}}})

(defn validated
  "OPTS with keyword values when every option and value is one WIRE accepts;
   throws :reasoning/invalid otherwise."
  [wire opts]
  (let [allowed (get vocabulary wire)
        refuse! (fn [rejected]
                  (throw (ex-info "Unsupported reasoning option."
                                  {:error :reasoning/invalid :wire wire
                                   :rejected rejected :accepted allowed})))]
    (when-not (and allowed (map? opts)) (refuse! opts))
    (let [opts (update-vals opts #(if (string? %) (keyword %) %))
          bad  (into {} (remove (fn [[k v]] (contains? (get allowed k) v))) opts)]
      (when (seq bad) (refuse! bad))
      opts)))

(defn for-wire
  "The reasoning options a WIRE request runs under: the request's own
   :reasoning, else CONFIG's entry for WIRE. nil when neither sets any.
   Validated against the wire's vocabulary."
  [wire params config]
  (let [opts (if (contains? params :reasoning) (:reasoning params) (get config wire))]
    (when (seq opts) (validated wire opts))))

(defn resolve-for-wire
  "The reasoning opts WIRE runs under for MODEL, folding the request's
   canonical `:effort` (a spawn parameter) into `for-wire`'s answer: the
   spawn's level sets the wire's own effort field via `effort-projection`, and
   the rest of the configured opts (:display, :summary) are kept. A nil
   `:effort`, or a wire whose projection answers nil, leaves `for-wire`'s
   answer untouched, so a spawn that names no level (or one a wire cannot
   carry) behaves exactly as before. Throws :reasoning/invalid-effort for an
   unknown level. Pure."
  [wire model params config]
  (let [base (for-wire wire params config)
        lvl  (:effort params)]
    (if (nil? lvl)
      base
      (let [projected (effort-projection (some-> wire keyword) (some-> model str) lvl)]
        (if (nil? projected) base (merge base projected))))))

;; =============================================================================
;; OpenAI Responses (ChatGPT Codex backend)
;; =============================================================================

(defn responses-item->detail
  "A completed Responses `reasoning` output item as a detail."
  [item]
  (cond-> {:type "reasoning.encrypted" :format responses-format :id (:id item)
           :data (:encrypted_content item)}
    (seq (:summary item))
    (assoc :summary (str/join "\n\n" (keep :text (:summary item))))))

(defn detail->responses-item
  "The Responses input item a detail replays as."
  [d]
  (cond-> {:type "reasoning" :id (msg/mget d :id)
           :summary (if (str/blank? (msg/mget d :summary))
                      []
                      [{:type "summary_text" :text (msg/mget d :summary)}])}
    (msg/mget d :data) (assoc :encrypted_content (msg/mget d :data))))

(defn responses-input-items
  "Responses reasoning input items replaying message M's own-format details."
  [m]
  (mapv detail->responses-item (of-format responses-format (details m))))

(defn responses-request-config
  "Body entries for REASONING opts {:effort :summary}. Reasoning is always
   asked back encrypted so a stateless (store false) turn can be continued."
  [{:keys [effort summary]}]
  {:include ["reasoning.encrypted_content"]
   :reasoning (cond-> {:summary (name (or summary :auto))}
                effort (assoc :effort (name effort)))})

;; =============================================================================
;; OpenAI-compatible chat completions
;; =============================================================================

(def openai-compat-fields
  "Which reasoning keys an OpenAI-compatible provider accepts back on an
   assistant message. A provider not listed gets none of them."
  {:openrouter #{:reasoning :reasoning_details}
   :moonshot   #{:reasoning_content}
   :kimi       #{:reasoning_content}})

(defn outbound-message
  "Assistant message M prepared for PROVIDER: reasoning keys it cannot accept
   removed, and :reasoning_content restored from :reasoning for a provider
   that wants it back under that name."
  [provider m]
  (if-not (= "assistant" (msg/role m))
    m
    (let [allowed (get openai-compat-fields (some-> provider keyword) #{})
          m       (if (and (contains? allowed :reasoning_content)
                           (nil? (msg/mget m :reasoning_content))
                           (msg/mget m :reasoning))
                    (assoc m :reasoning_content (msg/mget m :reasoning))
                    m)]
      (reduce (fn [acc k]
                (if (contains? allowed k) acc (dissoc acc k (name k))))
              m reasoning-keys))))

(defn from-openai-compat
  "Reasoning keys of an OpenAI-compatible response message or delta, with
   :reasoning filled from :reasoning_content when only that is present."
  [source]
  (let [kept (keep-reasoning {} source)]
    (if (and (nil? (:reasoning kept)) (:reasoning_content kept))
      (assoc kept :reasoning (:reasoning_content kept))
      kept)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Format [:enum anthropic-format responses-format])

(def Detail
  "One replayable reasoning block (see the ns docstring for the three shapes)."
  [:map
   [:type [:enum "reasoning.text" "reasoning.encrypted"]]
   [:format Format]
   [:text {:optional true} :string]
   [:signature {:optional true} [:maybe :string]]
   [:data {:optional true} [:maybe :string]]
   [:id {:optional true} [:maybe :string]]
   [:summary {:optional true} :string]
   [:position {:optional true} [:int {:min 0}]]])

(def DetailIn
  "A detail as callers hand it back: keyword or string keys, any subset."
  [:map {:gen/schema Detail}])

(def Message
  "A chat message as the loop holds it (keyword or string keys); only the
   reasoning keys are read."
  [:map {:gen/schema [:map
                      [:role {:optional true} [:enum "user" "assistant" "system" "tool"]]
                      [:content {:optional true} [:maybe :string]]
                      [:reasoning {:optional true} [:maybe :string]]
                      [:reasoning_content {:optional true} [:maybe :string]]
                      [:reasoning_details {:optional true} [:maybe [:vector Detail]]]]}
   [:reasoning_details {:optional true} [:maybe [:sequential DetailIn]]]])

(def AnthropicBlock
  [:map [:type [:enum "thinking" "redacted_thinking" "text" "tool_use"]]
   [:thinking {:optional true} :string]
   [:signature {:optional true} [:maybe :string]]
   [:data {:optional true} [:maybe :string]]])

(def ReplayBlock
  [:or [:map [:type [:= "thinking"]] [:thinking :string] [:signature [:maybe :string]]]
   [:map [:type [:= "redacted_thinking"]] [:data [:maybe :string]]]])

(def ResponsesItem
  [:map [:type [:= "reasoning"]] [:id [:maybe :string]]
   [:summary [:vector [:map [:type [:= "summary_text"]] [:text :string]]]]
   [:encrypted_content {:optional true} :string]])

(def Wire (into [:enum] (keys vocabulary)))
(def Opts [:map-of :keyword [:or :keyword :string]])

(def AnthropicConfig
  [:maybe [:map [:thinking [:map [:type [:= "adaptive"]]
                            [:display {:optional true} :string]
                            [:block_binding {:optional true}
                             [:map [:prefix_mismatch_behavior [:enum "error" "drop_block"]]]]]]
           [:output_config {:optional true} [:map [:effort :string]]]]])

(m/=> details [:=> [:cat [:maybe Message]] [:vector Detail]])
(m/=> of-format [:=> [:cat Format [:sequential Detail]] [:vector Detail]])
(m/=> keep-reasoning [:=> [:cat [:map-of :keyword :any] [:maybe Message]] [:map-of :keyword :any]])
(m/=> anthropic-block->detail [:=> [:cat AnthropicBlock [:int {:min 0}]] [:maybe Detail]])
(m/=> anthropic-content->details [:=> [:cat [:maybe [:sequential AnthropicBlock]]] [:vector Detail]])
(m/=> detail->anthropic-block [:=> [:cat Detail] ReplayBlock])
(m/=> anthropic-assistant-content
  [:=> [:cat [:maybe Message] [:vector [:map [:type :string]]] [:vector [:map [:type :string]]]]
   [:vector [:map [:type :string]]]])
(m/=> anthropic-request-config
  [:=> [:cat [:maybe [:map [:effort {:optional true} :keyword]
                      [:display {:optional true} :keyword]
                      [:on-prefix-mismatch {:optional true} [:enum :error :drop]]]]]
   AnthropicConfig])
(m/=> anthropic-betas [:=> [:cat AnthropicConfig] [:vector [:enum block-binding-beta display-updates-beta]]])
(m/=> validated [:=> [:cat [:or Wire :keyword] [:or Opts :any]] [:map-of :keyword :keyword]])
(m/=> for-wire [:=> [:cat [:or Wire :keyword] [:map [:reasoning {:optional true} :any]] [:maybe [:map-of :keyword :any]]]
               [:maybe [:map-of :keyword :keyword]]])
(m/=> responses-item->detail
  [:=> [:cat [:map [:id :string] [:encrypted_content [:maybe :string]]
              [:summary {:optional true} [:maybe [:vector [:map [:text {:optional true} :string]]]]]]]
   Detail])
(m/=> detail->responses-item [:=> [:cat Detail] ResponsesItem])
(m/=> responses-input-items [:=> [:cat [:maybe Message]] [:vector ResponsesItem]])
(m/=> responses-request-config
  [:=> [:cat [:maybe [:map [:effort {:optional true} :keyword] [:summary {:optional true} :keyword]]]]
   [:map [:include [:= ["reasoning.encrypted_content"]]]
    [:reasoning [:map [:summary :string] [:effort {:optional true} :string]]]]])
(m/=> outbound-message [:=> [:cat [:maybe [:or :keyword :string]] Message] Message])
(m/=> from-openai-compat [:=> [:cat [:maybe Message]]
                          [:map [:reasoning {:optional true} :string]
                           [:reasoning_content {:optional true} :string]
                           [:reasoning_details {:optional true} [:vector Detail]]]])

(m/=> canonical-effort [:=> [:cat :any] Effort])
(m/=> clamp-effort [:=> [:cat [:vector Effort] :any] Effort])
(m/=> note-ignored-effort [:=> [:cat [:maybe :any] [:maybe :any] [:maybe :any]] :nil])
(m/=> resolve-for-wire
  [:=> [:cat [:or Wire :keyword] [:maybe :string]
         [:map [:effort {:optional true} [:maybe :any]]]
         [:maybe [:map-of :keyword :any]]]
   [:maybe [:map-of :keyword :any]]])
