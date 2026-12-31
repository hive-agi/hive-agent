;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.output-budget
  "How many output tokens one call may ask for.

   A reply the provider cut at max_tokens (finish_reason length) is not an
   empty reply (hive-agent.loop.empty-reply/truncated?): the kernel continues
   the turn and hands the next call an :llm/output-boost, the number of cut
   replies in a row. `boost-params` turns that into a larger max_tokens,
   doubling per cut reply and never past the model's own output limit
   (`model-cap`).

   Thinking shares max_tokens with the visible output on the Anthropic wire,
   so `fit-thinking` keeps an explicit thinking budget strictly inside it
   with room left for the reply itself.

   A non-streamed reply sends no byte until it is whole, so the read timeout
   of its HTTP call must cover the whole generation: `read-timeout-ms`.

   Pure. bb-clean."
  (:require [clojure.string :as str]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; L0: Vocabulary
;; =============================================================================

(def anthropic-first-call-tokens
  "The max_tokens an Anthropic-wire call asks for when its caller sets none.
   Thinking counts against max_tokens, and at the old 16384 hidden thinking
   alone used the whole cap: no text, no tool call, finish_reason length
. Still capped per model (`model-cap`)."
  32000)

(def default-base
  "The max_tokens a call without one is taken to have asked for: the
   Anthropic codec's default, `anthropic-first-call-tokens`, so a boost
   after a cut default call starts from what that call really asked for."
  anthropic-first-call-tokens)

(def read-timeout-ceiling-ms
  "The longest read timeout a scaled non-streamed call gets (600 s): a hung
   socket is noticed within it however large max_tokens is. Unbounded, the
   32000 default call would wait 800 s and a 64000 boost 1600 s. A larger
   configured floor (HIVE_AGENT_LLM_READ_TIMEOUT_MS) still wins."
  600000)

(def unknown-model-cap
  "The ceiling a boost may reach for a model whose output limit is unknown."
  32768)

(def min-reply-tokens
  "Output tokens kept for the visible reply after an explicit thinking
   budget, at the least."
  1024)

(def min-thinking-budget
  "The smallest thinking budget the Anthropic API accepts."
  1024)

(def slowest-ms-per-token
  "Generation pace a non-streamed reply's read timeout is sized for: 40
   output tokens per second, slower than any Claude model serves."
  25)

(def ^:private model-caps
  "Output-token limit by model-id pattern, first match wins. Ids are matched
   lower-cased with any vendor prefix (anthropic/) stripped. Opus 4 and 4.1
   stop at 32k; later Claude models serve 64k."
  [[#"^claude-3-5-haiku" 8192]
   [#"^claude-3-7-sonnet" 64000]
   [#"^claude-3" 4096]
   [#"^claude-opus-4(-1)?(-\d{8})?$" 32000]
   [#"^claude-opus-4-[01]-" 32000]
   [#"^claude-" 64000]
   [#"^(gpt-5|gpt-6|o3|o4)" 128000]
   [#"^gpt-4o" 16384]])

;; =============================================================================
;; L1: Calculations
;; =============================================================================

(defn bare-model
  "`model` lower-cased, without a vendor prefix (anthropic/claude-x ->
   claude-x). nil for nil. Pure."
  [model]
  (some-> model str (str/replace #"^[^/]+/" "") str/lower-case))

(defn known-model-cap
  "The output-token limit `model-caps` knows for `model`, or nil when it
   knows none. Pure."
  [model]
  (when-let [m (bare-model model)]
    (some (fn [[re cap]] (when (re-find re m) cap)) model-caps)))

(defn model-cap
  "The output-token limit of `model` (`known-model-cap`), or
   `unknown-model-cap`. Pure."
  [model]
  (or (known-model-cap model) unknown-model-cap))

(defn boosted
  "The max_tokens a call asks for after `boost` replies in a row were cut at
   the output limit: `base` doubled per cut reply, never past `cap` and
   never below `base`. A call without a base is taken to have asked for
   `default-base`, but never more than `cap`: a model whose limit is below
   the default (gpt-4o, 16384) is not asked for 32000. A boost of 0 or nil
   is that base unchanged. Pure."
  [base boost cap]
  (let [base  (long (or base (min default-base (long cap))))
        boost (long (or boost 0))]
    (if (pos? boost)
      (max base (min (long cap) (* base (bit-shift-left 1 (min boost 8)))))
      base)))

(defn boost-params
  "Request `params` with :max_tokens raised for `boost` cut replies in a row
   (`boosted` against the model's cap). When the model's limit is known
   (`known-model-cap`) the result never exceeds it, even for a larger
   explicit :max_tokens, since the provider rejects such a call; a smaller
   explicit :max_tokens stays the base the boost doubles. For a model with
   no known limit an explicit :max_tokens is never lowered. Unchanged when
   `boost` is 0 or nil. Pure."
  [params boost]
  (if (pos? (long (or boost 0)))
    (let [known (known-model-cap (:model params))
          mt    (boosted (:max_tokens params) boost (or known unknown-model-cap))]
      (assoc params :max_tokens (if known (min (long known) mt) mt)))
    params))

(defn fit-thinking
  "An Anthropic request `body` whose explicit thinking budget
   (:thinking :budget_tokens) stays inside :max_tokens with at least
   max(`min-reply-tokens`, a quarter of max_tokens) left for the reply.
   When that leaves less than `min-thinking-budget`, the thinking block is
   dropped rather than sent invalid. A body without an explicit budget
   (adaptive thinking, or none) is unchanged. Pure."
  [body]
  (let [budget (get-in body [:thinking :budget_tokens])
        mt     (:max_tokens body)]
    (if (and (number? budget) (number? mt))
      (let [room (- (long mt) (max min-reply-tokens (quot (long mt) 4)))]
        (cond
          (< room min-thinking-budget) (dissoc body :thinking)
          (> budget room)              (assoc-in body [:thinking :budget_tokens] room)
          :else                        body))
      body)))

(defn read-timeout-ms
  "The read timeout a non-streamed call asking for `max-tokens` needs: the
   whole generation at `slowest-ms-per-token`, capped at
   `read-timeout-ceiling-ms`, never below `floor-ms`. Pure."
  [max-tokens floor-ms]
  (max (long floor-ms)
       (min (long read-timeout-ceiling-ms)
            (* (long (or max-tokens default-base)) slowest-ms-per-token))))

;; =============================================================================
;; Contracts (JVM only: the bb runtime loads this ns without malli)
;; =============================================================================

#?(:bb nil
   :clj
   (do
     (def Tokens
       "A token count as a request carries it."
       [:int {:min 0 :max 10000000}])

     (def Boost
       "Cut replies in a row; nil is none."
       [:maybe [:int {:min 0 :max 64}]])

     (def Cap
       "A model's output-token ceiling, as `model-cap` answers it."
       [:int {:min 1}])

     (def Model
       "A model id as a request names it, vendor prefix or not."
       [:maybe :string])

     (def Params
       "Request params, open: only :model and :max_tokens are read."
       [:map
        [:model {:optional true} Model]
        [:max_tokens {:optional true} [:maybe [:int {:min 1 :max 10000000}]]]])

     (def Body
       "An Anthropic request body, open: :max_tokens and :thinking are read."
       [:map
        [:max_tokens {:optional true} [:maybe Tokens]]
        [:thinking {:optional true}
         [:maybe [:map
                  [:type {:optional true} :string]
                  [:budget_tokens {:optional true} [:maybe Tokens]]]]]])

     (m/=> bare-model [:=> [:cat [:maybe [:or :string :keyword]]] [:maybe :string]])
     (m/=> known-model-cap [:=> [:cat Model] [:maybe Cap]])
     (m/=> model-cap [:=> [:cat Model] Cap])
     (m/=> boosted [:=> [:cat [:maybe [:int {:min 1 :max 10000000}]] Boost Cap] [:int {:min 1}]])
     (m/=> boost-params [:=> [:cat Params Boost] Params])
     (m/=> fit-thinking [:=> [:cat Body] Body])
     (m/=> read-timeout-ms [:=> [:cat [:maybe Tokens] [:int {:min 0}]] [:int {:min 0}]])))
