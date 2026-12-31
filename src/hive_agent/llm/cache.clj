;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.cache
  "Prompt-cache POLICY, the one owner of where a `cache_control` marker goes.

   A cached prefix is only worth what it SHARES with the next request, so the
   policy is stated once, here, and every wire that honours a marker reads it:
   the Anthropic codec, and the OpenAI-compatible body for providers that pass
   the marker through to an Anthropic-family model.

   Two kinds of breakpoint, and they want different things:

   - STABLE prefix (tools, then system). Written once per session and read on
     every later turn. It carries the policy `:ttl`, so an operator can buy the
     1h cache for a loop whose tool calls outlast the 5-minute default.
   - ROLLING breakpoints inside the conversation. Rewritten every turn, so they
     stay on the 5-minute default: a 1h write costs 2x base where a 5m write
     costs 1.25x, and a marker that will be superseded next turn never lives
     long enough to earn the difference.

   The rolling set is `tail? + history-breakpoints`. The TAIL marker is the one
   that makes an agentic loop incremental: without it the newest turn, usually
   the largest, since tool output lands there, is re-read at full price on
   every subsequent call, because the newest marker sits a turn behind. With it,
   turn N writes the delta at 1.25x and turn N+1 reads the whole prefix at 0.1x.

   Anthropic rejects more than `:max-breakpoints` (4) markers per request
   (BB-LING-400). The budget is explicit rather than emergent: the caller asks
   `message-budget` what is left after the stable prefix and hands that number
   to `mark-messages`, which never exceeds it.

   Pure, no I/O, no state."
  (:require [malli.core :as m]))

;; =============================================================================
;; Policy
;; =============================================================================

(def Ttl
  "Cache lifetime for the STABLE prefix. `:5m` is Anthropic's default (1.25x
   write, 0.1x read); `:1h` costs 2x to write and needs the extended-TTL beta."
  [:enum :5m :1h])

(def Policy
  "Where markers go and how many. `:history-breakpoints` counts ROLLING
   breakpoints behind the tail; `:max-breakpoints` is the API's hard ceiling,
   not a preference."
  [:map {:closed true}
   [:enabled? :boolean]
   [:ttl Ttl]
   [:tail? :boolean]
   [:history-breakpoints :int]
   [:max-breakpoints :int]])

(def default-policy
  "1 tools + 1 system + 1 tail + 1 history = the 4 Anthropic allows."
  {:enabled?            true
   :ttl                 :5m
   :tail?               true
   :history-breakpoints 1
   :max-breakpoints     4})

(def extended-ttl-beta
  "Beta header required before a `:ttl \"1h\"` marker is accepted."
  "extended-cache-ttl-2025-04-11")

(defn policy
  "Fold a caller's partial policy over the default. `nil` is the default, and
   `false`, the shape a caller reaches for to turn caching off, disables it."
  [p]
  (cond
    (nil? p)     default-policy
    (false? p)   (assoc default-policy :enabled? false)
    (true? p)    default-policy
    (map? p)     (merge default-policy p)
    :else        default-policy))

(defn extended-ttl?
  "True when this policy will emit a 1h marker, so the caller must send the beta."
  [p]
  (let [{:keys [enabled? ttl]} (policy p)]
    (and enabled? (= :1h ttl))))

;; =============================================================================
;; Markers
;; =============================================================================

(def ^:private five-minute-marker {:cache_control {:type "ephemeral"}})
(def ^:private one-hour-marker {:cache_control {:type "ephemeral" :ttl "1h"}})

(defn stable-marker
  "The marker for the tools/system prefix, the only one that honours `:ttl`."
  [p]
  (if (= :1h (:ttl (policy p))) one-hour-marker five-minute-marker))

(defn rolling-marker
  "The marker for conversation breakpoints. Always 5m: it is superseded next
   turn, so the 1h write premium buys nothing."
  [_p]
  five-minute-marker)

;; =============================================================================
;; Budget
;; =============================================================================

(defn message-budget
  "How many markers are left for the conversation once the stable prefix has
   taken its own. `:system-markers` is what the system array ACTUALLY carries,
   which is 2 when the system prompt is split into a byte-identical head and a
   volatile tail; it falls back to `:system?` for callers that place at most
   one. Never negative."
  [p {:keys [system? tools? system-markers]}]
  (let [{:keys [max-breakpoints]} (policy p)
        stable (+ (or system-markers (if system? 1 0))
                  (if tools? 1 0))]
    (max 0 (- max-breakpoints stable))))

;; =============================================================================
;; Marking, Anthropic wire shape
;; =============================================================================

(defn- mark-last-block
  "Merge `mk` into the last content block of the message at `i`. nil when that
   message carries no block array, the caller then spends no budget on it."
  [messages i mk]
  (let [content (:content (nth messages i))]
    (when (and (sequential? content) (seq content))
      (assoc-in (vec messages) [i :content]
                (update (vec content) (dec (count content)) merge mk)))))

(defn- boundary?
  "True when index `i` is a user message answered by an assistant turn, the
   last point of a completed exchange, and so a prefix worth caching."
  [messages i n]
  (and (= "user" (:role (nth messages i)))
       (< (inc i) n)
       (= "assistant" (:role (nth messages (inc i))))))

(defn mark-system
  "Mark the LAST system block. Anthropic caches the prefix UP TO a marker, so
   one breakpoint at the end of the system array caches tools+system whole.

   `stable-upto` is the index of the block that ENDS the byte-identical head.
   It earns a breakpoint of its own, because every block behind it is rewritten
   when the agent recompresses its context, and a head with no marker of its own
   is rewritten with them."
  ([blocks p] (mark-system blocks p nil))
  ([blocks p stable-upto]
   (let [{:keys [enabled?]} (policy p)]
     (if (and enabled? (seq blocks))
       (let [v      (vec blocks)
             last-i (dec (count v))
             mk     (stable-marker p)]
         (-> (cond-> v
               (and (int? stable-upto) (<= 0 stable-upto) (< stable-upto last-i))
               (update stable-upto merge mk))
             (update last-i merge mk)))
       blocks))))

(defn mark-tools
  "Mark the LAST tool definition. Tools sit at the very front of the Anthropic
   prefix, so this breakpoint is the cheapest one in the request, and the
   first thing a changed tool set invalidates."
  [tools p]
  (let [{:keys [enabled?]} (policy p)]
    (if (and enabled? (seq tools))
      (let [v (vec tools)]
        (update v (dec (count v)) merge (stable-marker p)))
      tools)))

(defn- mark-rolling
  "Place the rolling markers walking BACK from `:start`: each index the
   predicate `:admit?` admits takes a marker when `:mark-fn` finds one to
   place, and at most `:budget` indices are marked. Returns
   [messages' marked-count]."
  [messages {:keys [start budget admit? mark-fn]}]
  (loop [i start, marked 0, acc messages]
    (if (or (< i 0) (>= marked budget))
      [acc marked]
      (if (admit? acc i)
        (if-let [m (mark-fn acc i)]
          (recur (dec i) (inc marked) m)
          (recur (dec i) marked acc))
        (recur (dec i) marked acc)))))

(defn- roll-fn
  "The rolling-marker walk described as data: from index `:start`, mark at
   most `:budget` indices that `:admit?` allows, placing what `:mark-fn`
   returns."
  [start budget admit? mark-fn]
  {:start start :budget budget :admit? admit? :mark-fn mark-fn})

(defn mark-messages
  "Place at most `budget` rolling markers: the tail first (so the newest turn
   is written to cache instead of re-read next turn), then the most recent
   completed exchanges, newest first.

   Returns `messages` untouched when caching is off or the budget is zero."
  [messages p budget]
  (let [{:keys [enabled? tail? history-breakpoints]} (policy p)
        msgs (vec messages)
        n    (count msgs)]
    (if (or (not enabled?) (zero? n) (<= budget 0))
      messages
      (let [mk (rolling-marker p)
            [msgs' used] (if tail?
                           (if-let [m (mark-last-block msgs (dec n) mk)]
                             [m 1]
                             [msgs 0])
                           [msgs 0])
            history-budget (min (- budget used) history-breakpoints)]
        (first (mark-rolling msgs'
                             (roll-fn (- n 2) history-budget
                                      (fn [acc i] (boundary? acc i n))
                                      (fn [acc i] (mark-last-block acc i mk)))))))))

;; =============================================================================
;; Marking, OpenAI-compatible wire shape
;; =============================================================================
;;
;; An OpenAI-compatible gateway that fronts an Anthropic model (OpenRouter) is
;; the one place where the OpenAI shape carries a marker: content becomes a
;; block array and `cache_control` rides the block. The system run, the TAIL
;; whatever its role, and the most recent user messages are marked here. A
;; `tool` message is translated into a tool_result block by the gateway; the
;; marker was once feared not to survive that undocumented translation, and
;; the fear was MEASURED FALSE on 2026-09-15 (see `mark-openai-messages`), so
;; the tail is marked like any other tail. In an agentic loop the tail usually
;; IS a tool result, which is what makes the newest turn cacheable on this
;; wire instead of re-read at full price on every call.

(defn- ->blocks
  "OpenAI string content as a one-block array. nil for anything else, a
   caller must not spend budget on a shape it cannot mark."
  [content]
  (cond
    (string? content)     (when-not (= "" content) [{:type "text" :text content}])
    (sequential? content) (when (seq content) (vec content))
    :else                 nil))

(defn- mark-openai-message
  "Mark the last content block of message `i`, lifting string content to a
   block array first. nil when the message has nothing markable."
  [messages i mk]
  (when-let [blocks (->blocks (:content (nth messages i)))]
    (assoc-in (vec messages) [i :content]
              (update blocks (dec (count blocks)) merge mk))))

(defn- leading-system-run
  "How many messages at the FRONT of `msgs` carry the system role. A split
   system prompt reaches this wire as a stable message followed by a volatile
   one, so the run, not index 0, is what the stable prefix spans."
  [msgs]
  (count (take-while #(= "system" (:role %)) msgs)))

(defn- mark-openai-stable
  "Mark the stable prefix: the leading run of system messages. Both ends of the
   run take a marker when it is longer than one message. Returns [messages'
   marked-count]."
  [msgs run smk]
  (let [idxs (cond-> []
               (pos? run) (conj 0)
               (> run 1)  (conj (dec run)))]
    (reduce (fn [[acc used] i]
              (if-let [m (mark-openai-message acc i smk)]
                [m (inc used)]
                [acc used]))
            [msgs 0]
            idxs)))

(defn- openai-user-above-stable?
  "True when index I is a user message the rolling walk may mark. The walk
   stops above the stable prefix RUN: the system run has taken its markers."
  [run acc i]
  (and (>= i run) (= "user" (:role (nth acc i)))))

(defn mark-openai-messages
  "Mark the system prefix, the TAIL whatever its role, and the most recent
   user messages of an OpenAI-shaped array, within `:max-breakpoints`.

   The tail is marked WHATEVER its role, `tool` included. It used to be
   excluded, on the grounds that the gateway rewrites a tool message into a
   tool_result block and no published contract says the marker survives the
   rewrite. It does. Measured 2026-09-15 against an Anthropic model through
   OpenRouter, two arms byte-identical but for that one marker, reading
   `usage.prompt_tokens_details.cached_tokens` on the second call:

       tool message marked     cached 11024 of an 11041-token prompt
       tool message untouched  cached  6172   (the system span alone)

   4852 tokens, the whole newest turn, re-read at full price on every turn for
   want of one marker. In an agentic loop the newest turn IS the tool output
   and is usually the largest single span, which is why the tail takes a
   breakpoint of its own instead of waiting for some later user message to
   cover it.

   The stable prefix is the LEADING RUN of system messages, not index 0 alone.
   A split system prompt arrives here as a byte-identical head followed by a
   volatile tail, and both ends of that run take a breakpoint: the head so it
   survives a rewritten tail, the tail so it is read rather than re-sent on
   every turn until the next rewrite.

   Index 0 is walked like any other when the array opens on something else: a
   history that starts with the user's task would otherwise leave its most
   stable span, the task itself, outside every cached prefix.

   Applied only where the provider registry says the marker is passed through
   to an Anthropic-family model; every other provider gets the array untouched."
  [messages p]
  (let [{:keys [enabled? max-breakpoints history-breakpoints tail?]} (policy p)
        msgs (vec messages)
        n    (count msgs)
        run  (leading-system-run msgs)]
    (if (or (not enabled?) (zero? n))
      messages
      (let [mk         (rolling-marker p)
            [acc used] (mark-openai-stable msgs run (stable-marker p))
            [acc used] (if tail?
                         (if-let [m (mark-openai-message acc (dec n) mk)]
                           [m (inc used)]
                           [acc used])
                         [acc used])
            budget     (min (- max-breakpoints used) history-breakpoints)
            walk       (roll-fn (- n 2) budget
                                (partial openai-user-above-stable? run)
                                (fn [acc i] (mark-openai-message acc i mk)))]
        (first (mark-rolling acc walk))))))

;; =============================================================================
;; Observability
;; =============================================================================

(defn marker-count
  "How many `cache_control` markers a seq of blocks or messages carries.
   Counts blocks inside a message's content array as well as the items
   themselves, so it reads a tools vector, a system array or a message array."
  [xs]
  (reduce (fn [acc x]
            (+ acc
               (if (:cache_control x) 1 0)
               (let [c (:content x)]
                 (if (sequential? c) (count (filter :cache_control c)) 0))))
          0
          xs))

;; =============================================================================
;; Contracts, inert data until a scoped malli.instrument enables them
;; =============================================================================

(m/=> policy [:=> [:cat :any] Policy])
(m/=> extended-ttl? [:=> [:cat :any] :boolean])
(m/=> message-budget [:=> [:cat :any :map] :int])
(m/=> mark-messages [:=> [:cat [:sequential :map] :any :int] [:sequential :map]])
(m/=> mark-openai-messages [:=> [:cat [:sequential :map] :any] [:sequential :map]])
(m/=> marker-count [:=> [:cat [:sequential :map]] :int])
