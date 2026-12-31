;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.llm.message-integrity
  "Canonical tool_use/tool_result integrity for an OpenRouter-shaped message
   vector — the single source of truth for 'is this array safe to send to
   Anthropic'.

   Anthropic rejects (HTTP 400) a request whose message array has either:
     - a dangling tool_call: an assistant tool_call id with no answering
       {:role \"tool\"} result, OR
     - an orphan tool_result: a {:role \"tool\"} message whose :tool_call_id
       matches no preceding assistant tool_call.

   Both are routinely introduced by KG-compression's sliding window
   (hive-agent.kg.reconstructor.window): a turn-cutoff can keep a tool result
   while dropping the assistant turn that requested it (→ orphan), or keep an
   assistant tool_call whose result fell outside the window (→ dangling).

   This ns provides:
     - `valid?` / `validate`  — the verifier (pure predicate / Result)
     - `normalize`            — repair to a guaranteed-balanced vector
     - `normalize-with-report`— repair + whether it had to + diagnosis
     - `tool-pair-diagnosis`  — read-only counts for human-facing surfaces

   `normalize` is the enforcement primitive: orphan results are dropped, and
   any tool_call left unanswered when its assistant block closes (next
   assistant/user/system message, or end of array) is closed with a synthetic
   tool result. It is idempotent: `(= m (normalize (normalize m)))`."
  (:require [hive-dsl.result :as r]
            [hive-agent.llm.message :as msg]
            [hive-agent.llm.schema :as schema]
            [malli.core :as m]))

;; =============================================================================
;; Tolerant accessors — messages may carry keyword or string keys
;; =============================================================================

(defn- mget [m k] (msg/mget m k))

(defn- role-of [m] (msg/role m))

(defn- tool-result? [m] (= "tool" (role-of m)))

(defn- tool-call-ids
  "Ordered tool-call ids declared on an assistant message; [] when there are
   none, and [] for every other role. Only an assistant turn can open a
   tool_use block, so only an assistant turn can leave one dangling."
  [m]
  (if (= "assistant" (role-of m))
    (->> (mget m :tool_calls)
         (keep #(or (:id %) (get % "id")))
         vec)
    []))

(defn tool-result-id
  "The tool_call_id a tool-result message answers, or nil."
  [m]
  (mget m :tool_call_id))

(def ^:private synthetic-result-content
  "[tool result unavailable — elided by context compaction]")

(defn- synthetic-result
  "A minimal, valid tool result closing an unanswered tool_call id."
  [id]
  {:role "tool" :tool_call_id id :content synthetic-result-content})

(defn- close-one
  "Drop the FIRST occurrence of `id` from the open-ids vector, order preserved.
   One result answers one call: an assistant turn may declare the same id twice,
   and removing every occurrence would leave the second synthetic result an
   orphan on the next pass — which is what broke idempotence."
  [id open]
  (let [[before after] (split-with #(not= id %) open)]
    (vec (concat before (rest after)))))

;; =============================================================================
;; Verifier — read-only
;; =============================================================================

(defn tool-pair-diagnosis
  "Set-based diagnosis over a message vector. Read-only. `:balanced?` true
   means tool pairing is not a 400 risk. Caps id samples at 8 for surfacing."
  [messages]
  (let [call-ids   (into #{} (mapcat tool-call-ids) messages)
        result-ids (into #{} (keep tool-result-id) (filter tool-result? messages))
        dangling   (vec (remove result-ids call-ids))
        orphan     (vec (remove call-ids result-ids))]
    {:message-count   (count messages)
     :tool-call-ids   (count call-ids)
     :tool-result-ids (count result-ids)
     :dangling-calls  (vec (take 8 dangling))
     :orphan-results  (vec (take 8 orphan))
     :balanced?       (and (empty? dangling) (empty? orphan))}))

(declare normalize)

(defn valid?
  "True iff `messages` is already in tool-pair normal form — i.e. normalize is
   a no-op. Stronger than `:balanced?`: also rejects ordering inversions a
   set-based check would miss."
  [messages]
  (= (vec messages) (normalize messages)))

(defn validate
  "Verifier as a Result. ok → the (already valid) messages. err
   `:messages/tool-pair-imbalance` → the diagnosis, for callers that want to
   fail loud rather than self-heal."
  [messages]
  (if (valid? messages)
    (r/ok (vec messages))
    (r/err :messages/tool-pair-imbalance (tool-pair-diagnosis messages))))

;; =============================================================================
;; Enforcement — repair to a guaranteed-balanced vector
;; =============================================================================

(defn normalize
  "Return a tool-pair-balanced copy of `messages`. Pure, order-preserving,
   idempotent. Drops orphan tool results; closes any tool_call left
   unanswered at its block boundary with a synthetic result. `open` tracks the
   unanswered ids of the current assistant block, flushed before the next
   assistant/user/system message and at end of array."
  [messages]
  (loop [in   (vec messages)
         out  []
         open []]                       ;; unanswered ids from the current block
    (if (empty? in)
      (into out (map synthetic-result) open)   ;; flush trailing dangling
      (let [m    (first in)
            role (role-of m)]
        (cond
          (= "tool" role)
          (let [id (tool-result-id m)]
            (if (some #{id} open)
              (recur (rest in) (conj out m) (close-one id open))
              (recur (rest in) out open)))      ;; orphan result → drop

          (= "assistant" role)
          (let [flushed (into out (map synthetic-result) open)]  ;; close prior block
            (recur (rest in) (conj flushed m) (tool-call-ids m)))

          :else                                  ;; user / system / other
          (let [flushed (into out (map synthetic-result) open)]
            (recur (rest in) (conj flushed m) [])))))))

(defn normalize-with-report
  "normalize + observability. Returns
   {:messages <balanced> :repaired? <bool> :diagnosis <pre-repair diagnosis>}.
   `:repaired?` is true when the input was not already in normal form."
  [messages]
  (let [normalized (normalize messages)
        repaired?  (not= (vec messages) normalized)]
    {:messages   normalized
     :repaired?  repaired?
     :diagnosis  (when repaired? (tool-pair-diagnosis messages))}))

;; =============================================================================
;; Contracts — inert data until a scoped malli.instrument enables them
;; =============================================================================

(m/=> tool-pair-diagnosis
      [:=> [:cat [:sequential :any]] schema/ToolPairDiagnosis])
(m/=> valid? [:=> [:cat [:sequential :any]] :boolean])
(m/=> normalize [:=> [:cat [:sequential :any]] [:vector :any]])
(m/=> normalize-with-report
      [:=> [:cat [:sequential :any]]
       [:map {:closed true}
        [:messages [:vector :any]]
        [:repaired? :boolean]
        [:diagnosis [:maybe schema/ToolPairDiagnosis]]]])
