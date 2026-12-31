(ns hive-agent.compress.observations
  "The way back from compression: every tool result a strategy shortens or
   evicts is kept here verbatim under a stable handle, and the model fetches it
   with the `context_retrieve` tool.

   Why it exists (measured 2026-09-15, an earlier design decision): arrival
   compression saved ~32% in replay but ~10% live, because the agent re-ran the
   command or re-read the file it came from to get the elided bytes back. An
   elision that names a cheap, exact way back lets it fetch one span instead of
   redoing the whole call (ARC, arXiv 2607.25066).

   Handles are derived from the tool_call_id, so the same result always gets the
   same handle and a stub never has to be rewritten. The store is per agent and
   bounded: the oldest agents are dropped first."
  (:require [clojure.string :as str]
            [hive-agent.compress.tool-output :as tool-output]
            [hive-agent.compress.stats :as stats]
            [hive-agent.compress.schema :as schema]
            [malli.core :as m]))

(def max-agents
  "How many agents' observations are kept before the oldest are dropped."
  64)

(defonce ^:private registry
  ;; {:order [agent-id ...]
  ;;  :by-agent {agent-id {:handles [h ...] :texts {h text} :chars n}}}
  (atom {:order [] :by-agent {}}))

(defn handle
  "Stable short handle for a tool result, from its tool_call_id: 48 bits of
   SHA-1, so two calls in one agent's bounded store collide with odds near
   256^2 / 2^49. `put!` still re-keys a collision rather than overwrite."
  [tool-call-id]
  (let [md (java.security.MessageDigest/getInstance "SHA-1")
        bs (.digest md (.getBytes (str tool-call-id) "UTF-8"))]
    (str "o" (apply str (map #(format "%02x" (bit-and % 0xff)) (take 6 bs))))))

(def limits
  "Per-agent bounds: at most `:max-handles` originals and `:max-chars` chars of
   them. Past either, the oldest originals are dropped first; the newest one is
   always kept, however large. A dropped handle answers with the usual
   no-stored-output error, so the model falls back to re-running the call."
  {:max-handles 256
   :max-chars   2000000})

(defn free-handle
  "The handle `text` is kept under in `texts` ({handle text}): `h` itself unless
   a DIFFERENT text already sits there (a hash collision between two calls),
   then the first of h-2, h-3, ... that is free or already holds `text`."
  [texts h text]
  (some (fn [c] (let [t (get texts c)] (when (or (nil? t) (= t text)) c)))
        (cons h (map #(str h "-" %) (iterate inc 2)))))

(defn store-text
  "`slot` ({:handles [h ...] :texts {h text} :chars n}, oldest first) with
   `text` kept under `h`, then trimmed oldest-first to `limits`. Storing a
   handle that is already there changes nothing."
  [slot h text {:keys [max-handles max-chars]}]
  (let [slot (or slot {:handles [] :texts {} :chars 0})]
    (if (contains? (:texts slot) h)
      slot
      (loop [s {:handles (conj (:handles slot) h)
                :texts   (assoc (:texts slot) h text)
                :chars   (+ (:chars slot) (count text))}]
        (if (and (> (count (:handles s)) 1)
                 (or (> (count (:handles s)) max-handles) (> (:chars s) max-chars)))
          (let [old (first (:handles s))]
            (recur {:handles (subvec (:handles s) 1)
                    :texts   (dissoc (:texts s) old)
                    :chars   (- (:chars s) (count (get (:texts s) old)))}))
          s)))))

(defn- remember
  "Registry with `text` kept for `agent-id` near handle `h`; the handle actually
   used is left under ::placed for `put!` to answer."
  [{:keys [order by-agent]} agent-id h text]
  (let [known?   (contains? by-agent agent-id)
        order    (if known? order (conj order agent-id))
        slot     (get by-agent agent-id)
        placed   (free-handle (:texts slot) h text)
        by-agent (assoc by-agent agent-id (store-text slot placed text limits))
        excess   (max 0 (- (count order) max-agents))]
    {:order    (subvec order excess)
     :by-agent (apply dissoc by-agent (take excess order))
     ::placed  placed}))

(defn put!
  "Keep `text` for `agent-id` under handle `h`. Answers the handle it is kept
   under: `h`, or `h-N` when a different text already holds `h`. Callers must
   name the answered handle in their marker or stub."
  [agent-id h text]
  (::placed (swap! registry remember agent-id h (str text))))

(defn fetch
  "The text kept for `agent-id` under `h`, or nil."
  [agent-id h]
  (get-in @registry [:by-agent agent-id :texts h]))

(declare options)

(defn clear!
  "Drop everything kept for `agent-id` (observations, retrieve options and
   compression stats), or every agent's observations and options when called
   with no args. A run's exit calls the one-arg form."
  ([] (reset! registry {:order [] :by-agent {}}) (reset! options {}))
  ([agent-id]
   (swap! options dissoc agent-id)
   (stats/clear! agent-id)
   (swap! registry (fn [r] (-> r
                               (update :order (fn [o] (vec (remove #{agent-id} o))))
                               (update :by-agent dissoc agent-id))))))

(def max-chars
  "Upper bound on one retrieve answer, so a retrieve cannot put back more than a
   few thousand tokens at once. The answer says how to page past it."
  16000)

(def narrow-lines
  "A request spanning at most this many lines, or carrying a pattern, is answered
   with exact lines even under `:whole-text :digest`."
  60)

(defn- digest
  "Head, tail and failure-looking lines of `lines`, with one marker per elided
   run: what a whole-text request gets under `:whole-text :digest`."
  [lines]
  (tool-output/elide-middle lines {:head 10 :tail 10 :anomalies 40
                                   :pattern (get tool-output/anomaly-patterns :extended)}))

(defn needles
  "The lower-cased substrings a `pattern` names. Models write regex-style
   alternation (`FAIL|Total\\(\\)|want`, measured 2026-10-07), so `|` separates
   alternatives and backslash escapes are dropped. Nil when there is none."
  [pattern]
  (some->> (str/lower-case (str pattern))
           (partition-by #(= \| %))
           (map #(apply str (remove #{\\} %)))
           (remove #(or (str/blank? %) (every? #{\|} %)))
           seq
           vec))

(defn render
  "What `context_retrieve` answers for `text`: the 1-based inclusive line range
   `start`..`end` (whole text when absent), keeping only lines containing any
   of `pattern`'s `needles` (case-insensitive) when one is given. Each line
   carries its number so a follow-up can page precisely. Capped at `:limit`
   chars (default `max-chars`).

   With `:whole-text :digest`, a request with no pattern spanning more than
   `narrow-lines` lines is answered with a digest (head, tail, failure-looking
   lines) instead of the text: measured 2026-10-07, a model offered the way back
   fetched the WHOLE output every time, re-inflating what was compressed."
  [text {:keys [start end pattern limit whole-text]}]
  (let [lines   (str/split-lines (or text ""))
        n       (count lines)
        start   (max 1 (long (or start 1)))
        end     (min n (long (or end n)))
        needle  (needles pattern)
        hit?    (fn [l] (let [l (str/lower-case l)] (some #(str/includes? l %) needle)))
        cap     (long (or limit max-chars))]
    (if (and (= :digest whole-text) (nil? needle) (> (inc (- end start)) narrow-lines))
      (let [body (str/join "\n" (digest (subvec (vec lines) (dec (min start (max n 1))) end)))]
        (str "[" n " lines; digest of lines " start ".." end
             " (head, tail, failure-looking lines). For exact lines ask again with pattern "
             "or a start_line/end_line window of at most " narrow-lines " lines]\n"
             (if (> (count body) cap) (str (subs body 0 cap) "\n[digest truncated]") body)))
      (let [picked (->> (map-indexed (fn [i l] [(inc i) l]) lines)
                        (filter (fn [[i _]] (<= start i end)))
                        (filter (fn [[_ l]] (or (nil? needle) (hit? l)))))
            out    (StringBuilder.)
            shown  (reduce (fn [k [i l]]
                             (let [row (str i ": " l "\n")]
                               (if (> (+ (.length out) (count row)) cap)
                                 (reduced k)
                                 (do (.append out row) (inc k)))))
                           0 picked)
            more   (- (count picked) shown)]
        (str "[" n " lines" (when needle (str ", " (count picked) " matching")) "]\n"
             out
             (when (pos? more)
               (str "[" more " more lines; ask again with start_line after the last number shown]")))))))

(defonce ^:private options
  ;; {agent-id {:limit n :whole-text :digest}}, set by the strategy that stores originals
  (atom {}))

(defn configure!
  "Set how `context_retrieve` answers for `agent-id`: `:max-chars` caps one
   answer, `:whole-text :digest` answers wide unfiltered requests with a digest.
   Idempotent; nil options leave the defaults."
  [agent-id {:keys [max-chars whole-text]}]
  (swap! options assoc agent-id (cond-> {}
                                  max-chars  (assoc :limit (long max-chars))
                                  whole-text (assoc :whole-text (keyword whole-text)))))

(defn retrieve
  "Answer a `context_retrieve` call for `agent-id`: {:content s} or {:error s}."
  [agent-id {:keys [handle start_line end_line pattern]}]
  (if-let [text (fetch agent-id (str handle))]
    {:content (render text (merge (get @options agent-id)
                                  {:start start_line :end end_line :pattern pattern}))}
    {:error (str "context_retrieve: no stored output under handle " (pr-str handle)
                 "; it was never stored or has been dropped to bound memory. "
                 "Handles appear in markers as o followed by 12 hex digits; "
                 "re-run the original call if the handle is gone")}))

(defn tool-handler
  "The `context_retrieve` native tool, (fn [ctx args]): reads only the calling
   agent's own observations, never the filesystem."
  [ctx args]
  (retrieve (:agent-id ctx) args))

(def tool-schema
  "OpenAI-format schema for `context_retrieve`. Not in the default native set:
   a run opts in by advertising it, because it is only useful when a context
   strategy is storing originals."
  {:type "function"
   :function {:name "context_retrieve"
              :description (str "Get back the full text of a tool output that was shortened or evicted "
                                "from your context. Use the handle shown in the [output shortened ...] or "
                                "[§handle ...] marker. Prefer a line range or a pattern over the whole text.")
              :parameters {:type "object"
                           :properties {:handle {:type "string"
                                                 :description "Handle from the marker, e.g. o1a2b3c4d5e6f"}
                                        :start_line {:type "integer"
                                                     :description "First line, 1-based (optional)"}
                                        :end_line {:type "integer"
                                                   :description "Last line, inclusive (optional)"}
                                        :pattern {:type "string"
                                                  :description "Keep only lines containing this text, case-insensitive (optional)"}}
                           :required ["handle"]}}})

(defn marker
  "The line appended to a shortened result that names its way back. `:terse`
   steers toward a targeted fetch instead of the whole text."
  ([h before-tokens after-tokens] (marker h before-tokens after-tokens :full))
  ([h before-tokens after-tokens style]
   (if (= :terse style)
     (str "[shortened " before-tokens " -> " after-tokens " tokens; elided lines are passing/"
          "repetitive. Exact lines: context_retrieve {\"handle\":\"" h "\",\"pattern\":\"...\"} "
          "or a start_line/end_line window]")
     (str "[output shortened " before-tokens " -> " after-tokens " tokens. Full text: "
          "context_retrieve {\"handle\":\"" h "\"} with optional start_line, end_line, "
          "pattern (substring filter)]"))))

(m/=> handle [:=> [:cat :any] schema/Handle])

(m/=> free-handle [:=> [:cat [:maybe [:map-of :string :any]] :string :any] :string])

(m/=> store-text [:=> [:cat [:maybe schema/Slot] :string :string schema/Limits] schema/Slot])

(m/=> put! [:=> [:cat :any :string :any] :string])

(m/=> fetch [:=> [:cat :any :any] [:maybe :string]])

(m/=> clear! [:function [:=> [:cat] :any] [:=> [:cat :any] :any]])

(m/=> needles [:=> [:cat [:maybe :string]] [:maybe [:vector :string]]])

(m/=> render [:=> [:cat [:maybe :string] [:maybe schema/RenderOpts]] :string])

(m/=> configure! [:=> [:cat :any [:maybe [:map [:max-chars {:optional true} [:maybe :int]]
                                               [:whole-text {:optional true} [:maybe [:or :keyword :string]]]]]]
                  :any])

(m/=> retrieve [:=> [:cat :any [:maybe [:map]]] schema/RetrieveAnswer])

(m/=> tool-handler [:=> [:cat [:maybe [:map]] [:maybe [:map]]] schema/RetrieveAnswer])

(m/=> marker [:function
              [:=> [:cat :string :int :int] :string]
              [:=> [:cat :string :int :int :keyword] :string]])
