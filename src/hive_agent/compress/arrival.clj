(ns hive-agent.compress.arrival
  "Arrival (live-zone) compression of one tool batch: each result is compressed
   once, as it is produced and before it is appended to history. Nothing already
   sent is rewritten, so the provider's cached prefix stays intact; only the
   newest results are ever shorter than what the tool printed.

   Shared by both loops. The JVM loop (hive-agent.loop.turn.tool-step) calls
   `compress-results` with its compress-opts' :tool-output. The bb loop takes
   the gene from the spawn config through `compressor`
   (hive-agent.loop.bb-agentic/make-tool-executor), and the tool bridge applies
   it to the batch it ran, BEFORE the piggyback (messages to the ling) is
   appended to the last result, so a message is never elided.

   The gene is the spawn's `:tool-output`: a map of
   hive-agent.compress.tool-output parameters over its starting levels (`{}` is
   the starting levels themselves). Anything else, absent included, leaves it
   off: a run compresses nothing unless it asked to.

   Prior (live-zone arm): pass rate held while input tokens fell 10% (deepseek)
   to 84% (luna).

   A shortened result carries what its tool printed as metadata (`original`
   reads it back, `append-content` keeps both in step), so the transcript store
   records the original while the model sees the compressed text."
  (:require [clojure.data.json :as json]
            [hive-agent.compress.observations :as observations]
            [hive-agent.compress.tool-output :as tool-output]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Calculations
;; =============================================================================

(defn- call-args
  "The string argument values of a tool call, the terms query-aware elision
   may keep lines for."
  [call]
  (let [a (get-in call [:function :arguments])
        v (if (string? a) (try (json/read-str a) (catch Exception _ a)) a)]
    (if (map? v) (filter string? (vals v)) [(str v)])))

(defn compress-results
  "Tool results as they will enter history under arrival compression with
   `params`. Each result is matched to its call by id, for the tool name and the
   argument values the compressor may keep lines for. Answers
   {:results [...] :before n :after n} in estimated tokens. A result whose
   content is not a string (a block vector) passes through uncounted.

   With `:retrieve? true` in `params` and an `agent-id`, every result that was
   shortened keeps its original in hive-agent.compress.observations and ends
   with a marker naming the `context_retrieve` handle that brings it back. A
   `:retrieve` map ({:max-chars n :whole-text :digest}) configures how retrieve
   answers for this agent and switches to the terse, targeted marker."
  ([params tool-calls tool-results] (compress-results params tool-calls tool-results nil))
  ([params tool-calls tool-results agent-id]
   (let [retrieve? (and agent-id (:retrieve? params))
         ropts     (when retrieve? (:retrieve params))
         _         (when (map? ropts) (observations/configure! agent-id ropts))
         style     (if (map? ropts) :terse :full)
         params    (merge tool-output/starting-levels (dissoc params :retrieve? :retrieve))
         calls     (into {} (map (juxt :id identity)) tool-calls)
         outs      (mapv (fn [tr]
                           (if-not (string? (:content tr))
                             [tr {:before-tokens 0 :after-tokens 0}]
                             (let [call (get calls (:tool_call_id tr))
                                   out  (tool-output/compress params (get-in call [:function :name])
                                                              (:content tr) (when call (call-args call)))
                                   text (if (and retrieve? (:compressed? out))
                                          (let [h (observations/put! agent-id
                                                                     (observations/handle (:tool_call_id tr))
                                                                     (:content tr))]
                                            (str (:content out) "\n"
                                                 (observations/marker h (:before-tokens out) (:after-tokens out) style)))
                                          (:content out))]
                               [(assoc tr :content text) out])))
                         tool-results)]
     {:results (mapv first outs)
      :before  (reduce + 0 (map (comp :before-tokens second) outs))
      :after   (reduce + 0 (map (comp :after-tokens second) outs))})))

(defn original
  "`tool-result` with the content its tool printed: the original a shortened
   result carries as metadata, else the result unchanged. Pure."
  [tool-result]
  (if-let [o (::original (meta tool-result))]
    (assoc tool-result :content o)
    tool-result))

(defn append-content
  "`tool-result` with `text` appended to its :content, and to the original it
   carries when it was shortened, so the two stay in step. Pure."
  [tool-result text]
  (cond-> (update tool-result :content str text)
    (::original (meta tool-result)) (vary-meta update ::original str text)))

(defn keep-originals
  "`compressed` (results in call order) with each one whose text differs from
   its `originals` counterpart carrying that original as metadata. Pure."
  [originals compressed]
  (mapv (fn [o c]
          (if (= (:content o) (:content c))
            c
            (vary-meta c assoc ::original (:content o))))
        originals compressed))

(defn params-of
  "The arrival-compression parameters spawn config `cfg` turns on: its
   :tool-output when that is a map, else nil (the gene is off). Pure."
  [cfg]
  (let [p (:tool-output cfg)]
    (when (map? p) p)))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn compressor
  "The arrival gene of spawn config `cfg`: `(fn [tool-calls results] ->
   results)` that compresses one batch on arrival (`compress-results` with
   `params-of`, originals kept for context_retrieve under the cfg's :agent-id
   when the params ask), or nil when the gene is off. Each shortened result
   carries its original as metadata (`original`). Never throws into the turn:
   a compression that fails hands the batch back unchanged."
  [cfg]
  (when-let [params (params-of cfg)]
    (let [agent-id (:agent-id cfg)]
      (fn arrive [tool-calls results]
        (try
          (let [results (vec results)
                {out :results :keys [before after]}
                (compress-results params tool-calls results agent-id)]
            (when (< after before)
              (log/info "[arrival] tool output compressed on arrival"
                        {:agent-id agent-id :results (count results)
                         :before-tokens before :after-tokens after}))
            (keep-originals results out))
          (catch Throwable t
            (log/warn t "[arrival] compression failed; batch kept as is" {:agent-id agent-id})
            results))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private ToolResults [:maybe [:sequential :map]])

(def ^:private Compressed
  [:map [:results [:vector :map]] [:before :int] [:after :int]])

(m/=> compress-results
      [:function
       [:=> [:cat :map [:maybe [:sequential :map]] ToolResults] Compressed]
       [:=> [:cat :map [:maybe [:sequential :map]] ToolResults :any] Compressed]])

(m/=> original [:=> [:cat :map] :map])

(m/=> append-content [:=> [:cat :map :string] :map])

(m/=> keep-originals [:=> [:cat [:sequential :map] [:sequential :map]] [:vector :map]])

(m/=> params-of [:=> [:cat [:maybe :map]] [:maybe :map]])

(m/=> compressor [:=> [:cat [:maybe :map]] [:maybe ifn?]])
