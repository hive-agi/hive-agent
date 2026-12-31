(ns hive-agent.loop.repeat-break
  "Repeat-break: a model stuck re-issuing a tool call that keeps failing.

   Two guards share this vocabulary:

   - The bb-ling kernel counts a FAILURE STREAK: consecutive responses whose
     tool calls ALL failed, IDENTICAL to the response before (same tools, same
     arguments, same error). A response with no call, a call that succeeded,
     or a different call / different error ends the streak. A model that
     retries a failing call with a fix in its arguments is making progress;
     one that sends the very call that just failed, and gets the very same
     error, is not.
   - The JVM loop's tool step counts identical text-less single calls
     (`call-signature`), whatever their result.

   Tool results reach the kernel as metadata on the response
   (`with-tool-results`, attached by the llm-fn that ran them); a result is a
   failure when its content starts with `failure-prefix`, the tool bridge's
   convention (hive-agent.tools.bridge/format-result).

   A threshold of N trips the guard at a streak of N; 0 (or nil) disables it.

   Stratification: L0 vocabulary, L1 calculations. No I/O, no atoms. The
   streak is a fold over the turn history (`streak`), and `step` is that
   fold's step function, so a loop can carry it incrementally and a boundary
   can rebuild it from a transcript; both reach the same value. Runs under
   the JVM and babashka."
  (:require [clojure.string :as str]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; L0: Vocabulary
;; =============================================================================

(def default-threshold
  "Identical calls in a row that end a run when nothing configures otherwise."
  3)

(def blocked-reason
  "The :reason a repeat-break's :blocked shout carries."
  :repeat-break)

(def failure-prefix
  "How a failed tool result's content begins (the tool bridge's convention)."
  "Error:")

(def tool-results-key
  "Response metadata key holding the {:role \"tool\"} result messages of the
   response's tool calls."
  ::tool-results)

(def empty-streak
  "No streak: the fold's seed."
  {:signature nil :count 0})

;; =============================================================================
;; L1: Calculations
;; =============================================================================

(defn with-tool-results
  "`response` carrying the result messages of its tool calls as metadata.
   Pure."
  [response results]
  (if (seq results)
    (vary-meta response assoc tool-results-key (vec results))
    response))

(defn tool-results
  "The tool result messages `response` carries, or nil. Pure."
  [response]
  (get (meta response) tool-results-key))

(defn call-signature
  "The single tool call of a text-less response as [name arguments], or nil
   when the response has text or does not make exactly one call. Pure."
  [response]
  (let [calls (:tool_calls response)]
    (when (and (str/blank? (:content response)) (= 1 (count calls)))
      (let [f (:function (first calls))]
        [(:name f) (:arguments f)]))))

(defn failed-result?
  "True when a tool result message reports a failure. Pure."
  [result]
  (str/starts-with? (str (:content result)) failure-prefix))

(defn failure-signature
  "The response's calls as [[name arguments error] ...] when it made tool
   calls and every one of them failed, else nil. A call is paired with its
   result by :tool_call_id. Pure."
  [response]
  (let [by-id (into {} (map (juxt :tool_call_id identity)) (tool-results response))
        sig   (mapv (fn [{:keys [id function]}]
                      (let [result (get by-id id)]
                        (when (and result (failed-result? result))
                          [(:name function) (:arguments function) (:content result)])))
                    (:tool_calls response))]
    (when (and (seq sig) (every? some? sig))
      sig)))

(defn step
  "The streak after `response`: one longer when it repeats the streak's
   failing calls, 1 for a fresh failure, empty for anything else. Pure."
  [{:keys [signature] :as streak} response]
  (let [sig (failure-signature response)]
    (cond
      (nil? sig)          empty-streak
      (= sig signature)   (update streak :count inc)
      :else               {:signature sig :count 1})))

(defn streak
  "The streak at the end of `responses` (oldest first). Pure."
  [responses]
  (reduce step empty-streak responses))

(defn enabled?
  "True when `threshold` arms the guard: a positive number. Pure."
  [threshold]
  (boolean (and (number? threshold) (pos? threshold))))

(defn tripped?
  "True when `streak` has reached an enabled `threshold`. Pure."
  [threshold streak]
  (and (enabled? threshold) (>= (:count streak) threshold)))

(defn tool
  "The name of the (first) tool the streak repeats, or nil. Pure."
  [streak]
  (ffirst (:signature streak)))

(defn blocked-data
  "The :data of the one :blocked shout a repeat-break announces:
   {:reason :repeat-break :tool <name> :count n}. Pure."
  [streak]
  {:reason blocked-reason
   :tool   (tool streak)
   :count  (:count streak)})

(defn result-text
  "The result text of a run the guard ended. Pure."
  [streak]
  (str "[REPEAT_BREAK] " (tool streak) " failed " (:count streak)
       " times in a row with the same arguments and the same error"))

;; =============================================================================
;; Contracts
;; =============================================================================

#?(:bb nil
   :clj
   (do
     (def ToolCall
       [:map [:id :string]
        [:function [:map [:name :string] [:arguments [:maybe :string]]]]])
     (def ToolResult [:map [:tool_call_id :string] [:content [:maybe :string]]])
     (def Response
       [:map [:content {:optional true} [:maybe :string]]
        [:tool_calls {:optional true} [:maybe [:vector ToolCall]]]])
     (def Signature [:vector [:tuple :string [:maybe :string] [:maybe :string]]])
     (def Streak [:map [:signature [:maybe Signature]] [:count [:int {:min 0}]]])
     (def Threshold [:maybe number?])

     (m/=> with-tool-results [:=> [:cat Response [:maybe [:sequential ToolResult]]] Response])
     (m/=> tool-results [:=> [:cat [:maybe Response]] [:maybe [:vector ToolResult]]])
     (m/=> call-signature [:=> [:cat Response] [:maybe [:tuple :string [:maybe :string]]]])
     (m/=> failed-result? [:=> [:cat [:maybe [:map [:content {:optional true} :any]]]] :boolean])
     (m/=> failure-signature [:=> [:cat Response] [:maybe Signature]])
     (m/=> step [:=> [:cat Streak Response] Streak])
     (m/=> streak [:=> [:cat [:sequential Response]] Streak])
     (m/=> enabled? [:=> [:cat Threshold] :boolean])
     (m/=> tripped? [:=> [:cat Threshold Streak] :boolean])
     (m/=> tool [:=> [:cat Streak] [:maybe :string]])
     (m/=> blocked-data
       [:=> [:cat Streak]
        [:map {:closed true} [:reason [:= :repeat-break]] [:tool [:maybe :string]] [:count [:int {:min 0}]]]])
     (m/=> result-text [:=> [:cat Streak] [:and {:gen/schema :string :gen/fmap #(str "[REPEAT_BREAK] " %)}
                                  :string [:fn #(str/starts-with? % "[REPEAT_BREAK] ")]]])))
