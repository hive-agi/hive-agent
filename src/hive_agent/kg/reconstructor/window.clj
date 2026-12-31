(ns hive-agent.kg.reconstructor.window
  "Sliding window over ITranscriptStore (v0.4.0).

   Root cause: weak models (qwen/qwen3.6-plus, z-ai/glm-5.1) loop on identical
   tool_calls because pure KG-compression strips raw tool history between turns.
   Fix: interleave the last-K raw assistant+tool turns alongside the KG summary.
   sliding-window-size=0 → back-compat, pure KG behavior."
  (:require [hive-agent.loop.transcript.store :as tstore]
            [malli.core :as m]))

(defn- unwrap-result
  "Unwrap a Result<vector> as returned by ITranscriptStore queries. Falls
   back to the value itself for non-Result returns and [] for anything else."
  [res]
  (cond
    (and (map? res) (contains? res :ok))  (:ok res)
    (and (map? res) (contains? res :err)) []
    (sequential? res)                     res
    :else                                 []))

(defn- transcript-tool-call->openai
  "Translate a stored :transcript/tool-calls entity back to OpenAI tool_call
   format. Synthesizes a stable id from name+index since the schema does not
   persist the original :id — models only need a consistent pairing between
   the assistant's tool_call entries and the following :tool role results."
  [idx tc]
  {:id       (str "call_" idx "_" (or (:tool-call/name tc) "fn"))
   :type     "function"
   :function {:name      (str (or (:tool-call/name tc) "unknown"))
              :arguments (str (or (:tool-call/arguments tc) ""))}})

(defn- transcript-entries->messages
  "Translate a seq of :transcript/* entries (assistant+tool+user) into an
   OpenAI-compatible message vector. Pairs :tool role entries with their
   preceding assistant's tool_call synthetic ids by position. Skips :system
   and unknown roles — the caller builds its own system message."
  [entries]
  (loop [entries       (vec entries)
         acc           []
         pending-ids   []
         synth-counter 0]
    (if (empty? entries)
      acc
      (let [e    (first entries)
            role (:transcript/role e)]
        (case role
          :assistant
          (let [raw-calls (:transcript/tool-calls e)
                n         (count raw-calls)
                ids+calls (map-indexed
                           (fn [i tc]
                             (transcript-tool-call->openai
                              (+ synth-counter i) tc))
                           raw-calls)
                ids       (mapv :id ids+calls)
                calls     (vec ids+calls)
                msg       (cond-> {:role    "assistant"
                                   :content (or (:transcript/content e) "")}
                            (seq calls) (assoc :tool_calls calls))]
            (recur (rest entries)
                   (conj acc msg)
                   ids
                   (+ synth-counter n)))

          :tool
          (let [id  (first pending-ids)
                msg {:role         "tool"
                     :tool_call_id (or id (str "call_orphan_" synth-counter))
                     :content      (or (:transcript/content e) "")}]
            (recur (rest entries)
                   (conj acc msg)
                   (vec (rest pending-ids))
                   (if id synth-counter (inc synth-counter))))

          :user
          (recur (rest entries)
                 (conj acc {:role    "user"
                            :content (or (:transcript/content e) "")})
                 pending-ids
                 synth-counter)

          ;; :system / :unknown / nil — drop, caller assembles system msg
          (recur (rest entries) acc pending-ids synth-counter))))))

(defn build-sliding-window-messages
  "Query `transcript-store` for the last `window-size` turns of `agent-id`
   and translate them back into OpenAI chat messages. Returns [] on any
   failure or when inputs are insufficient — callers treat [] as a no-op.

   A 'turn' is the monotonic :transcript/turn counter incremented by
   loop/core.clj; the window keeps entries with turn > (current-turn - K)."
  [transcript-store agent-id current-turn window-size]
  (if (or (nil? transcript-store)
          (nil? agent-id)
          (nil? window-size)
          (not (pos? (long window-size))))
    []
    (try
      (let [raw      (tstore/query-by-agent transcript-store (str agent-id))
            entries  (unwrap-result raw)
            cur      (long (or current-turn 0))
            min-turn (max 0 (- cur (long window-size)))
            windowed (->> entries
                          (filter #(> (long (or (:transcript/turn %) 0)) min-turn))
                          (sort-by #(long (or (:transcript/turn %) 0))))]
        (transcript-entries->messages windowed))
      (catch Throwable _
        []))))

(def ^:private WindowMessage
  "An OpenAI chat message the window rebuilds from a transcript entry."
  [:map
   [:role [:enum "assistant" "tool" "user"]]
   [:content :string]
   [:tool_call_id {:optional true} :string]
   [:tool_calls {:optional true} [:vector [:map [:id :string] [:type [:= "function"]]
                                         [:function [:map [:name :string] [:arguments :string]]]]]]])

(m/=> build-sliding-window-messages
  ;; Total by design: a missing store, agent or window, or any failure, is [].
  [:=> [:cat
        [:maybe [:fn {:error/message "an ITranscriptStore" :gen/schema :nil
                      :gen/fmap (fn [_] nil)}
                 #(satisfies? tstore/ITranscriptStore %)]]
        :any
        [:maybe :int]
        [:maybe :int]]
   [:vector WindowMessage]])
