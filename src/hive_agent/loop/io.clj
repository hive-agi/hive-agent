(ns hive-agent.loop.io
  (:require [hive-agent.context.core :as context]
            [hive-agent.llm.reasoning :as reasoning]))

(declare generate-agent-id ensure-kg-dir! write-turn-metadata! assistant-message has-tool-calls? log-turn log-compression)

(def ^:private agent-id-seq
  "Process-wide sequence behind `generate-agent-id`. A random suffix let two
   ids minted in the same millisecond collide (1 in 10000, seen in CI)."
  (java.util.concurrent.atomic.AtomicLong. (rand-int 10000)))

(defn generate-agent-id
  "Generate a unique agent ID for KG isolation: unique within the process,
   and the millisecond prefix separates processes."
  []
  (str "agent-" (System/currentTimeMillis) "-" (.incrementAndGet ^java.util.concurrent.atomic.AtomicLong agent-id-seq)))

(defn ensure-kg-dir!
  "Create the per-agent KG directory at /tmp/{agent-id}/.
   Returns the path string."
  [agent-id]
  (let [path (str "/tmp/" agent-id)]
    (.mkdirs (java.io.File. path))
    path))

(defn write-turn-metadata!
  "Write turn metadata to the KG directory as EDN.
   Simple append to turns.edn log file."
  [kg-path turn-num data]
  (let [entry (assoc data :turn turn-num :timestamp (System/currentTimeMillis))
        file  (java.io.File. (str kg-path "/turns.edn"))]
    (spit file (str (pr-str entry) "\n") :append true)))

(defn assistant-message
  "Build an assistant message map from an OpenRouter response.
   Preserves tool_calls and the model's reasoning if present."
  [response]
  (reasoning/keep-reasoning
    (cond-> {:role "assistant"
             :content (or (:content response) "")}
      (seq (:tool_calls response))
      (assoc :tool_calls (:tool_calls response)))
    response))

(defn has-tool-calls?
  "Check if a response contains tool calls."
  [response]
  (boolean (seq (:tool_calls response))))

(defn log-turn
  "Log turn information to stdout."
  [turn-num response tool-call-count]
  (let [content-len (count (str (:content response)))
        model       (or (:model response) "unknown")]
    (println (format "[loop] Turn %d | model=%s | content-len=%d | tool-calls=%d"
                     turn-num model content-len tool-call-count))))

(defn log-compression
  "Log KG-Compression stats for a turn."
  [turn-num compress-result]
  (let [node-count (:node-count compress-result)
        msg-count  (count (:messages compress-result))
        msg-tokens (->> (:messages compress-result)
                        (map :content)
                        (map str)
                        (map context/estimate-tokens)
                        (reduce +))]
    (println (format "[loop] Turn %d | KG-compressed: %d nodes, %d messages, ~%d tokens"
                     turn-num node-count msg-count msg-tokens))))
