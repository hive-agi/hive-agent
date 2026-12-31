(ns hive-agent.loop.turn
  "Compatibility facade for turn submodules."
  (:require [hive-agent.loop.turn.llm :as llm]
            [hive-agent.loop.turn.transcript :as transcript]))

(defn call-llm-once [& args] (apply llm/call-llm-once args))
(defn call-llm [& args] (apply llm/call-llm args))
(defn execute-tools [& args] (apply llm/execute-tools args))
(defn emit-transcript-event! [& args] (apply transcript/emit-transcript-event! args))
(defn record-turn! [& args] (apply transcript/record-turn! args))
